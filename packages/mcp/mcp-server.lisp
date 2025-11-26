;;;; mcp-server.lisp
;;;; MCP server (stdio) + Slynk in one Lisp image, using Jonathan for JSON.
;;;;
;;;; This is the Hemis MCP (Model Context Protocol) server that allows AI
;;;; assistants like Claude Code and Codex to interact with the Hemis
;;;; development environment via stdio-based JSON-RPC.

(defpackage :mcp-lisp
  (:use :cl)
  (:export :main))
(in-package :mcp-lisp)

;;; --------------------------------------------------------------------------
;;; 0. Quicklisp + deps
;;; --------------------------------------------------------------------------

(defun ensure-quicklisp ()
  (let ((setup (merge-pathnames "quicklisp/setup.lisp"
                                (user-homedir-pathname))))
    (when (probe-file setup)
      (load setup))))

(ensure-quicklisp)

(ql:quickload '(:jonathan :slynk) :silent t)

;;; --------------------------------------------------------------------------
;;; 1. JSON helpers (Jonathan)
;;; --------------------------------------------------------------------------

(defun json-decode (string)
  "Decode JSON string → Lisp (alist/hash etc., depending on Jonathan config)."
  (jonathan:parse string))

(defun json-encode (obj)
  "Encode Lisp structure → JSON string."
  (jonathan:to-json obj))

(defun jget (object key)
  "Get value for KEY (string) from plist/alist/hash with string or keyword keys."
  (let* ((key-string (etypecase key
                       (string key)
                       (symbol (symbol-name key))))
         (keyword (intern key-string :keyword))
         (bar-key (find-symbol key-string :keyword)))
    (cond
      ((hash-table-p object)
       (or (gethash key object)
           (gethash keyword object)
           (and bar-key (gethash bar-key object))))
      ((listp object)
       (let ((alist-p (and (consp object) (consp (first object)))))
         (or (getf object keyword)
             (and bar-key (getf object bar-key))
             (and alist-p (cdr (assoc key-string object :test #'string=))))))
      (t nil))))

;;; --------------------------------------------------------------------------
;;; 2. Tool registry + macro
;;; --------------------------------------------------------------------------

(defstruct tool
  name          ;; string
  description   ;; string
  schema        ;; Lisp object representing JSON Schema
  handler)      ;; function: plist-of-args → result plist/string

(defparameter *tools* (make-hash-table :test 'equal))
(defparameter *mcp-quit* nil)

(defun request-quit ()
  "Mark the MCP loop for shutdown after responding."
  (setf *mcp-quit* t))

(defun register-tool (name description schema handler)
  (setf (gethash name *tools*)
        (make-tool :name name
                   :description description
                   :schema schema
                   :handler handler)))

(defmacro defmcp-tool (name (args-sym) docstring schema &body body)
  "Define and register an MCP tool.
NAME       – string, tool name exposed to MCP clients.
ARGS-SYM   – symbol, plist of keyword args.
DOCSTRING  – string, human description.
SCHEMA     – Lisp structure describing JSON Schema for inputs.
BODY       – should return either a string or a plist describing result."
  (let ((fn (gensym "TOOL-FN-")))
    `(let ((,fn (lambda (,args-sym)
                  (declare (ignorable ,args-sym))
                  ,@body)))
       (register-tool ,name ,docstring ,schema ,fn))))

;;; --------------------------------------------------------------------------
;;; 3. Core dev tools: lisp_eval, lisp_describe
;;; --------------------------------------------------------------------------

(defmcp-tool
  "lisp_eval" (args)
  "Evaluate a Common Lisp form in this image. Args: {\"form\": string}."
  '(:type "object"
    :properties (("form" . (:type "string"
                           :description "A single Lisp form, e.g. (print 42).")))
    :required ("form"))
  (let ((form-string (getf args :form)))
    (handler-case
        (let* ((form (read-from-string form-string))
               (values-list (multiple-value-list (eval form)))
               (printed (with-output-to-string (out)
                          (loop for v in values-list
                                for i from 0
                                do (progn
                                     (when (> i 0) (write-char #\Space out))
                                     (prin1 v out))))))
          ;; Convention: return plist with :ok and :text
          (list :ok t :text printed))
      (error (e)
        (list :ok nil :text (princ-to-string e))))))

(defmcp-tool
  "lisp_describe" (args)
  "Describe a symbol. Args: {\"symbol\": string}."
  '(:type "object"
    :properties (("symbol" . (:type "string"
                             :description "Symbol name, e.g. CL:MAPCAR.")))
    :required ("symbol"))
  (let ((sym-name (getf args :symbol)))
    (handler-case
        (let* ((sym (read-from-string sym-name))
               (text (with-output-to-string (out)
                       (describe sym out))))
          (list :ok t :text text))
      (error (e)
        (list :ok nil :text (princ-to-string e))))))

(defmcp-tool
  "lisp_compile" (args)
  "Compile and run a Common Lisp form. Args: {\"form\": string}."
  '(:type "object"
    :properties (("form" . (:type "string"
                           :description "A single Lisp form to compile and execute.")))
    :required ("form"))
  (let ((form-string (getf args :form)))
    (handler-case
        (let* ((form (read-from-string form-string))
               (fn (compile nil `(lambda () ,form)))
               (values-list (multiple-value-list (funcall fn)))
               (printed (with-output-to-string (out)
                          (loop for v in values-list
                                for i from 0
                                do (progn
                                     (when (> i 0) (write-char #\Space out))
                                     (prin1 v out))))))
          (list :ok t :text printed))
      (error (e)
        (list :ok nil :text (princ-to-string e))))))

;;; --------------------------------------------------------------------------
;;; 4. Filesystem tools (for code editing via Codex)
;;; --------------------------------------------------------------------------

(defmcp-tool
  "fs_read_text" (args)
  "Read a UTF-8 text file. Args: {\"path\": string}."
  '(:type "object"
    :properties (("path" . (:type "string"
                            :description "Relative or absolute file path.")))
    :required ("path"))
  (let* ((path (getf args :path))
         (truename (truename path)))
    (handler-case
        (with-open-file (in truename :direction :input :external-format :utf-8)
          (let ((contents (make-string (file-length in))))
            (read-sequence contents in)
            (list :ok t :text contents)))
      (error (e)
        (list :ok nil :text (format nil "fs_read_text error (~A): ~A" truename e))))))

(defmcp-tool
  "fs_write_text" (args)
  "Write a UTF-8 text file (overwrite). Args: {\"path\": string, \"content\": string}."
  '(:type "object"
    :properties (("path"    . (:type "string"))
                 ("content" . (:type "string")))
    :required ("path" "content"))
  (let* ((path (getf args :path))
         (content (getf args :content)))
    (handler-case
        (progn
          (with-open-file (out path
                               :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create
                               :external-format :utf-8)
            (write-string content out))
          (list :ok t :text (format nil "Wrote ~A (~D chars)." path (length content))))
      (error (e)
        (list :ok nil :text (format nil "fs_write_text error (~A): ~A" path e))))))

;;; --------------------------------------------------------------------------
;;; 5. Hemis / Lauri tools (first batch)
;;; --------------------------------------------------------------------------

(defmcp-tool
  "hemis_reload_system" (args)
  "Reload an ASDF system, e.g. \"hemis\". Args: {\"system\": string}."
  '(:type "object"
    :properties (("system" . (:type "string"
                              :description "System name, e.g. \"hemis\".")))
    :required ("system"))
  (let* ((system-name (getf args :system)))
    (handler-case
        (progn
          (asdf:load-system system-name :force t)
          (list :ok t :text (format nil "Reloaded ASDF system ~A." system-name)))
      (error (e)
        (list :ok nil :text (format nil "hemis_reload_system(~A) error: ~A"
                                    system-name e))))))

(defmcp-tool
  "hemis_reload_file" (args)
  "Reload a single Lisp file with LOAD. Args: {\"path\": string}."
  '(:type "object"
    :properties (("path" . (:type "string"
                            :description "File path to LOAD.")))
    :required ("path"))
  (let ((path (getf args :path)))
    (handler-case
        (progn
          (load path)
          (list :ok t :text (format nil "Loaded ~A." path)))
      (error (e)
        (list :ok nil :text (format nil "hemis_reload_file(~A) error: ~A" path e))))))

(defmcp-tool
  "hemis_reload_ui" (args)
  "Reload Hemis/Lauri UI (calls HEMIS:RELOAD-UI). Args: {}."
  '(:type "object" :properties () :required ())
  (declare (ignore args))
  (handler-case
      (progn
        (funcall (intern "RELOAD-UI" "HEMIS"))
        (list :ok t :text "Hemis UI reloaded."))
    (error (e)
      (list :ok nil :text (format nil "hemis_reload_ui error: ~A" e)))))

(defmcp-tool
  "quit" (args)
  "Gracefully shut down the MCP server. Args: {}."
  '(:type "object" :properties () :required ())
  (declare (ignore args))
  (request-quit)
  (list :ok t :text "Shutting down MCP server."))

(defmcp-tool
  "hemis_apply_patch" (args)
  "Apply a unified diff patch to a file and reload it.
Args: {\"path\": string, \"patch\": string}. (PATCH logic is a stub for now.)"
  '(:type "object"
    :properties (("path"  . (:type "string"))
                 ("patch" . (:type "string"
                             :description "Unified diff patch text.")))
    :required ("path" "patch"))
  (let ((path  (getf args :path))
        (patch (getf args :patch)))
    ;; TODO: implement actual patch application.
    (declare (ignore patch))
    (list :ok nil :text
          (format nil "hemis_apply_patch stub: path=~A. Implement patch logic." path))))

;;; --------------------------------------------------------------------------
;;; 5b. Screenshot tool
;;; --------------------------------------------------------------------------

(defvar *screenshot-dir* nil
  "Directory for screenshots (set to repo/screenshots/)")

(defun ensure-screenshot-dir ()
  "Get or create the screenshots directory"
  (unless *screenshot-dir*
    (setf *screenshot-dir*
          (merge-pathnames "screenshots/"
                           (or (uiop:getcwd)
                               (user-homedir-pathname)))))
  (ensure-directories-exist *screenshot-dir*)
  *screenshot-dir*)

(defun generate-screenshot-path ()
  "Generate a timestamped screenshot file path"
  (multiple-value-bind (sec min hour day mon year)
      (get-decoded-time)
    (merge-pathnames
     (format nil "screenshot-~4,'0D-~2,'0D-~2,'0D-~2,'0D~2,'0D~2,'0D.png"
             year mon day hour min sec)
     (ensure-screenshot-dir))))

(defmcp-tool
  "screenshot" (args)
  "Capture a screenshot of the screen. Saves to screenshots/ in repo root.
Args: {\"path\": string (optional output path)}."
  '(:type "object"
    :properties (("path" . (:type "string"
                            :description "Output file path (optional, defaults to screenshots/screenshot-TIMESTAMP.png)")))
    :required ())
  (let ((output-path (or (getf args :path)
                         (namestring (generate-screenshot-path)))))
    (handler-case
        (progn
          ;; Use macOS screencapture command (works without special permissions for MCP)
          (ensure-directories-exist output-path)
          (let ((exit-code (sb-ext:process-exit-code
                           (sb-ext:run-program "/usr/sbin/screencapture"
                                               (list "-x" output-path)
                                               :wait t
                                               :output nil
                                               :error nil))))
            (if (zerop exit-code)
                (list :ok t
                      :text (format nil "Screenshot saved to ~A" output-path)
                      :path output-path)
                (list :ok nil
                      :text (format nil "screencapture failed with exit code ~A" exit-code)))))
      (error (e)
        (list :ok nil :text (format nil "Screenshot error: ~A" e))))))

;;; --------------------------------------------------------------------------
;;; 6. MCP protocol: tools/list, tools/call
;;; --------------------------------------------------------------------------

(defun tool->json (tool)
  "Convert internal TOOL struct to MCP tool description (alist)."
  (list
   "name"        (tool-name tool)
   "description" (tool-description tool)
   "inputSchema" (tool-schema tool)))

(defun list-tools-result ()
  "Result payload for tools/list."
  (let ((tools '()))
    (maphash
     (lambda (_name tool)
       (declare (ignore _name))
       (push (tool->json tool) tools))
     *tools*)
    (list "tools" (nreverse tools))))

(defun make-json-response (id result &key error)
  "Wrap result/error in JSON-RPC-like response with correct shape."
  (let ((base (list "jsonrpc" "2.0"
                    "id"      id)))
    (json-encode
     (cond
       (error
        (append base (list "error" error)))
       (t
        (append base (list "result" result)))))))

(defun plist->text-content (plist)
  "Convert our result plist (e.g., (:ok t :text \"...\"))
   into MCP content: [{\"type\":\"text\",\"text\":...}]."
  (let ((text (or (getf plist :text)
                  (with-output-to-string (out)
                    (pprint plist out)))))
    (list (list "type" "text"
                "text" text))))

(defun call-tool-result (params)
  "Handle tools/call. PARAMS is decoded JSON (alist/hash)."
  (let* ((name   (jget params "name"))
         (args   (or (jget params "arguments") '()))
         (args-list (cond
                      ((hash-table-p args)
                       (loop for k being the hash-keys of args
                             using (hash-value v)
                             collect (cons k v)))
                      ((and (listp args) (every #'consp args))
                       args)
                      ((listp args)
                       (loop for (k v) on args by #'cddr
                             collect (cons k v)))
                      (t '())))
         (tool   (gethash name *tools*)))
    (if (null tool)
        (list "content"
              (list (list "type" "text"
                          "text" (format nil "Unknown tool ~A" name))))
        (let* ((plist-args
                 (loop for (k . v) in args-list
                       for key-str = (if (symbolp k) (symbol-name k) (princ-to-string k))
                       append (list (intern (string-upcase key-str) :keyword) v)))
               (raw-result (funcall (tool-handler tool) plist-args))
               (content    (plist->text-content
                            (if (stringp raw-result)
                                (list :ok t :text raw-result)
                                raw-result))))
          (list "content" content)))))

(defun handle-request (req)
  "REQ is decoded JSON (alist/hash)."
  (let* ((id     (jget req "id"))
         (method (jget req "method"))
         (params (or (jget req "params") '())))
    (cond
      ((string= method "tools/list")
       (make-json-response id (list-tools-result)))
      ((string= method "tools/call")
       (let ((res (call-tool-result params)))
         (make-json-response id res)))
      (t
       (make-json-response id nil
                           :error (list "code" -32601
                                        "message" (format nil "Method ~A not found" method)))))))

;;; --------------------------------------------------------------------------
;;; 7. MCP stdio main loop
;;; --------------------------------------------------------------------------

(defun mcp-main-loop ()
  "Run MCP server over stdio. One JSON request per line (simplified)."
  (loop
    (handler-case
        (let ((line (read-line *standard-input* nil nil)))
          (when (null line)
            (return))
          (let* ((req   (json-decode line))
                 (resp  (handle-request req)))
            (write-string resp *standard-output*)
            (write-char #\Newline *standard-output*)
            (finish-output *standard-output*)
            (when *mcp-quit*
              (return))))
      (error (e)
        (format *error-output* "MCP error: ~A~%" e)))))

;;; --------------------------------------------------------------------------
;;; 8. Slynk integration
;;; --------------------------------------------------------------------------

(defun start-slynk (&key (port 4008) (dont-close t))
  "Start a Slynk server so SLY can connect via M-x sly-connect."
  (format *error-output* "Starting Slynk on port ~A~%" port)
  (funcall (intern "CREATE-SERVER" "SLYNK")
           :port port
           :dont-close dont-close))

;;; --------------------------------------------------------------------------
;;; 9. Entry point
;;; --------------------------------------------------------------------------

(defun main ()
  "Entry point for Codex MCP. Starts Slynk, then MCP stdio loop."
  (start-slynk :port 4008 :dont-close t)
  (mcp-main-loop)
  (sb-ext:exit :code 0))
