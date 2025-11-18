;;;; handlers.lisp
;;;; Request handlers for Hemis JSON-RPC server

(in-package :hemis.server)

;;; ----------------------------------------------------------------------------
;;; Response Construction
;;; ----------------------------------------------------------------------------

(defun make-response (id result &key error)
  "Make a JSON-RPC response."
  (let ((response (list (cons "jsonrpc" "2.0")
                        (cons "id" id))))
    (if error
        (append response (list (cons "error" error)))
        (append response (list (cons "result" result))))
    response))

(defun make-error-response (id code message)
  "Make a JSON-RPC error response."
  (make-response id nil
                 :error (list (cons "code" code)
                              (cons "message" message))))

;;; ----------------------------------------------------------------------------
;;; Method Handlers
;;; ----------------------------------------------------------------------------

(defun handle-ping (params)
  "Handle ping method."
  (declare (ignore params))
  (list (cons "message" "pong")
        (cons "timestamp" (hemis.core:timestamp))))

(defun handle-list-tools (params)
  "Handle tools/list method."
  (declare (ignore params))
  (let ((tools (list-tools)))
    (list (cons "tools"
                (mapcar (lambda (tool)
                          (list (cons "name" (hemis.tools::tool-definition-name tool))
                                (cons "description" (hemis.tools::tool-definition-description tool))
                                (cons "schema" (hemis.tools::tool-definition-schema tool))))
                        tools)))))

(defun handle-call-tool (params)
  "Handle tools/call method."
  (let* ((name (cdr (assoc "name" params :test #'string=)))
         (args-alist (cdr (assoc "arguments" params :test #'string=)))
         (args-plist (loop for (k . v) in args-alist
                           append (list (intern (string-upcase k) :keyword) v))))
    (call-tool name args-plist)))

(defun handle-project-open (params)
  "Handle project.open method."
  (let* ((path (cdr (assoc "path" params :test #'string=)))
         (project (hemis.index:create-project "Loaded Project" path)))
    (list (cons "id" (slot-value project 'hemis.core::id))
          (cons "name" (slot-value project 'hemis.core::name))
          (cons "path" path))))

(defun handle-project-info (params)
  "Handle project.info method."
  (declare (ignore params))
  (let ((project (hemis.index:current-project)))
    (if project
        (list (cons "id" (slot-value project 'hemis.core::id))
              (cons "name" (slot-value project 'hemis.core::name))
              (cons "path" (slot-value project 'hemis.core::root-path))
              (cons "files" (length (slot-value project 'hemis.core::indexed-files))))
        (make-error-response nil -32000 "No project loaded"))))

;;; ----------------------------------------------------------------------------
;;; Method Registry
;;; ----------------------------------------------------------------------------

(defparameter *method-handlers* (make-hash-table :test 'equal)
  "Registry of JSON-RPC method handlers.")

(defun register-handler (method handler)
  "Register a method handler."
  (setf (gethash method *method-handlers*) handler)
  (log-info "Registered handler: ~A" method))

(defun get-handler (method)
  "Get a method handler."
  (gethash method *method-handlers*))

;;; Initialize default handlers
(register-handler "ping" #'handle-ping)
(register-handler "tools/list" #'handle-list-tools)
(register-handler "tools/call" #'handle-call-tool)
(register-handler "project.open" #'handle-project-open)
(register-handler "project.info" #'handle-project-info)
