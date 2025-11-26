;;;; hemis-app.lisp
;;;; Lauri-based host application for Hemis
;;;; Loads backend directly - no HTTP layer
;;;;
;;;; Features:
;;;; - Embedded backend (SQLite, handlers)
;;;; - Swank for REPL access (port 4008)
;;;; - Debug/inspection tools via bridge
;;;; - Comprehensive logging to ~/.hemis/logs/

(require :asdf)
(load "~/quicklisp/setup.lisp")

;; Load Swank for remote REPL access (compatible with swank-client)
(ql:quickload :swank :silent t)

;; Load Lauri framework
(push (uiop:getcwd) asdf:*central-registry*)
(asdf:load-system :lauri)

;; Load Hemis backend (includes SQLite, notes, files, AST handlers)
;; The backend has pre-existing type signature mismatches in python-parser.lisp
;; Temporarily suppress ASDF's compile-file-error handling
(push (merge-pathnames "../backend/" (uiop:getcwd)) asdf:*central-registry*)
(let ((uiop:*compile-file-warnings-behaviour* :ignore)
      (uiop:*compile-file-failure-behaviour* :ignore))
  (asdf:load-system :hemis))

(in-package :lauri)

;;; Configuration -------------------------------------------------------------

(defparameter *swank-port* 4008
  "Port for Swank REPL server")

(defparameter *hemis-log-dir*
  (merge-pathnames ".hemis/logs/" (user-homedir-pathname))
  "Directory for log files")

(defparameter *hemis-log-file*
  (merge-pathnames "lauri-app.log" *hemis-log-dir*)
  "Main application log file")

;;; Enhanced Logging ----------------------------------------------------------

(defparameter *log-stream* nil
  "File stream for logging")

(defparameter *log-ring-buffer* (make-array 1000 :initial-element nil)
  "Ring buffer for recent log entries (for inspection)")

(defparameter *log-ring-index* 0
  "Current index in ring buffer")

(defparameter *log-level* :debug
  "Minimum log level to record (:debug :info :warn :error)")

(defun log-level-priority (level)
  "Return numeric priority for log level"
  (case level
    (:debug 0)
    (:info 1)
    (:warn 2)
    (:error 3)
    (t 1)))

(defun should-log-p (level)
  "Check if this level should be logged"
  (>= (log-level-priority level) (log-level-priority *log-level*)))

(defun ensure-log-directory ()
  "Create log directory if needed"
  (ensure-directories-exist *hemis-log-file*))

(defun format-timestamp ()
  "Return ISO-like timestamp string"
  (multiple-value-bind (sec min hour day mon year)
      (get-decoded-time)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D"
            year mon day hour min sec)))

(defun init-logging ()
  "Initialize the logging system"
  (ensure-log-directory)
  (setf *log-stream*
        (open *hemis-log-file*
              :direction :output
              :if-exists :append
              :if-does-not-exist :create
              :external-format :utf-8))
  (log-entry :info "STARTUP" "=== Hemis Lauri App Starting ===")
  (log-entry :info "STARTUP" "Log file: ~A" *hemis-log-file*)
  (log-entry :info "STARTUP" "Swank port: ~A" *swank-port*))

(defun log-entry (level source format-string &rest args)
  "Log an entry to file, console, and ring buffer"
  (when (should-log-p level)
    (let* ((timestamp (format-timestamp))
           (message (apply #'format nil format-string args))
           (level-str (string-upcase (symbol-name level)))
           (full-line (format nil "[~A] [~A] [~A] ~A"
                              timestamp level-str source message))
           (entry (list :timestamp timestamp
                        :level level
                        :source source
                        :message message)))
      ;; Console output
      (format t "~A~%" full-line)
      (force-output)
      ;; File output
      (when *log-stream*
        (write-line full-line *log-stream*)
        (force-output *log-stream*))
      ;; Ring buffer (for inspection)
      (setf (aref *log-ring-buffer* *log-ring-index*) entry)
      (setf *log-ring-index* (mod (1+ *log-ring-index*) 1000)))))

;; Convenience wrappers (prefixed with 'h' to avoid conflicts with lauri's logger)
(defun hlog-debug (source fmt &rest args)
  (apply #'log-entry :debug source fmt args))

(defun hlog-info (source fmt &rest args)
  (apply #'log-entry :info source fmt args))

(defun hlog-warn (source fmt &rest args)
  (apply #'log-entry :warn source fmt args))

(defun hlog-error (source fmt &rest args)
  (apply #'log-entry :error source fmt args))

;;; Swank Integration ---------------------------------------------------------

(defvar *swank-started* nil
  "Flag indicating if Swank server is running")

(defun start-swank ()
  "Start Swank server for remote REPL access"
  (unless *swank-started*
    (handler-case
        (progn
          (funcall (intern "CREATE-SERVER" "SWANK")
                   :port *swank-port*
                   :dont-close t)
          (setf *swank-started* t)
          (hlog-info "SWANK" "Swank server started on port ~A" *swank-port*)
          (hlog-info "SWANK" "Connect with: M-x slime-connect RET localhost RET ~A" *swank-port*))
      (error (e)
        (hlog-error "SWANK" "Failed to start Swank: ~A" e)))))

;;; State Inspection ----------------------------------------------------------

(defvar *app-state* (make-hash-table :test 'equal)
  "Application state for inspection")

(defun set-state (key value)
  "Set a state value for inspection"
  (setf (gethash key *app-state*) value))

(defun get-state (key)
  "Get a state value"
  (gethash key *app-state*))

(defun get-all-state ()
  "Get all state as an alist"
  (let ((result nil))
    (maphash (lambda (k v) (push (cons k v) result)) *app-state*)
    (nreverse result)))

(defun get-recent-logs (&optional (count 50))
  "Get the most recent log entries"
  (let ((logs nil)
        (start (mod (- *log-ring-index* count) 1000)))
    (dotimes (i count)
      (let ((entry (aref *log-ring-buffer* (mod (+ start i) 1000))))
        (when entry
          (push entry logs))))
    (nreverse logs)))

(defun get-handler-list ()
  "Get list of registered handlers"
  (let ((result nil))
    (maphash (lambda (k v)
               (declare (ignore v))
               (push k result))
             *handlers*)
    (nreverse result)))

(defun get-notes-count ()
  "Get count of notes in database"
  (handler-case
      (let ((result (dispatch-api-call "notes.list" nil)))
        (length (getf result :|notes|)))
    (error () 0)))

(defun inspect-system ()
  "Return a comprehensive system status plist"
  (list :swank-running *swank-started*
        :swank-port *swank-port*
        :log-file (namestring *hemis-log-file*)
        :log-level *log-level*
        :handlers (get-handler-list)
        :notes-count (get-notes-count)
        :main-window (if *main-window* "active" "none")
        :app-state (get-all-state)))

;;; Backend initialization ----------------------------------------------------

(defvar *request-id-counter* 0
  "Counter for generating request IDs")

(defun initialize-backend ()
  "Initialize the Hemis backend (database and handlers)"
  (hlog-info "BACKEND" "Initializing Hemis backend...")
  (set-state "backend-init-start" (get-universal-time))

  ;; Initialize SQLite database
  (hemis.storage:initialize-db)
  (hlog-info "BACKEND" "Database initialized at ~~/.hemis/notes.db")

  ;; Initialize screenshot directory (in repo root)
  (let ((screenshot-dir (init-screenshot-dir (uiop:getcwd))))
    (hlog-info "BACKEND" "Screenshots directory: ~A" screenshot-dir))

  ;; Register API handlers
  (hemis.server:register-notes-handlers)
  (hemis.server:register-files-handlers)
  (hemis.server:register-ast-handlers)
  (hlog-info "BACKEND" "API handlers registered: ~A" (get-handler-list))

  (set-state "backend-init-end" (get-universal-time))
  (set-state "backend-status" "ready"))

(defun dispatch-api-call (method params)
  "Dispatch an API call through the backend's handler system.
   Returns the result portion of the response."
  (let* ((request-id (incf *request-id-counter*))
         (request (list :|jsonrpc| "2.0"
                        :|id| request-id
                        :|method| method
                        :|params| (or params (list)))))
    (hlog-debug "API" "~A id=~A params=~S" method request-id params)
    (let* ((start-time (get-internal-real-time))
           (response (hemis.server:handle-request request))
           (duration-ms (round (* 1000 (/ (- (get-internal-real-time) start-time)
                                          internal-time-units-per-second)))))
      (hlog-debug "API" "~A completed in ~Ams" method duration-ms)
      ;; Return either the result or the error
      (if (getf response :|error|)
          (progn
            (hlog-warn "API" "~A returned error: ~S" method (getf response :|error|))
            response)
          (getf response :|result|)))))

;;; UI loading ---------------------------------------------------------------

(defun built-ui-path ()
  "Return the index.html path of the built frontend bundle."
  (let* ((raw-path (cond
                     ((and (uiop:getenv "HEMIS_UI_DIST")
                           (probe-file (uiop:getenv "HEMIS_UI_DIST")))
                      (probe-file (uiop:getenv "HEMIS_UI_DIST")))
                     (t (merge-pathnames "../ui/dist/index.html"
                                         (truename (uiop:getcwd))))))
         (path (if (probe-file raw-path)
                   (truename raw-path)
                   raw-path)))
    (hlog-debug "UI" "built-ui-path resolved: ~A" path)
    path))

(defun dev-ui-url ()
  "Return the dev server URL for the UI."
  "http://127.0.0.1:5173")

(defun port-open-p (host port)
  "Check if a port is open using raw socket"
  (handler-case
      (let ((socket (usocket:socket-connect host port :timeout 1)))
        (usocket:socket-close socket)
        t)
    (error () nil)))

(defun resolve-ui-url ()
  "Resolve which UI to load (dev server if running, else built files)."
  (let ((dev-url (dev-ui-url))
        (index-path (built-ui-path)))
    (hlog-debug "UI" "Checking dev server at ~A" dev-url)
    (if (port-open-p "127.0.0.1" 5173)
        (progn
          (hlog-info "UI" "Using dev server at ~A" dev-url)
          (set-state "ui-source" "dev-server")
          dev-url)
        (let ((file-url (format nil "file://~A" (namestring index-path))))
          (hlog-info "UI" "Using built UI: ~A" file-url)
          (set-state "ui-source" "built-bundle")
          file-url))))

;;; Bridge handlers -----------------------------------------------------------

(defun register-backend-handlers ()
  "Register Lauri bridge handlers that dispatch to the real backend"
  ;; API call handler - dispatches to hemis.server
  (register-handler "backend.call"
                    (lambda (args)
                      (let ((method (getf args :|method|))
                            (params (getf args :|params|)))
                        (dispatch-api-call method params))))

  ;; Health check
  (register-handler "backend.health"
                    (lambda (args)
                      (declare (ignore args))
                      (hlog-debug "HEALTH" "Health check called")
                      (list :|status| "ok"
                            :|version| "0.1.0"
                            :|mode| "embedded"
                            :|swank| (if *swank-started* *swank-port* nil))))

  ;; Debug: Get recent logs
  (register-handler "debug.logs"
                    (lambda (args)
                      (let ((count (or (getf args :|count|) 50)))
                        (hlog-debug "DEBUG" "Returning ~A recent logs" count)
                        (list :|logs| (get-recent-logs count)))))

  ;; Debug: Get system state
  (register-handler "debug.state"
                    (lambda (args)
                      (declare (ignore args))
                      (hlog-debug "DEBUG" "Returning system state")
                      (inspect-system)))

  ;; Debug: Evaluate Lisp form (for debugging only!)
  (register-handler "debug.eval"
                    (lambda (args)
                      (let ((form-string (getf args :|form|)))
                        (hlog-warn "DEBUG" "Evaluating: ~A" form-string)
                        (handler-case
                            (let* ((form (read-from-string form-string))
                                   (result (eval form)))
                              (list :|ok| t
                                    :|result| (princ-to-string result)))
                          (error (e)
                            (list :|ok| nil
                                  :|error| (princ-to-string e)))))))

  ;; Debug: Set log level
  (register-handler "debug.setLogLevel"
                    (lambda (args)
                      (let ((level (getf args :|level|)))
                        (setf *log-level* (intern (string-upcase level) :keyword))
                        (hlog-info "DEBUG" "Log level set to ~A" *log-level*)
                        (list :|ok| t :|level| *log-level*))))

  ;; Screenshot: Capture screen, app window, or webview
  (register-handler "screenshot.capture"
                    (lambda (args)
                      (let* ((target (or (getf args :|target|) "webview"))
                             (path (getf args :|path|)))
                        (hlog-info "SCREENSHOT" "Capturing ~A" target)
                        (handler-case
                            (let ((result (cond
                                            ((string= target "webview")
                                             (capture-webview path))
                                            ((string= target "window")
                                             (capture-app-window path))
                                            (t
                                             (capture-screen path)))))
                              (if (getf result :ok)
                                  (hlog-info "SCREENSHOT" "Saved to ~A" (getf result :path))
                                  (hlog-error "SCREENSHOT" "Failed: ~A" (getf result :error)))
                              result)
                          (error (e)
                            (hlog-error "SCREENSHOT" "Error: ~A" e)
                            (list :ok nil :error (princ-to-string e)))))))

  (hlog-info "BRIDGE" "Registered handlers: ~A" (get-handler-list)))

(defun substitute-chars (str)
  "Escape special characters for JavaScript string."
  (with-output-to-string (out)
    (loop for char across str do
          (case char
            (#\' (write-string "\\'" out))
            (#\\ (write-string "\\\\" out))
            (#\Newline (write-string "\\n" out))
            (#\Return (write-string "\\r" out))
            (otherwise (write-char char out))))))

(defun hemis-bridge-script ()
  "Return JavaScript code for the HEMIS bridge (injected at document start)."
  (format nil "
// HEMIS Bridge - Injected at document start by Hemis Lauri App
(function() {
  window.HEMIS = {
    callBackend: function(payload) { return window.__LAURI__.invoke('backend.call', payload); },
    health: function() { return window.__LAURI__.invoke('backend.health', {}); },
    getLogs: function(count) { return window.__LAURI__.invoke('debug.logs', {count: count || 50}); },
    getState: function() { return window.__LAURI__.invoke('debug.state', {}); },
    eval: function(form) { return window.__LAURI__.invoke('debug.eval', {form: form}); },
    setLogLevel: function(level) { return window.__LAURI__.invoke('debug.setLogLevel', {level: level}); },
    screenshot: function(target, path) { return window.__LAURI__.invoke('screenshot.capture', {target: target || 'webview', path: path}); },
    backendUrl: 'embedded://hemis',
    swankPort: ~A
  };
  console.log('[Hemis] Bridge initialized at document start. Swank on port ~A');
})();
" *swank-port* *swank-port*))

(defun send-log-to-ui (window level source message)
  "Send a log entry to the UI's log panel."
  (when window
    (let ((js (format nil "window.__HEMIS_LOG__ && window.__HEMIS_LOG__({level:'~A',source:'~A',message:'~A'});"
                      level source (substitute-chars message))))
      (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
        (eval-js window js)))))

;;; Application bootstrap ----------------------------------------------------

(defvar *main-window* nil
  "Reference to the main window for sending logs.")

(defun ui-log (level source message)
  "Log a message to both console and UI panel."
  (log-entry level source "~A" message)
  (when *main-window*
    (send-log-to-ui *main-window* (string-downcase (symbol-name level)) source message)))

(defun start-hemis-app ()
  "Initialize Lauri, backend, and load the Hemis UI."
  ;; Initialize logging first
  (init-logging)

  ;; Start Swank for remote debugging
  (start-swank)

  ;; App name must be set before NSApplication
  (hlog-info "APP" "Setting application name to Hemis")
  (set-app-name "Hemis")

  ;; Transform to foreground app
  (hlog-info "APP" "Transforming to foreground application")
  (transform-to-foreground-application)

  (hlog-info "APP" "Establishing CoreGraphics connection")
  (establish-cgs-connection)

  ;; Initialize Lauri framework
  (initialize-lauri)
  (hlog-info "LAURI" "Framework initialized")

  ;; Initialize backend
  (initialize-backend)

  ;; Register bridge handlers
  (register-backend-handlers)

  ;; Resolve and load UI
  (let ((ui-url (resolve-ui-url)))
    (set-state "ui-url" ui-url)
    (hlog-info "APP" "Creating window and loading UI from ~A" ui-url)

    ;; NOTE: Combining scripts causes WebKit crash (NSInvalidArgumentException)
    ;; The frontend will construct HEMIS object when it detects __LAURI__
    (create-app :name "Hemis"
                :window-title "Hemis"
                :width 1280
                :height 800
                :url ui-url
                :enable-dev-tools t
                :app-script nil)

    (let ((win (get-main-window)))
      (when win
        (setf *main-window* win)
        (set-state "window-status" "created")

        ;; Force window front/visible
        (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
          (ns-window-center (window-nswindow win))
          (show-window win)
          (ns-application-activate-ignoring-other-apps (app-nsapp *app*) t))

        ;; Send initial logs to UI after short delay
        (bordeaux-threads:make-thread
         (lambda ()
           (sleep 1)
           (ui-log :info "lauri" "Lauri framework initialized")
           (ui-log :info "backend" "Backend loaded (embedded mode)")
           (ui-log :info "swank" (format nil "Swank REPL on port ~A" *swank-port*))
           (ui-log :info "lauri" (format nil "Window: 1280x800"))
           (ui-log :info "lauri" (format nil "UI: ~A" ui-url))
           ;; Auto-capture screenshot after UI loads (for debugging)
           (sleep 2)
           (handler-case
               (let ((result (capture-app-window
                              (namestring
                               (merge-pathnames "hemis-auto-capture.png"
                                                (get-screenshot-dir))))))
                 (if (getf result :ok)
                     (hlog-info "SCREENSHOT" "Auto-captured to ~A" (getf result :path))
                     (hlog-warn "SCREENSHOT" "Auto-capture failed: ~A" (getf result :error))))
             (error (e)
               (hlog-error "SCREENSHOT" "Auto-capture error: ~A" e))))
         :name "log-sender")))

    (hlog-info "APP" "Entering run loop")
    (set-state "app-status" "running")
    (run-app)

    ;; If the app loop returns immediately, fall back to CFRunLoop
    (run-cf-run-loop)
    (hlog-warn "APP" "Run loop exited")
    (set-state "app-status" "exited")))

;;; Entry point --------------------------------------------------------------

(defun main ()
  (start-hemis-app))

;; Print startup info
(format t "~%")
(format t "========================================~%")
(format t "  Hemis Lauri App~%")
(format t "========================================~%")
(format t "  Swank REPL: localhost:~A~%" *swank-port*)
(format t "  Log file:   ~~/.hemis/logs/lauri-app.log~%")
(format t "  Connect:    M-x slime-connect RET localhost RET ~A~%" *swank-port*)
(format t "========================================~%")
(format t "~%")

(main)
