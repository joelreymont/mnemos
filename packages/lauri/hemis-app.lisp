;;;; hemis-app.lisp
;;;; Lauri-based host application for Hemis (replaces Electron shell)

(require :asdf)
(load "~/quicklisp/setup.lisp")
(ql:quickload '(:dexador) :silent t)

;; Load Lauri framework
(push (uiop:getcwd) asdf:*central-registry*)
(asdf:load-system :lauri)

(in-package :lauri)

;;; Backend lifecycle ---------------------------------------------------------

(defparameter *backend-process* nil)
(defparameter *backend-host* (or (uiop:getenv "HEMIS_BACKEND_HOST") "127.0.0.1"))
(defparameter *backend-port* (parse-integer (or (uiop:getenv "HEMIS_BACKEND_PORT") "7777")))

(defun getenv (name)
  (uiop:getenv name))

(defun backend-binary-path ()
  "Return the path to the hemis-backend binary if present."
  (or (and (getenv "HEMIS_BACKEND_BIN")
           (probe-file (getenv "HEMIS_BACKEND_BIN")))
      (let ((bundle-path (merge-pathnames "Resources/backend/hemis-backend"
                                          (truename (merge-pathnames "../" (uiop:getcwd))))))
        (when (probe-file bundle-path) bundle-path))
      (merge-pathnames "packages/backend/hemis-backend"
                       (truename (merge-pathnames ".." (uiop:getcwd))))))

(defun backend-script-path ()
  "Return the path to the shell script fallback for starting the backend."
  (merge-pathnames "scripts/hemis-start.sh"
                   (truename (merge-pathnames ".." (uiop:getcwd)))))

(defun backend-url ()
  (format nil "http://~A:~A" *backend-host* *backend-port*))

(defun backend-available-p ()
  "Return T if a backend responds on the configured host/port."
  (handler-case
      (let ((resp (dexador:get (format nil "~A/health" (backend-url)))))
        (let ((parsed (jonathan:parse resp :as :plist)))
          (string= (getf parsed :|status|) "ok")))
    (error () nil)))

(defun start-backend ()
  "Start the Hemis backend if it is not already running."
  (unless (or *backend-process* (backend-available-p))
    (let* ((binary (backend-binary-path))
           (script (backend-script-path))
           (cmd (cond
                  ((probe-file binary)
                   (list (namestring binary)))
                  ((probe-file script)
                   (list "bash" (namestring script)))
                  (t (error "No backend binary or start script found.")))))
      (format t "[Hemis] Starting backend (~A) on ~A:~A~%" (first cmd) *backend-host* *backend-port*)
      (setf *backend-process*
            (uiop:launch-program cmd
                                 :output *standard-output*
                                 :error-output *error-output*))
      (sleep 1)
      (format t "[Hemis] Backend started (pid ~A)~%" (uiop:process-info-pid *backend-process*)))))

(defun stop-backend ()
  "Stop the Hemis backend if we started it."
  (when *backend-process*
    (format t "[Hemis] Stopping backend (pid ~A)~%" (uiop:process-info-pid *backend-process*))
    (uiop:terminate-process *backend-process*)
    (setf *backend-process* nil)))

(defun backend-json-rpc (method &optional (params nil))
  "Call backend JSON-RPC over HTTP and return decoded result."
  (let* ((payload (jonathan:to-json
                   (list "jsonrpc" "2.0"
                         "id" 1
                         "method" method
                         "params" params)))
         (resp (dexador:post (format nil "~A/api/" (backend-url))
                             :headers '(("Content-Type" . "application/json"))
                             :content payload)))
    (jonathan:parse resp :as :plist)))

;;; UI loading ---------------------------------------------------------------

(defun built-ui-path ()
  "Return the index.html path of the built frontend bundle."
  (cond
    ((and (getenv "HEMIS_UI_DIST")
          (probe-file (getenv "HEMIS_UI_DIST")))
     (probe-file (getenv "HEMIS_UI_DIST")))
    (t (merge-pathnames "packages/ui/dist/index.html"
                        (truename (merge-pathnames ".." (uiop:getcwd)))))))

(defun dev-ui-url ()
  "Return the dev server URL for the UI."
  "http://localhost:5173")

(defun resolve-ui-url ()
  "Resolve which UI to load (dev server if running, else built files)."
  (let ((dev-url (dev-ui-url))
        (index-path (built-ui-path)))
    (handler-case
        (multiple-value-bind (_status _headers)
            (dexador:get dev-url :method :head)
          (declare (ignore _status _headers))
          dev-url)
      (error ()
        (format nil "file://~A" (namestring index-path))))))

(defun register-backend-handlers ()
  "Expose backend commands to the JS bridge."
  ;; General backend call: {method, params}
  (register-handler "backend.call"
                    (lambda (args)
                      (let ((method (getf args :|method|))
                            (params (getf args :|params|)))
                        (handler-case
                            (backend-json-rpc method params)
                          (error (e)
                            (list :|error| (format nil "~A" e)))))))
  ;; Health check
  (register-handler "backend.health"
                    (lambda (_args)
                      (declare (ignore _args))
                      (handler-case
                          (dexador:get (format nil "~A/health" (backend-url)))
                        (error (e)
                          (list :|status| "error" :|message| (format nil "~A" e)))))))

(defun inject-lauri-globals (window)
  "Inject helpers into the page so JS can detect Lauri host."
  (let* ((js-template "
    window.HEMIS_LAURI = {
      callBackend(payload) { return window.__LAURI__.invoke('backend.call', payload); },
      health() { return window.__LAURI__.invoke('backend.health', {}); },
      backendUrl: '~A'
    };
  ")
         (js (format nil js-template (backend-url))))
    (eval-js window js)))

;;; Application bootstrap ----------------------------------------------------

(defun start-hemis-app ()
  "Initialize Lauri, start backend, and load the Hemis UI."
  (initialize-lauri)
  (start-backend)

  (let ((ui-url (resolve-ui-url)))
    (format t "[Hemis] Loading UI from ~A~%" ui-url)
    (register-backend-handlers)
    (create-app :name "Hemis"
                :window-title "Hemis"
                :width 1280
                :height 800
                :url ui-url
                :enable-dev-tools t)
    (let ((win (get-main-window)))
      (when win
        (inject-lauri-globals win)))
    (format t "[Hemis] Entering run loop~%")
    (run-app)
    (format t "[Hemis] Run loop exited~%")
    (stop-backend)))

;;; Entry point --------------------------------------------------------------

(defun main ()
  (start-hemis-app))

(main)
