;;;; hemis-app.lisp
;;;; Lauri-based host application for Hemis (replaces Electron shell)

(require :asdf)
(load "~/quicklisp/setup.lisp")
(ql:quickload '(:dexador) :silent t)

;; Load Lauri framework
(asdf:load-system :lauri)

(in-package :lauri)

;;; Backend lifecycle ---------------------------------------------------------

(defparameter *backend-process* nil)
(defparameter *backend-host* "127.0.0.1")
(defparameter *backend-port* 7777)

(defun backend-binary-path ()
  "Return the path to the hemis-backend binary if present."
  (merge-pathnames "packages/backend/hemis-backend"
                   (truename (merge-pathnames ".." (uiop:getcwd)))))

(defun backend-script-path ()
  "Return the path to the shell script fallback for starting the backend."
  (merge-pathnames "scripts/hemis-start.sh"
                   (truename (merge-pathnames ".." (uiop:getcwd)))))

(defun start-backend ()
  "Start the Hemis backend if it is not already running."
  (unless *backend-process*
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

;;; UI loading ---------------------------------------------------------------

(defun built-ui-path ()
  "Return the index.html path of the built frontend bundle."
  (merge-pathnames "packages/ui/dist/index.html"
                   (truename (merge-pathnames ".." (uiop:getcwd)))))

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

;;; Application bootstrap ----------------------------------------------------

(defun start-hemis-app ()
  "Initialize Lauri, start backend, and load the Hemis UI."
  (initialize-lauri)
  (start-backend)

  (let ((ui-url (resolve-ui-url)))
    (format t "[Hemis] Loading UI from ~A~%" ui-url)
    (create-app :name "Hemis"
                :window-title "Hemis"
                :width 1280
                :height 800
                :url ui-url
                :enable-dev-tools t)
    (run-app)
    (stop-backend)))

;;; Entry point --------------------------------------------------------------

(defun main ()
  (start-hemis-app))

(main)
