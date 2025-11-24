;;;; logger.lisp
;;;; Minimal logging utility

(in-package :lauri)

(defparameter *lauri-log-file*
  (merge-pathnames ".hemis/logs/lauri-app.log" (user-homedir-pathname)))

(defun ensure-log-dir ()
  (ensure-directories-exist *lauri-log-file*))

(defun log-line (level fmt &rest args)
  (ensure-log-dir)
  (let* ((ts (multiple-value-bind (s m h d mo y) (get-decoded-time)
               (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D" y mo d h m s)))
         (line (apply #'format nil fmt args)))
    (format t "[~A] ~A: ~A~%" ts level line)
    (with-open-file (out *lauri-log-file*
                         :direction :output
                         :if-does-not-exist :create
                         :if-exists :append
                         :external-format :utf-8)
      (format out "[~A] ~A: ~A~%" ts level line))))

(defun log-info (fmt &rest args)
  (apply #'log-line "INFO" fmt args))

(defun log-warn (fmt &rest args)
  (apply #'log-line "WARN" fmt args))

(defun log-error (fmt &rest args)
  (apply #'log-line "ERROR" fmt args))
