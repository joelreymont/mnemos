;;;; errors.lisp
;;;; Error conditions and logging for Hemis

(in-package :hemis.core)

;;; ----------------------------------------------------------------------------
;;; Error Conditions
;;; ----------------------------------------------------------------------------

(define-condition hemis-error (error)
  ((message :initarg :message
            :reader hemis-error-message
            :initform "Hemis error"))
  (:report (lambda (condition stream)
             (format stream "Hemis Error: ~A" (hemis-error-message condition))))
  (:documentation "Base error condition for all Hemis errors."))

(define-condition hemis-file-error (hemis-error)
  ((path :initarg :path
         :reader hemis-file-error-path
         :initform nil))
  (:report (lambda (condition stream)
             (format stream "File Error (~A): ~A"
                     (hemis-file-error-path condition)
                     (hemis-error-message condition))))
  (:documentation "Error related to file operations."))

(define-condition hemis-config-error (hemis-error)
  ((key :initarg :key
        :reader hemis-config-error-key
        :initform nil))
  (:report (lambda (condition stream)
             (format stream "Configuration Error (~A): ~A"
                     (hemis-config-error-key condition)
                     (hemis-error-message condition))))
  (:documentation "Error related to configuration."))

(define-condition hemis-index-error (hemis-error)
  ((project-id :initarg :project-id
               :reader hemis-index-error-project-id
               :initform nil))
  (:report (lambda (condition stream)
             (format stream "Index Error (project: ~A): ~A"
                     (hemis-index-error-project-id condition)
                     (hemis-error-message condition))))
  (:documentation "Error related to indexing."))

;;; ----------------------------------------------------------------------------
;;; Logging
;;; ----------------------------------------------------------------------------

(defparameter *log-level* :info
  "Current logging level. One of :debug, :info, :warn, :error")

(defparameter *log-stream* *error-output*
  "Stream to write logs to.")

(defun log-level-p (level)
  "Check if a log level should be output."
  (let* ((levels '(:debug :info :warn :error))
         (current-idx (cl:position *log-level* levels))
         (check-idx (cl:position level levels)))
    (>= check-idx current-idx)))

(defun log-message (level format-string &rest args)
  "Log a message at the specified level."
  (when (log-level-p level)
    (let ((timestamp (format-timestamp (timestamp)))
          (level-str (string-upcase (symbol-name level))))
      (format *log-stream* "[~A] [~A] ~?"
              timestamp level-str format-string args)
      (terpri *log-stream*)
      (force-output *log-stream*))))

(defun log-debug (format-string &rest args)
  "Log a debug message."
  (apply #'log-message :debug format-string args))

(defun log-info (format-string &rest args)
  "Log an info message."
  (apply #'log-message :info format-string args))

(defun log-warn (format-string &rest args)
  "Log a warning message."
  (apply #'log-message :warn format-string args))

(defun log-error (format-string &rest args)
  "Log an error message."
  (apply #'log-message :error format-string args))

;;; ----------------------------------------------------------------------------
;;; Error Handling Utilities
;;; ----------------------------------------------------------------------------

(defmacro with-hemis-error-handling (&body body)
  "Execute BODY with Hemis error handling."
  `(handler-case
       (progn ,@body)
     (hemis-error (e)
       (log-error "Hemis error: ~A" e)
       (error e))
     (error (e)
       (log-error "Unexpected error: ~A" e)
       (error 'hemis-error :message (princ-to-string e)))))

(defun signal-file-error (path message)
  "Signal a file error."
  (error 'hemis-file-error :path path :message message))

(defun signal-config-error (key message)
  "Signal a configuration error."
  (error 'hemis-config-error :key key :message message))

(defun signal-index-error (project-id message)
  "Signal an index error."
  (error 'hemis-index-error :project-id project-id :message message))
