(defpackage #:hemis-v2.logging
  (:use #:cl)
  (:export
   ;; Log levels
   #:*log-level*
   #:+debug+
   #:+info+
   #:+warn+
   #:+error+
   #:+fatal+

   ;; Logging functions
   #:log-debug
   #:log-info
   #:log-warn
   #:log-error
   #:log-fatal

   ;; Configuration
   #:configure-logging
   #:set-log-level
   #:add-log-handler
   #:remove-log-handler

   ;; Handlers
   #:console-handler
   #:file-handler
   #:rotating-file-handler

   ;; Request logging
   #:with-request-logging
   #:log-request
   #:log-response))

(in-package #:hemis-v2.logging)

;;; Log Levels

(defconstant +debug+ 0 "Debug level - detailed diagnostic information")
(defconstant +info+ 1 "Info level - general informational messages")
(defconstant +warn+ 2 "Warn level - warning messages")
(defconstant +error+ 3 "Error level - error messages")
(defconstant +fatal+ 4 "Fatal level - fatal error messages")

(defparameter *log-level* +info+
  "Current logging level. Messages below this level will be ignored.")

(defun level-name (level)
  "Get the name of a log level"
  (cond
    ((<= level +debug+) "DEBUG")
    ((<= level +info+) "INFO")
    ((<= level +warn+) "WARN")
    ((<= level +error+) "ERROR")
    (t "FATAL")))

(defun level-from-name (name)
  "Convert level name string to level constant"
  (cond
    ((string-equal name "debug") +debug+)
    ((string-equal name "info") +info+)
    ((string-equal name "warn") +warn+)
    ((string-equal name "error") +error+)
    ((string-equal name "fatal") +fatal+)
    (t +info+)))

;;; Log Handlers

(defclass log-handler ()
  ((format-fn :initarg :format-fn
              :accessor handler-format-fn
              :initform #'format-log-message)
   (enabled :initarg :enabled
            :accessor handler-enabled
            :initform t))
  (:documentation "Base class for log handlers"))

(defgeneric write-log (handler level message context)
  (:documentation "Write a log message using this handler"))

(defclass console-handler (log-handler)
  ((stream :initarg :stream
           :accessor handler-stream
           :initform *error-output*))
  (:documentation "Log handler that writes to a stream (default: *error-output*)"))

(defmethod write-log ((handler console-handler) level message context)
  (when (handler-enabled handler)
    (let ((formatted (funcall (handler-format-fn handler) level message context)))
      (write-string formatted (handler-stream handler))
      (terpri (handler-stream handler))
      (force-output (handler-stream handler)))))

(defclass file-handler (log-handler)
  ((file-path :initarg :file-path
              :accessor handler-file-path)
   (stream :initform nil
           :accessor handler-file-stream))
  (:documentation "Log handler that writes to a file"))

(defmethod initialize-instance :after ((handler file-handler) &key)
  (ensure-directories-exist (handler-file-path handler))
  (setf (handler-file-stream handler)
        (open (handler-file-path handler)
              :direction :output
              :if-exists :append
              :if-does-not-exist :create)))

(defmethod write-log ((handler file-handler) level message context)
  (when (and (handler-enabled handler)
             (handler-file-stream handler))
    (let ((formatted (funcall (handler-format-fn handler) level message context)))
      (write-string formatted (handler-file-stream handler))
      (terpri (handler-file-stream handler))
      (force-output (handler-file-stream handler)))))

(defclass rotating-file-handler (file-handler)
  ((max-size :initarg :max-size
             :accessor handler-max-size
             :initform (* 10 1024 1024)) ; 10 MB default
   (max-files :initarg :max-files
              :accessor handler-max-files
              :initform 5))
  (:documentation "Log handler with file rotation based on size"))

(defmethod write-log :before ((handler rotating-file-handler) level message context)
  (when (and (handler-file-stream handler)
             (probe-file (handler-file-path handler)))
    (let ((size (with-open-file (s (handler-file-path handler))
                  (file-length s))))
      (when (> size (handler-max-size handler))
        (rotate-log-file handler)))))

(defun rotate-log-file (handler)
  "Rotate log files"
  (let* ((base-path (handler-file-path handler))
         (max-files (handler-max-files handler)))
    ;; Close current stream
    (when (handler-file-stream handler)
      (close (handler-file-stream handler))
      (setf (handler-file-stream handler) nil))

    ;; Rotate existing files
    (loop for i from (1- max-files) downto 1
          for old-name = (format nil "~A.~A" base-path i)
          for new-name = (format nil "~A.~A" base-path (1+ i))
          when (probe-file old-name)
          do (rename-file old-name new-name))

    ;; Move current file to .1
    (when (probe-file base-path)
      (rename-file base-path (format nil "~A.1" base-path)))

    ;; Open new file
    (setf (handler-file-stream handler)
          (open base-path
                :direction :output
                :if-exists :append
                :if-does-not-exist :create))))

;;; Log Formatters

(defun format-timestamp ()
  "Format current timestamp"
  (multiple-value-bind (sec min hour day month year)
      (get-decoded-time)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D"
            year month day hour min sec)))

(defun format-log-message (level message context)
  "Format a log message with timestamp, level, and context"
  (format nil "[~A] [~5A] ~A~:[~;~:* ~A~]"
          (format-timestamp)
          (level-name level)
          message
          (when context
            (format nil "~{~A=~A~^, ~}" context))))

(defun format-json-log-message (level message context)
  "Format a log message as JSON"
  (jonathan:to-json
   (list :timestamp (get-universal-time)
         :level (level-name level)
         :message message
         :context (when context (apply #'list context)))))

;;; Global State

(defparameter *log-handlers* (list (make-instance 'console-handler))
  "List of active log handlers")

(defparameter *request-id-counter* 0
  "Counter for generating request IDs")

(defparameter *current-request-id* nil
  "Current request ID (bound dynamically)")

;;; Configuration

(defun configure-logging (&key level handlers format)
  "Configure global logging settings"
  (when level
    (set-log-level level))
  (when handlers
    (setf *log-handlers* handlers))
  (when (and format (eq format :json))
    (dolist (handler *log-handlers*)
      (setf (handler-format-fn handler) #'format-json-log-message))))

(defun set-log-level (level)
  "Set the global log level"
  (setf *log-level*
        (if (stringp level)
            (level-from-name level)
            level)))

(defun add-log-handler (handler)
  "Add a log handler to the global list"
  (pushnew handler *log-handlers*))

(defun remove-log-handler (handler)
  "Remove a log handler from the global list"
  (setf *log-handlers* (remove handler *log-handlers*)))

;;; Core Logging Functions

(defun should-log-p (level)
  "Check if a message at the given level should be logged"
  (>= level *log-level*))

(defun write-log-message (level message &rest context)
  "Write a log message to all handlers"
  (when (should-log-p level)
    (dolist (handler *log-handlers*)
      (write-log handler level message context))))

(defun log-debug (message &rest context)
  "Log a debug message"
  (apply #'write-log-message +debug+ message context))

(defun log-info (message &rest context)
  "Log an info message"
  (apply #'write-log-message +info+ message context))

(defun log-warn (message &rest context)
  "Log a warning message"
  (apply #'write-log-message +warn+ message context))

(defun log-error (message &rest context)
  "Log an error message"
  (apply #'write-log-message +error+ message context))

(defun log-fatal (message &rest context)
  "Log a fatal error message"
  (apply #'write-log-message +fatal+ message context))

;;; Request Logging

(defun generate-request-id ()
  "Generate a unique request ID"
  (format nil "REQ-~8,'0X" (incf *request-id-counter*)))

(defun log-request (method uri &key params headers)
  "Log an incoming HTTP request"
  (log-info (format nil "~A ~A" method uri)
            :request-id *current-request-id*
            :params params
            :headers (when headers (subseq headers 0 (min 5 (length headers))))))

(defun log-response (status duration &key error)
  "Log an HTTP response"
  (if error
      (log-error (format nil "Request failed: ~A" error)
                :request-id *current-request-id*
                :status status
                :duration-ms duration)
      (log-info (format nil "Request completed")
                :request-id *current-request-id*
                :status status
                :duration-ms duration)))

(defmacro with-request-logging ((&key method uri) &body body)
  "Execute body with request logging"
  `(let* ((*current-request-id* (generate-request-id))
          (start-time (get-internal-real-time)))
     (log-request ,method ,uri :request-id *current-request-id*)
     (handler-case
         (let ((result (progn ,@body)))
           (let ((duration (/ (- (get-internal-real-time) start-time)
                             internal-time-units-per-second
                             1.0)))
             (log-response 200 (* duration 1000)))
           result)
       (error (e)
         (let ((duration (/ (- (get-internal-real-time) start-time)
                           internal-time-units-per-second
                           1.0)))
           (log-response 500 (* duration 1000) :error e))
         (error e)))))

;;; Cleanup

(defun close-all-handlers ()
  "Close all file handlers"
  (dolist (handler *log-handlers*)
    (when (typep handler 'file-handler)
      (when (handler-file-stream handler)
        (close (handler-file-stream handler))
        (setf (handler-file-stream handler) nil)))))

;;; Example usage:
;;;
;;; ;; Basic logging
;;; (log-info "Server started" :port 7777)
;;; (log-error "Database connection failed" :error "Connection timeout")
;;;
;;; ;; Configure logging
;;; (configure-logging :level +debug+
;;;                    :handlers (list (make-instance 'console-handler)
;;;                                   (make-instance 'rotating-file-handler
;;;                                                 :file-path "~/.hemis/logs/app.log"
;;;                                                 :max-size (* 10 1024 1024)
;;;                                                 :max-files 5)))
;;;
;;; ;; Request logging
;;; (with-request-logging (:method "POST" :uri "/api")
;;;   (handle-api-request))
