;;;; logging.lisp
;;;; Enhanced structured logging system for Hemis

(in-package :hemis.core)

;;; ----------------------------------------------------------------------------
;;; Logging Configuration
;;; ----------------------------------------------------------------------------

(defparameter *log-format* :text
  "Log output format. One of :text or :json")

(defparameter *log-file* nil
  "Path to log file. If NIL, logs to *log-stream*")

(defparameter *log-max-size* (* 10 1024 1024)
  "Maximum log file size in bytes before rotation (default 10MB)")

(defparameter *log-keep-count* 10
  "Number of rotated log files to keep")

(defparameter *module-log-levels* (make-hash-table :test 'equal)
  "Hash table mapping module names to their log levels")

(defparameter *enable-caller-info* nil
  "If T, include file/line info in logs (impacts performance)")

;;; ----------------------------------------------------------------------------
;;; Log Level Management
;;; ----------------------------------------------------------------------------

(defun set-log-level (level &optional module)
  "Set log level globally or for a specific module.
   Level should be one of :trace :debug :info :warn :error :fatal"
  (if module
      (setf (gethash (string-upcase (string module)) *module-log-levels*) level)
      (setf *log-level* level)))

(defun get-log-level (&optional module)
  "Get log level for module, or global level if module not specified"
  (if module
      (gethash (string-upcase (string module)) *module-log-levels* *log-level*)
      *log-level*))

(defun log-level-value (level)
  "Get numeric value for log level for comparison"
  (case level
    (:trace 0)
    (:debug 1)
    (:info 2)
    (:warn 3)
    (:error 4)
    (:fatal 5)
    (t 2))) ; default to :info

(defun should-log-p (level module)
  "Check if message at LEVEL for MODULE should be logged"
  (let ((current-level (get-log-level module))
        (msg-level level))
    (>= (log-level-value msg-level) (log-level-value current-level))))

;;; ----------------------------------------------------------------------------
;;; Log File Rotation
;;; ----------------------------------------------------------------------------

(defun log-file-size ()
  "Get current log file size in bytes"
  (when (and *log-file* (probe-file *log-file*))
    (with-open-file (stream *log-file* :direction :input
                            :if-does-not-exist nil)
      (when stream
        (file-length stream)))))

(defun rotate-log-file ()
  "Rotate log file if it exceeds max size"
  (when (and *log-file* (probe-file *log-file*))
    (let ((size (log-file-size)))
      (when (and size (> size *log-max-size*))
        ;; Rotate files: .log.9 -> delete, .log.8 -> .log.9, ..., .log -> .log.1
        (loop for i from (1- *log-keep-count*) downto 1 do
          (let ((old-file (format nil "~A.~A" *log-file* i))
                (new-file (format nil "~A.~A" *log-file* (1+ i))))
            (when (probe-file old-file)
              (if (= (1+ i) *log-keep-count*)
                  (delete-file old-file)
                  (rename-file old-file new-file)))))
        ;; Rename current log to .log.1
        (rename-file *log-file* (format nil "~A.1" *log-file*))
        (log-info "Log file rotated")))))

;;; ----------------------------------------------------------------------------
;;; Structured Logging
;;; ----------------------------------------------------------------------------

(defun escape-json-string (str)
  "Escape string for JSON output"
  (with-output-to-string (out)
    (loop for char across str do
      (case char
        (#\" (write-string "\\\"" out))
        (#\\ (write-string "\\\\" out))
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (#\Tab (write-string "\\t" out))
        (t (write-char char out))))))

(defun format-context-json (context)
  "Format context hash table as JSON"
  (if (null context)
      "{}"
      (with-output-to-string (out)
        (write-string "{" out)
        (let ((first t))
          (maphash (lambda (key value)
                     (unless first (write-string "," out))
                     (setf first nil)
                     (format out "\"~A\":~A"
                             (escape-json-string (string key))
                             (cond
                               ((numberp value) value)
                               ((or (eq value t) (eq value nil))
                                (if value "true" "false"))
                               ((stringp value)
                                (format nil "\"~A\"" (escape-json-string value)))
                               (t (format nil "\"~A\""
                                         (escape-json-string (princ-to-string value)))))))
                   context))
        (write-string "}" out))))

(defun format-log-json (timestamp level module message context)
  "Format log message as JSON"
  (format nil "{\"timestamp\":\"~A\",\"level\":\"~A\",\"module\":\"~A\",\"message\":\"~A\",\"context\":~A}"
          timestamp
          (string-downcase (symbol-name level))
          (or module "core")
          (escape-json-string message)
          (format-context-json context)))

(defun format-log-text (timestamp level module message context)
  "Format log message as human-readable text"
  (if context
      (format nil "[~A] [~A] [~A] ~A ~A"
              timestamp
              (string-upcase (symbol-name level))
              (or module "core")
              message
              (with-output-to-string (out)
                (write-string "{" out)
                (let ((first t))
                  (maphash (lambda (k v)
                             (unless first (write-string " " out))
                             (setf first nil)
                             (format out "~A=~A" k v))
                           context))
                (write-string "}" out)))
      (format nil "[~A] [~A] [~A] ~A"
              timestamp
              (string-upcase (symbol-name level))
              (or module "core")
              message)))

;;; ----------------------------------------------------------------------------
;;; Core Logging Function
;;; ----------------------------------------------------------------------------

(defun write-log (level module message &optional context)
  "Write a log message with optional structured context.

   Parameters:
   - level: Log level (:trace :debug :info :warn :error :fatal)
   - module: Module name (string or symbol)
   - message: Log message string
   - context: Optional hash table with structured data"
  (when (should-log-p level module)
    (rotate-log-file)

    (let* ((timestamp (format-timestamp (timestamp)))
           (formatted-msg (case *log-format*
                           (:json (format-log-json timestamp level module message context))
                           (t (format-log-text timestamp level module message context))))
           (output-stream (if *log-file*
                             (open *log-file* :direction :output
                                   :if-exists :append
                                   :if-does-not-exist :create)
                             *log-stream*)))
      (unwind-protect
          (progn
            (write-line formatted-msg output-stream)
            (force-output output-stream))
        (when (and *log-file* output-stream)
          (close output-stream))))))

;;; ----------------------------------------------------------------------------
;;; Convenience Logging Macros
;;; ----------------------------------------------------------------------------

(defmacro with-log-context (context-bindings &body body)
  "Execute BODY with logging context.
   Context-bindings should be a plist of key-value pairs."
  (let ((context-var (gensym "CONTEXT")))
    `(let ((,context-var (make-hash-table :test 'equal)))
       ,@(loop for (key value) on context-bindings by #'cddr
               collect `(setf (gethash ,(string key) ,context-var) ,value))
       ,@body)))

(defmacro log-with-context (level module message &rest context-pairs)
  "Log message with structured context.

   Example:
   (log-with-context :info \"hemis.index\" \"Project indexed\"
                     :project-id \"proj-123\"
                     :file-count 42
                     :duration-ms 234)"
  (let ((context-var (gensym "CONTEXT")))
    `(let ((,context-var (make-hash-table :test 'equal)))
       ,@(loop for (key value) on context-pairs by #'cddr
               collect `(setf (gethash ,(string-downcase (string key)) ,context-var) ,value))
       (write-log ,level ,module ,message ,context-var))))

;;; ----------------------------------------------------------------------------
;;; Enhanced Logging Functions
;;; ----------------------------------------------------------------------------

(defun log-trace (module format-string &rest args)
  "Log a trace message"
  (write-log :trace module (apply #'format nil format-string args)))

;; Update existing log functions to include module support
(defun log-debug-module (module format-string &rest args)
  "Log a debug message with module"
  (write-log :debug module (apply #'format nil format-string args)))

(defun log-info-module (module format-string &rest args)
  "Log an info message with module"
  (write-log :info module (apply #'format nil format-string args)))

(defun log-warn-module (module format-string &rest args)
  "Log a warning message with module"
  (write-log :warn module (apply #'format nil format-string args)))

(defun log-error-module (module format-string &rest args)
  "Log an error message with module"
  (write-log :error module (apply #'format nil format-string args)))

(defun log-fatal (module format-string &rest args)
  "Log a fatal error message"
  (write-log :fatal module (apply #'format nil format-string args)))

;;; ----------------------------------------------------------------------------
;;; Performance Logging
;;; ----------------------------------------------------------------------------

(defmacro with-timing ((name &optional (level :info) (module "core")) &body body)
  "Execute BODY and log execution time.

   Example:
   (with-timing (\"index-project\" :info \"hemis.index\")
     (index-project project))"
  (let ((start-var (gensym "START"))
        (result-var (gensym "RESULT"))
        (duration-var (gensym "DURATION")))
    `(let ((,start-var (get-internal-real-time)))
       (let ((,result-var (progn ,@body)))
         (let ((,duration-var (/ (- (get-internal-real-time) ,start-var)
                                internal-time-units-per-second)))
           (log-with-context ,level ,module
                           (format nil "~A completed" ,name)
                           :duration-sec ,duration-var))
         ,result-var))))

;;; ----------------------------------------------------------------------------
;;; Log Analysis Helpers
;;; ----------------------------------------------------------------------------

(defun tail-log (&optional (lines 50))
  "Return last N lines of log file"
  (when (and *log-file* (probe-file *log-file*))
    (with-open-file (stream *log-file* :direction :input)
      (let ((all-lines (loop for line = (read-line stream nil nil)
                            while line
                            collect line)))
        (subseq all-lines (max 0 (- (length all-lines) lines)))))))

(defun grep-log (pattern &optional (file *log-file*))
  "Search log file for pattern"
  (when (and file (probe-file file))
    (with-open-file (stream file :direction :input)
      (loop for line = (read-line stream nil nil)
            while line
            when (search pattern line :test #'char-equal)
            collect line))))

;;; ----------------------------------------------------------------------------
;;; Initialization
;;; ----------------------------------------------------------------------------

(defun initialize-logging (&key (level :info) (format :text) (file nil))
  "Initialize logging system with configuration.

   Example:
   (initialize-logging :level :debug :format :json :file \"/var/log/hemis.log\")"
  (setf *log-level* level)
  (setf *log-format* format)
  (setf *log-file* file)
  (when file
    (ensure-directories-exist file))
  (log-info "Logging system initialized"))
