;;;; monitoring.lisp
;;;; System monitoring and health checks for Hemis

(in-package :hemis.core)

;;; ----------------------------------------------------------------------------
;;; Metrics Storage
;;; ----------------------------------------------------------------------------

(defstruct metric
  "A single metric measurement"
  (name nil :type (or null string))
  (value 0 :type number)
  (timestamp 0 :type number)
  (tags nil :type list))

(defparameter *metrics* (make-hash-table :test 'equal)
  "Hash table storing metrics by name")

(defparameter *metric-history-size* 100
  "Number of metric values to keep in history")

;;; ----------------------------------------------------------------------------
;;; Metric Recording
;;; ----------------------------------------------------------------------------

(defun record-metric (name value &key tags)
  "Record a metric value with optional tags.

   Example:
   (record-metric \"index.files.count\" 42 :tags '(:project \"hemis\"))"
  (let ((metric (make-metric
                 :name name
                 :value value
                 :timestamp (timestamp)
                 :tags tags)))
    (let ((history (gethash name *metrics*)))
      (if history
          (progn
            ;; Add to history, keep only last N entries
            (push metric history)
            (when (> (length history) *metric-history-size*)
              (setf history (subseq history 0 *metric-history-size*)))
            (setf (gethash name *metrics*) history))
          ;; Create new history
          (setf (gethash name *metrics*) (list metric))))))

(defun get-metric (name)
  "Get current (most recent) value of metric"
  (let ((history (gethash name *metrics*)))
    (when history
      (metric-value (first history)))))

(defun get-metric-history (name &optional (count 10))
  "Get last COUNT values of metric"
  (let ((history (gethash name *metrics*)))
    (when history
      (subseq history 0 (min count (length history))))))

(defun clear-metrics ()
  "Clear all recorded metrics"
  (clrhash *metrics*))

;;; ----------------------------------------------------------------------------
;;; System Metrics
;;; ----------------------------------------------------------------------------

(defun get-memory-usage ()
  "Get current memory usage in bytes"
  #+sbcl
  (sb-ext:get-bytes-consed)
  #+ccl
  (ccl::total-bytes-allocated)
  #-(or sbcl ccl)
  0)

(defun get-thread-count ()
  "Get number of running threads"
  #+sbcl
  (length (sb-thread:list-all-threads))
  #+ccl
  (length (ccl:all-processes))
  #-(or sbcl ccl)
  1)

(defun get-gc-stats ()
  "Get garbage collection statistics"
  #+sbcl
  (list :bytes-consed (sb-ext:get-bytes-consed))
  #-(or sbcl)
  (list :bytes-consed 0))

(defun collect-system-metrics ()
  "Collect all system metrics"
  (record-metric "system.memory.bytes" (get-memory-usage))
  (record-metric "system.threads.count" (get-thread-count))
  (let ((gc-stats (get-gc-stats)))
    (record-metric "system.gc.bytes-consed" (getf gc-stats :bytes-consed))))

;;; ----------------------------------------------------------------------------
;;; Application Metrics
;;; ----------------------------------------------------------------------------

(defparameter *request-count* 0
  "Total number of requests processed")

(defparameter *request-times* nil
  "List of recent request times")

(defparameter *error-count* 0
  "Total number of errors")

(defun record-request (duration-ms)
  "Record a request with its duration"
  (incf *request-count*)
  (push duration-ms *request-times*)
  (when (> (length *request-times*) 100)
    (setf *request-times* (subseq *request-times* 0 100)))
  (record-metric "requests.count" *request-count*)
  (record-metric "requests.duration-ms" duration-ms))

(defun record-error ()
  "Record an error occurrence"
  (incf *error-count*)
  (record-metric "errors.count" *error-count*))

(defun get-request-stats ()
  "Get request statistics"
  (let ((times *request-times*))
    (if times
        (let ((sorted (sort (copy-list times) #'<))
              (count (length times)))
          (list :total-count *request-count*
                :recent-count count
                :avg-ms (/ (reduce #'+ times) count)
                :p50-ms (nth (floor (* count 0.5)) sorted)
                :p95-ms (nth (floor (* count 0.95)) sorted)
                :p99-ms (nth (floor (* count 0.99)) sorted)))
        (list :total-count *request-count*
              :recent-count 0
              :avg-ms 0
              :p50-ms 0
              :p95-ms 0
              :p99-ms 0))))

;;; ----------------------------------------------------------------------------
;;; Health Checks
;;; ----------------------------------------------------------------------------

(defstruct health-check
  "A health check definition"
  (name nil :type (or null string))
  (function nil :type (or null function))
  (critical-p t :type boolean)
  (timeout-ms 5000 :type number))

(defparameter *health-checks* nil
  "List of registered health checks")

(defun register-health-check (name function &key (critical-p t) (timeout-ms 5000))
  "Register a health check.

   Example:
   (register-health-check \"database\"
                         (lambda () (database-connected-p))
                         :critical-p t
                         :timeout-ms 2000)"
  (let ((check (make-health-check
                :name name
                :function function
                :critical-p critical-p
                :timeout-ms timeout-ms)))
    (setf *health-checks* (remove name *health-checks*
                                  :key #'health-check-name
                                  :test #'string=))
    (push check *health-checks*)))

(defun run-health-check (check)
  "Run a single health check and return result"
  (let ((start-time (get-internal-real-time))
        (result nil)
        (error-msg nil))
    (handler-case
        (progn
          (setf result (funcall (health-check-function check)))
          (list :name (health-check-name check)
                :status (if result :healthy :unhealthy)
                :critical (health-check-critical-p check)
                :duration-ms (/ (* 1000 (- (get-internal-real-time) start-time))
                              internal-time-units-per-second)))
      (error (e)
        (setf error-msg (format nil "~A" e))
        (list :name (health-check-name check)
              :status :error
              :critical (health-check-critical-p check)
              :error error-msg
              :duration-ms (/ (* 1000 (- (get-internal-real-time) start-time))
                            internal-time-units-per-second))))))

(defun run-all-health-checks ()
  "Run all registered health checks"
  (let ((results (mapcar #'run-health-check *health-checks*)))
    (let ((healthy (every (lambda (r) (eq (getf r :status) :healthy)) results))
          (critical-unhealthy (some (lambda (r)
                                      (and (getf r :critical)
                                           (not (eq (getf r :status) :healthy))))
                                   results)))
      (list :status (cond
                      (critical-unhealthy :critical)
                      (healthy :healthy)
                      (t :degraded))
            :checks results
            :timestamp (timestamp)))))

;;; ----------------------------------------------------------------------------
;;; Health Check Endpoint
;;; ----------------------------------------------------------------------------

(defun health-check-response ()
  "Generate health check response (for HTTP endpoint).
   Returns: (status-code . response-plist)"
  (let ((health (run-all-health-checks)))
    (case (getf health :status)
      (:healthy (cons 200 health))
      (:degraded (cons 200 health))  ; 200 but with warnings
      (:critical (cons 503 health))  ; 503 Service Unavailable
      (t (cons 500 health)))))

;;; ----------------------------------------------------------------------------
;;; Standard Health Checks
;;; ----------------------------------------------------------------------------

(defun register-standard-health-checks ()
  "Register standard health checks"

  ;; Basic liveness check
  (register-health-check "liveness"
                        (lambda () t)
                        :critical-p t
                        :timeout-ms 100)

  ;; Memory check
  (register-health-check "memory"
                        (lambda ()
                          (< (get-memory-usage) (* 1024 1024 1024))) ; < 1GB
                        :critical-p nil
                        :timeout-ms 500)

  ;; Thread count check
  (register-health-check "threads"
                        (lambda ()
                          (< (get-thread-count) 100))
                        :critical-p nil
                        :timeout-ms 500))

;;; ----------------------------------------------------------------------------
;;; Performance Profiling
;;; ----------------------------------------------------------------------------

(defstruct profile-entry
  "An entry in the profiling data"
  (name nil :type (or null string))
  (count 0 :type integer)
  (total-time-ms 0 :type number)
  (min-time-ms most-positive-fixnum :type number)
  (max-time-ms 0 :type number))

(defparameter *profile-data* (make-hash-table :test 'equal)
  "Hash table storing profiling data")

(defparameter *profiling-enabled* nil
  "Whether profiling is enabled")

(defun enable-profiling ()
  "Enable performance profiling"
  (setf *profiling-enabled* t)
  (log-info "Performance profiling enabled"))

(defun disable-profiling ()
  "Disable performance profiling"
  (setf *profiling-enabled* nil)
  (log-info "Performance profiling disabled"))

(defun reset-profiling ()
  "Reset profiling data"
  (clrhash *profile-data*)
  (log-info "Profiling data reset"))

(defmacro with-profiling (name &body body)
  "Execute BODY and record profiling data.

   Example:
   (with-profiling \"index-project\"
     (index-project project))"
  (let ((start-var (gensym "START"))
        (result-var (gensym "RESULT"))
        (duration-var (gensym "DURATION")))
    `(if *profiling-enabled*
         (let ((,start-var (get-internal-real-time)))
           (let ((,result-var (progn ,@body)))
             (let ((,duration-var (/ (* 1000 (- (get-internal-real-time) ,start-var))
                                    internal-time-units-per-second)))
               (record-profile-entry ,name ,duration-var))
             ,result-var))
         (progn ,@body))))

(defun record-profile-entry (name duration-ms)
  "Record a profiling entry"
  (let ((entry (gethash name *profile-data*)))
    (if entry
        (progn
          (incf (profile-entry-count entry))
          (incf (profile-entry-total-time-ms entry) duration-ms)
          (setf (profile-entry-min-time-ms entry)
                (min (profile-entry-min-time-ms entry) duration-ms))
          (setf (profile-entry-max-time-ms entry)
                (max (profile-entry-max-time-ms entry) duration-ms)))
        (setf (gethash name *profile-data*)
              (make-profile-entry
               :name name
               :count 1
               :total-time-ms duration-ms
               :min-time-ms duration-ms
               :max-time-ms duration-ms)))))

(defun get-profile-report ()
  "Get profiling report"
  (let ((entries nil))
    (maphash (lambda (name entry)
               (declare (ignore name))
               (let ((avg-time (/ (profile-entry-total-time-ms entry)
                                 (profile-entry-count entry))))
                 (push (list :name (profile-entry-name entry)
                           :count (profile-entry-count entry)
                           :total-time-ms (profile-entry-total-time-ms entry)
                           :avg-time-ms avg-time
                           :min-time-ms (profile-entry-min-time-ms entry)
                           :max-time-ms (profile-entry-max-time-ms entry))
                       entries)))
             *profile-data*)
    (sort entries #'> :key (lambda (e) (getf e :total-time-ms)))))

(defun print-profile-report ()
  "Print profiling report to *standard-output*"
  (let ((report (get-profile-report)))
    (format t "~%=== Performance Profile Report ===~%~%")
    (format t "~30A ~8A ~12A ~12A ~12A ~12A~%"
            "Function" "Count" "Total (ms)" "Avg (ms)" "Min (ms)" "Max (ms)")
    (format t "~80,,,'-A~%" "")
    (dolist (entry report)
      (format t "~30A ~8D ~12,2F ~12,2F ~12,2F ~12,2F~%"
              (getf entry :name)
              (getf entry :count)
              (getf entry :total-time-ms)
              (getf entry :avg-time-ms)
              (getf entry :min-time-ms)
              (getf entry :max-time-ms)))
    (format t "~%Total entries: ~D~%" (length report))))

;;; ----------------------------------------------------------------------------
;;; Initialization
;;; ----------------------------------------------------------------------------

(defun initialize-monitoring ()
  "Initialize monitoring system"
  (clear-metrics)
  (setf *request-count* 0)
  (setf *request-times* nil)
  (setf *error-count* 0)
  (register-standard-health-checks)
  (log-info "Monitoring system initialized"))
