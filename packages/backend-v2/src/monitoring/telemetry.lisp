(defpackage #:hemis-v2.monitoring
  (:use #:cl)
  (:export
   ;; Metrics
   #:record-metric
   #:increment-counter
   #:record-timing
   #:record-gauge

   ;; Metric types
   #:get-metrics
   #:get-metric
   #:reset-metrics

   ;; Health checks
   #:health-check
   #:add-health-check
   #:remove-health-check

   ;; Status
   #:system-status
   #:performance-stats

   ;; Configuration
   #:*telemetry-enabled*
   #:*metrics-retention*))

(in-package #:hemis-v2.monitoring)

;;; Configuration

(defparameter *telemetry-enabled* t
  "Whether telemetry collection is enabled")

(defparameter *metrics-retention* 3600
  "How long to retain metrics in seconds (default: 1 hour)")

;;; Metrics Storage

(defstruct metric
  "A single metric data point"
  name
  type  ; :counter, :gauge, :timing
  value
  timestamp
  labels)  ; Optional key-value pairs

(defparameter *metrics* (make-hash-table :test 'equal)
  "All collected metrics")

(defparameter *metrics-lock* (bt:make-lock "metrics-lock")
  "Lock for thread-safe metrics access")

;;; Metric Collection

(defun record-metric (name value &key (type :gauge) labels)
  "Record a metric data point"
  (when *telemetry-enabled*
    (bt:with-lock-held (*metrics-lock*)
      (let ((metric (make-metric :name name
                                 :type type
                                 :value value
                                 :timestamp (get-universal-time)
                                 :labels labels)))
        (push metric (gethash name *metrics* nil))

        ;; Cleanup old metrics
        (cleanup-old-metrics name)))))

(defun increment-counter (name &key (amount 1) labels)
  "Increment a counter metric"
  (record-metric name amount :type :counter :labels labels))

(defun record-timing (name duration-ms &key labels)
  "Record a timing metric in milliseconds"
  (record-metric name duration-ms :type :timing :labels labels))

(defun record-gauge (name value &key labels)
  "Record a gauge metric (current value)"
  (record-metric name value :type :gauge :labels labels))

(defun cleanup-old-metrics (name)
  "Remove metrics older than retention period"
  (let* ((metrics-list (gethash name *metrics*))
         (cutoff-time (- (get-universal-time) *metrics-retention*))
         (recent-metrics (remove-if (lambda (m)
                                     (< (metric-timestamp m) cutoff-time))
                                   metrics-list)))
    (setf (gethash name *metrics*) recent-metrics)))

;;; Metric Retrieval

(defun get-metrics (&optional name)
  "Get all metrics or metrics for a specific name"
  (bt:with-lock-held (*metrics-lock*)
    (if name
        (gethash name *metrics*)
        (let ((all-metrics nil))
          (maphash (lambda (k v)
                     (push (cons k v) all-metrics))
                   *metrics*)
          all-metrics))))

(defun get-metric (name &key (aggregation :latest))
  "Get aggregated value for a metric

Aggregations: :latest, :sum, :avg, :min, :max, :count"
  (let ((metrics (get-metrics name)))
    (when metrics
      (case aggregation
        (:latest
         (metric-value (first metrics)))
        (:sum
         (reduce #'+ metrics :key #'metric-value))
        (:avg
         (/ (reduce #'+ metrics :key #'metric-value)
            (length metrics)))
        (:min
         (reduce #'min metrics :key #'metric-value))
        (:max
         (reduce #'max metrics :key #'metric-value))
        (:count
         (length metrics))
        (t (metric-value (first metrics)))))))

(defun reset-metrics (&optional name)
  "Reset all metrics or specific metric"
  (bt:with-lock-held (*metrics-lock*)
    (if name
        (remhash name *metrics*)
        (clrhash *metrics*))))

;;; Common Metrics

(defun record-request (method duration-ms status-code)
  "Record an API request"
  (increment-counter "api.requests.total"
                    :labels (list :method method :status status-code))
  (record-timing "api.requests.duration"
                duration-ms
                :labels (list :method method)))

(defun record-database-query (query-type duration-ms)
  "Record a database query"
  (increment-counter "db.queries.total"
                    :labels (list :type query-type))
  (record-timing "db.queries.duration"
                duration-ms
                :labels (list :type query-type)))

(defun record-cache-hit (cache-name)
  "Record a cache hit"
  (increment-counter "cache.hits"
                    :labels (list :cache cache-name)))

(defun record-cache-miss (cache-name)
  "Record a cache miss"
  (increment-counter "cache.misses"
                    :labels (list :cache cache-name)))

(defun record-error (error-type)
  "Record an error occurrence"
  (increment-counter "errors.total"
                    :labels (list :type error-type)))

;;; Health Checks

(defparameter *health-checks* (make-hash-table :test 'equal)
  "Registered health check functions")

(defun add-health-check (name check-fn)
  "Add a health check function

check-fn should return (values status message) where status is :ok, :warning, or :error"
  (setf (gethash name *health-checks*) check-fn))

(defun remove-health-check (name)
  "Remove a health check"
  (remhash name *health-checks*))

(defun health-check ()
  "Run all health checks and return status"
  (let ((results nil)
        (overall-status :ok))
    (maphash (lambda (name check-fn)
               (handler-case
                   (multiple-value-bind (status message)
                       (funcall check-fn)
                     (push (list :name name :status status :message message)
                           results)
                     (when (eq status :error)
                       (setf overall-status :error))
                     (when (and (eq status :warning)
                               (eq overall-status :ok))
                       (setf overall-status :warning)))
                 (error (e)
                   (push (list :name name :status :error
                              :message (format nil "Check failed: ~A" e))
                         results)
                   (setf overall-status :error))))
             *health-checks*)
    (values overall-status (nreverse results))))

;;; Default Health Checks

(defun register-default-health-checks ()
  "Register default health checks"

  ;; Database check
  (add-health-check "database"
    (lambda ()
      (handler-case
          (progn
            (hemis-v2.notes:get-database)
            (values :ok "Database connection OK"))
        (error (e)
          (values :error (format nil "Database error: ~A" e))))))

  ;; Cache check
  (add-health-check "cache"
    (lambda ()
      (if hemis-v2.cache:*ast-cache*
          (let ((stats (hemis-v2.cache:cache-stats hemis-v2.cache:*ast-cache*)))
            (if (< (hemis-v2.cache:cache-hit-rate hemis-v2.cache:*ast-cache*) 0.3)
                (values :warning "Cache hit rate below 30%")
                (values :ok (format nil "Cache OK (hit rate: ~,2F)"
                                  (getf stats :hit-rate)))))
          (values :warning "Cache not initialized"))))

  ;; Memory check
  (add-health-check "memory"
    (lambda ()
      #+sbcl
      (let* ((dynamic-usage (sb-kernel:dynamic-usage))
             (usage-mb (/ dynamic-usage 1048576)))
        (cond
          ((> usage-mb 1000)
           (values :error (format nil "High memory usage: ~DMB" (floor usage-mb))))
          ((> usage-mb 500)
           (values :warning (format nil "Elevated memory usage: ~DMB" (floor usage-mb))))
          (t (values :ok (format nil "Memory OK: ~DMB" (floor usage-mb))))))
      #-sbcl
      (values :ok "Memory check not available"))))

;;; System Status

(defun system-status ()
  "Get complete system status"
  (multiple-value-bind (health-status health-checks)
      (health-check)
    (list :status health-status
          :timestamp (get-universal-time)
          :health-checks health-checks
          :metrics (get-metrics-summary)
          :cache (hemis-v2.cache:get-cache-stats)
          :backup (hemis-v2.backup:auto-backup-status))))

(defun get-metrics-summary ()
  "Get summary of key metrics"
  (list :requests-total (get-metric "api.requests.total" :aggregation :sum)
        :requests-avg-duration (get-metric "api.requests.duration" :aggregation :avg)
        :cache-hits (get-metric "cache.hits" :aggregation :sum)
        :cache-misses (get-metric "cache.misses" :aggregation :sum)
        :db-queries (get-metric "db.queries.total" :aggregation :sum)
        :errors (get-metric "errors.total" :aggregation :sum)))

(defun performance-stats ()
  "Get performance statistics"
  (list :cache-hit-rate (let ((hits (or (get-metric "cache.hits" :aggregation :sum) 0))
                             (misses (or (get-metric "cache.misses" :aggregation :sum) 0)))
                         (if (zerop (+ hits misses))
                             0.0
                             (/ hits (+ hits misses) 1.0)))
        :avg-request-duration (get-metric "api.requests.duration" :aggregation :avg)
        :avg-db-query-duration (get-metric "db.queries.duration" :aggregation :avg)
        :requests-per-minute (let ((metrics (get-metrics "api.requests.total")))
                               (if metrics
                                   (/ (length metrics) 60.0)
                                   0.0))))

;;; Macro for timing operations

(defmacro with-timing ((metric-name &key labels) &body body)
  "Execute body and record timing"
  `(let ((start-time (get-internal-real-time)))
     (unwind-protect
         (progn ,@body)
       (let ((duration-ms (/ (- (get-internal-real-time) start-time)
                            internal-time-units-per-second
                            0.001)))
         (record-timing ,metric-name duration-ms :labels ,labels)))))

(defmacro with-request-tracking ((method) &body body)
  "Execute body and track request metrics"
  (let ((start-var (gensym "START"))
        (status-var (gensym "STATUS"))
        (result-var (gensym "RESULT")))
    `(let ((,start-var (get-internal-real-time))
           (,status-var 200))
       (let ((,result-var
               (handler-case
                   (progn ,@body)
                 (error (e)
                   (setf ,status-var 500)
                   (record-error (type-of e))
                   (error e)))))
         (let ((duration-ms (/ (- (get-internal-real-time) ,start-var)
                              internal-time-units-per-second
                              0.001)))
           (record-request ,method duration-ms ,status-var))
         ,result-var))))

;;; Export endpoint

(defun metrics-report ()
  "Generate metrics report in JSON format"
  (jonathan:to-json
   (list :timestamp (get-universal-time)
         :system (system-status)
         :performance (performance-stats)
         :metrics (get-metrics))
   :from :alist))

;;; Initialize on load
(register-default-health-checks)

;;; Example usage:
;;;
;;; ;; Record metrics
;;; (increment-counter "notes.created")
;;; (record-timing "parse.duration" 42.5)
;;; (record-gauge "notes.count" 1234)
;;;
;;; ;; Track request
;;; (with-request-tracking ("notes.create")
;;;   (create-note ...))
;;;
;;; ;; Time an operation
;;; (with-timing ("heavy.computation")
;;;   (do-expensive-work))
;;;
;;; ;; Health check
;;; (health-check)
;;;
;;; ;; System status
;;; (system-status)
;;;
;;; ;; Performance stats
;;; (performance-stats)
