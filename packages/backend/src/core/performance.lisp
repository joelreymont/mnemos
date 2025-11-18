;;;; performance.lisp
;;;; Performance optimization utilities for Hemis

(in-package :hemis.core)

;;; ----------------------------------------------------------------------------
;;; Benchmarking
;;; ----------------------------------------------------------------------------

(defstruct benchmark-result
  "Result of a benchmark run"
  (name nil :type (or null string))
  (iterations 0 :type integer)
  (total-time-ms 0.0 :type number)
  (avg-time-ms 0.0 :type number)
  (min-time-ms most-positive-fixnum :type number)
  (max-time-ms 0.0 :type number)
  (ops-per-sec 0.0 :type number))

(defmacro benchmark (name iterations &body body)
  "Benchmark BODY for ITERATIONS times and return results.

   Example:
   (benchmark \"symbol-lookup\" 1000
     (lookup-symbol \"factorial\"))"
  (let ((start-var (gensym "START"))
        (end-var (gensym "END"))
        (duration-var (gensym "DURATION"))
        (times-var (gensym "TIMES"))
        (i-var (gensym "I")))
    `(let ((,times-var nil))
       (dotimes (,i-var ,iterations)
         (let ((,start-var (get-internal-real-time)))
           (progn ,@body)
           (let ((,end-var (get-internal-real-time)))
             (let ((,duration-var (/ (* 1000.0 (- ,end-var ,start-var))
                                    internal-time-units-per-second)))
               (push ,duration-var ,times-var)))))
       (let* ((sorted-times (sort ,times-var #'<))
              (total-time (reduce #'+ sorted-times))
              (avg-time (/ total-time ,iterations))
              (min-time (first sorted-times))
              (max-time (car (last sorted-times)))
              (ops-per-sec (if (> avg-time 0)
                              (/ 1000.0 avg-time)
                              0.0)))
         (make-benchmark-result
          :name ,name
          :iterations ,iterations
          :total-time-ms total-time
          :avg-time-ms avg-time
          :min-time-ms min-time
          :max-time-ms max-time
          :ops-per-sec ops-per-sec)))))

(defun print-benchmark-result (result)
  "Print benchmark result in human-readable format."
  (format t "~%Benchmark: ~A~%" (benchmark-result-name result))
  (format t "  Iterations: ~D~%" (benchmark-result-iterations result))
  (format t "  Total time: ~,2F ms~%" (benchmark-result-total-time-ms result))
  (format t "  Average:    ~,4F ms~%" (benchmark-result-avg-time-ms result))
  (format t "  Min:        ~,4F ms~%" (benchmark-result-min-time-ms result))
  (format t "  Max:        ~,4F ms~%" (benchmark-result-max-time-ms result))
  (format t "  Throughput: ~,0F ops/sec~%" (benchmark-result-ops-per-sec result)))

(defun run-benchmarks (benchmark-specs)
  "Run multiple benchmarks and return results.

   Example:
   (run-benchmarks
     '((\"test1\" 100 (expensive-op))
       (\"test2\" 100 (another-op))))"
  (mapcar (lambda (spec)
            (destructuring-bind (name iterations &rest body) spec
              (eval `(benchmark ,name ,iterations ,@body))))
          benchmark-specs))

;;; ----------------------------------------------------------------------------
;;; Caching
;;; ----------------------------------------------------------------------------

(defstruct cache-entry
  "An entry in the cache"
  (key nil :type t)
  (value nil :type t)
  (timestamp 0 :type number)
  (hit-count 0 :type integer)
  (ttl 0 :type number))

(defstruct cache
  "A simple cache with TTL and size limits"
  (name nil :type (or null string))
  (storage (make-hash-table :test 'equal) :type hash-table)
  (max-size 1000 :type integer)
  (default-ttl 300 :type number)  ; 5 minutes default
  (hit-count 0 :type integer)
  (miss-count 0 :type integer))

(defun cache-get (cache key)
  "Get value from cache, returns (values value found-p)."
  (let ((entry (gethash key (cache-storage cache))))
    (if entry
        (let ((age (- (timestamp) (cache-entry-timestamp entry))))
          (if (< age (cache-entry-ttl entry))
              (progn
                (incf (cache-hit-count cache))
                (incf (cache-entry-hit-count entry))
                (values (cache-entry-value entry) t))
              (progn
                ;; Expired
                (remhash key (cache-storage cache))
                (incf (cache-miss-count cache))
                (values nil nil))))
        (progn
          (incf (cache-miss-count cache))
          (values nil nil)))))

(defun cache-put (cache key value &key (ttl nil))
  "Put value in cache with optional TTL."
  (let ((storage (cache-storage cache))
        (effective-ttl (or ttl (cache-default-ttl cache))))
    ;; Check size limit
    (when (>= (hash-table-count storage) (cache-max-size cache))
      ;; Evict least recently used entry
      (cache-evict-lru cache))
    ;; Store entry
    (setf (gethash key storage)
          (make-cache-entry
           :key key
           :value value
           :timestamp (timestamp)
           :hit-count 0
           :ttl effective-ttl))
    value))

(defun cache-evict-lru (cache)
  "Evict least recently used (oldest) entry from cache."
  (let ((storage (cache-storage cache))
        (oldest-key nil)
        (oldest-time most-positive-fixnum))
    (maphash (lambda (key entry)
               (when (< (cache-entry-timestamp entry) oldest-time)
                 (setf oldest-time (cache-entry-timestamp entry))
                 (setf oldest-key key)))
             storage)
    (when oldest-key
      (remhash oldest-key storage))))

(defun cache-clear (cache)
  "Clear all entries from cache."
  (clrhash (cache-storage cache))
  (setf (cache-hit-count cache) 0)
  (setf (cache-miss-count cache) 0))

(defun cache-stats (cache)
  "Get cache statistics."
  (let* ((storage (cache-storage cache))
         (total-requests (+ (cache-hit-count cache) (cache-miss-count cache)))
         (hit-rate (if (> total-requests 0)
                      (* 100.0 (/ (cache-hit-count cache) total-requests))
                      0.0)))
    (list :name (cache-name cache)
          :size (hash-table-count storage)
          :max-size (cache-max-size cache)
          :hits (cache-hit-count cache)
          :misses (cache-miss-count cache)
          :hit-rate hit-rate
          :total-requests total-requests)))

(defmacro with-cache (cache key &body body)
  "Execute BODY and cache result, or return cached value if available.

   Example:
   (with-cache *symbol-cache* symbol-name
     (expensive-symbol-lookup symbol-name))"
  (let ((value-var (gensym "VALUE"))
        (found-var (gensym "FOUND")))
    `(multiple-value-bind (,value-var ,found-var) (cache-get ,cache ,key)
       (if ,found-var
           ,value-var
           (let ((result (progn ,@body)))
             (cache-put ,cache ,key result)
             result)))))

;;; ----------------------------------------------------------------------------
;;; Global Caches
;;; ----------------------------------------------------------------------------

(defparameter *symbol-cache* (make-cache :name "symbols" :max-size 5000 :default-ttl 600)
  "Cache for symbol lookups")

(defparameter *file-cache* (make-cache :name "files" :max-size 1000 :default-ttl 300)
  "Cache for file contents")

(defparameter *query-cache* (make-cache :name "queries" :max-size 2000 :default-ttl 180)
  "Cache for query results")

;;; ----------------------------------------------------------------------------
;;; Memory Pool
;;; ----------------------------------------------------------------------------

(defstruct memory-pool
  "A simple memory pool for object reuse"
  (name nil :type (or null string))
  (objects nil :type list)
  (max-size 100 :type integer)
  (constructor nil :type (or null function))
  (allocations 0 :type integer)
  (reuses 0 :type integer))

(defun pool-acquire (pool)
  "Acquire an object from the pool."
  (if (memory-pool-objects pool)
      (progn
        (incf (memory-pool-reuses pool))
        (pop (memory-pool-objects pool)))
      (progn
        (incf (memory-pool-allocations pool))
        (funcall (memory-pool-constructor pool)))))

(defun pool-release (pool obj)
  "Release an object back to the pool."
  (when (< (length (memory-pool-objects pool)) (memory-pool-max-size pool))
    (push obj (memory-pool-objects pool))))

(defun pool-clear (pool)
  "Clear all objects from pool."
  (setf (memory-pool-objects pool) nil))

(defun pool-stats (pool)
  "Get pool statistics."
  (let* ((total-ops (+ (memory-pool-allocations pool) (memory-pool-reuses pool)))
         (reuse-rate (if (> total-ops 0)
                        (* 100.0 (/ (memory-pool-reuses pool) total-ops))
                        0.0)))
    (list :name (memory-pool-name pool)
          :size (length (memory-pool-objects pool))
          :max-size (memory-pool-max-size pool)
          :allocations (memory-pool-allocations pool)
          :reuses (memory-pool-reuses pool)
          :reuse-rate reuse-rate
          :total-ops total-ops)))

;;; ----------------------------------------------------------------------------
;;; Performance Utilities
;;; ----------------------------------------------------------------------------

(defun measure-memory (fn)
  "Measure memory allocation of FN execution."
  #+sbcl
  (let ((before (sb-ext:get-bytes-consed)))
    (funcall fn)
    (let ((after (sb-ext:get-bytes-consed)))
      (- after before)))
  #-sbcl
  (progn
    (funcall fn)
    0))

(defmacro with-memory-measurement (name &body body)
  "Execute BODY and report memory allocation.

   Example:
   (with-memory-measurement \"parse-file\"
     (parse-lisp-file path))"
  `(let ((bytes-allocated (measure-memory (lambda () ,@body))))
     (when (> bytes-allocated 0)
       (log-debug "Memory allocated for ~A: ~:D bytes (~,2F MB)"
                 ,name bytes-allocated (/ bytes-allocated 1024.0 1024.0)))
     bytes-allocated))

(defun format-bytes (bytes)
  "Format bytes into human-readable string."
  (cond
    ((< bytes 1024) (format nil "~D B" bytes))
    ((< bytes (* 1024 1024)) (format nil "~,2F KB" (/ bytes 1024.0)))
    ((< bytes (* 1024 1024 1024)) (format nil "~,2F MB" (/ bytes 1024.0 1024.0)))
    (t (format nil "~,2F GB" (/ bytes 1024.0 1024.0 1024.0)))))

(defun format-duration (ms)
  "Format milliseconds into human-readable string."
  (cond
    ((< ms 1) (format nil "~,3F ms" ms))
    ((< ms 1000) (format nil "~,2F ms" ms))
    ((< ms 60000) (format nil "~,2F sec" (/ ms 1000.0)))
    (t (format nil "~,2F min" (/ ms 60000.0)))))

;;; ----------------------------------------------------------------------------
;;; Performance Monitoring
;;; ----------------------------------------------------------------------------

(defstruct performance-monitor
  "Performance monitoring for specific operations"
  (name nil :type (or null string))
  (call-count 0 :type integer)
  (total-time-ms 0.0 :type number)
  (min-time-ms most-positive-fixnum :type number)
  (max-time-ms 0.0 :type number)
  (error-count 0 :type integer))

(defparameter *performance-monitors* (make-hash-table :test 'equal)
  "Hash table of performance monitors by name")

(defun get-performance-monitor (name)
  "Get or create performance monitor."
  (or (gethash name *performance-monitors*)
      (setf (gethash name *performance-monitors*)
            (make-performance-monitor :name name))))

(defmacro with-performance-monitoring (name &body body)
  "Execute BODY and record performance metrics.

   Example:
   (with-performance-monitoring \"index-project\"
     (index-project project))"
  (let ((monitor-var (gensym "MONITOR"))
        (start-var (gensym "START"))
        (result-var (gensym "RESULT"))
        (duration-var (gensym "DURATION")))
    `(let ((,monitor-var (get-performance-monitor ,name))
           (,start-var (get-internal-real-time)))
       (handler-case
           (let ((,result-var (progn ,@body)))
             (let ((,duration-var (/ (* 1000.0 (- (get-internal-real-time) ,start-var))
                                    internal-time-units-per-second)))
               (incf (performance-monitor-call-count ,monitor-var))
               (incf (performance-monitor-total-time-ms ,monitor-var) ,duration-var)
               (setf (performance-monitor-min-time-ms ,monitor-var)
                     (min (performance-monitor-min-time-ms ,monitor-var) ,duration-var))
               (setf (performance-monitor-max-time-ms ,monitor-var)
                     (max (performance-monitor-max-time-ms ,monitor-var) ,duration-var)))
             ,result-var)
         (error (e)
           (incf (performance-monitor-error-count ,monitor-var))
           (error e))))))

(defun get-performance-report ()
  "Get performance report for all monitored operations."
  (let ((report nil))
    (maphash (lambda (name monitor)
               (declare (ignore name))
               (when (or (> (performance-monitor-call-count monitor) 0)
                        (> (performance-monitor-error-count monitor) 0))
                 (let ((call-count (performance-monitor-call-count monitor))
                       (total-time (performance-monitor-total-time-ms monitor)))
                   (let ((avg-time (if (> call-count 0)
                                      (/ total-time call-count)
                                      0.0)))
                     (push (list :name (performance-monitor-name monitor)
                               :calls call-count
                               :total-time-ms total-time
                               :avg-time-ms avg-time
                               :min-time-ms (performance-monitor-min-time-ms monitor)
                               :max-time-ms (performance-monitor-max-time-ms monitor)
                               :errors (performance-monitor-error-count monitor))
                           report)))))
             *performance-monitors*)
    (sort report #'> :key (lambda (r) (getf r :total-time-ms)))))

(defun print-performance-report ()
  "Print performance report to *standard-output*."
  (let ((report (get-performance-report)))
    (format t "~%=== Performance Report ===~%~%")
    (format t "~30A ~10A ~12A ~12A ~12A ~12A ~8A~%"
            "Operation" "Calls" "Total (ms)" "Avg (ms)" "Min (ms)" "Max (ms)" "Errors")
    (format t "~110,,,'-A~%" "")
    (dolist (entry report)
      (format t "~30A ~10D ~12,2F ~12,4F ~12,4F ~12,4F ~8D~%"
              (getf entry :name)
              (getf entry :calls)
              (getf entry :total-time-ms)
              (getf entry :avg-time-ms)
              (getf entry :min-time-ms)
              (getf entry :max-time-ms)
              (getf entry :errors)))
    (format t "~%Total operations: ~D~%" (length report))))

(defun clear-performance-monitors ()
  "Clear all performance monitors."
  (clrhash *performance-monitors*)
  (log-info "Performance monitors cleared"))

;;; ----------------------------------------------------------------------------
;;; Initialization
;;; ----------------------------------------------------------------------------

(defun initialize-performance ()
  "Initialize performance subsystem."
  (cache-clear *symbol-cache*)
  (cache-clear *file-cache*)
  (cache-clear *query-cache*)
  (clear-performance-monitors)
  (log-info "Performance subsystem initialized"))
