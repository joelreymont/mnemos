;;;; test-performance.lisp
;;;; Test performance optimization features

;; Load ASDF (includes UIOP)
(require :asdf)

;; Load files in order
(load "src/core/package.lisp")
(load "src/core/types.lisp")
(load "src/core/utils.lisp")
(load "src/core/errors.lisp")
(load "src/core/logging.lisp")
(load "src/core/monitoring.lisp")
(load "src/core/recovery.lisp")
(load "src/core/performance.lisp")

(in-package :hemis.core)

(defun test-pass (msg)
  (format t "  ✓ ~A~%" msg))

(defun test-fail (msg)
  (format t "  ✗ ~A~%" msg)
  (error "Test failed: ~A" msg))

(format t "~%=== Testing Performance Features ===~%~%")

;;; ----------------------------------------------------------------------------
;;; Test Benchmarking
;;; ----------------------------------------------------------------------------

(format t "Test 1: Simple benchmark...~%")
(progn
  (let ((result (benchmark "test-op" 10
                  (sleep 0.001))))
    (assert (string= (benchmark-result-name result) "test-op"))
    (assert (= (benchmark-result-iterations result) 10))
    (assert (> (benchmark-result-avg-time-ms result) 0)))
  (test-pass "Benchmarking works"))

(format t "~%Test 2: Benchmark result formatting...~%")
(progn
  (let ((result (benchmark "format-test" 5
                  (+ 1 1))))
    (print-benchmark-result result))
  (test-pass "Benchmark result formatting works"))

;;; ----------------------------------------------------------------------------
;;; Test Caching
;;; ----------------------------------------------------------------------------

(format t "~%Test 3: Cache creation and basic operations...~%")
(progn
  (let ((cache (make-cache :name "test" :max-size 10 :default-ttl 60)))
    (assert (string= (cache-name cache) "test"))
    (assert (= (cache-max-size cache) 10))

    ;; Put and get
    (cache-put cache "key1" "value1")
    (multiple-value-bind (value found) (cache-get cache "key1")
      (assert found)
      (assert (string= value "value1")))

    ;; Miss
    (multiple-value-bind (value found) (cache-get cache "key2")
      (assert (not found))
      (assert (null value))))
  (test-pass "Cache basic operations work"))

(format t "~%Test 4: Cache statistics...~%")
(progn
  (let ((cache (make-cache :name "stats-test" :max-size 10)))
    (cache-put cache "k1" "v1")
    (cache-get cache "k1")  ; hit
    (cache-get cache "k2")  ; miss
    (cache-get cache "k1")  ; hit

    (let ((stats (cache-stats cache)))
      (assert (= (getf stats :hits) 2))
      (assert (= (getf stats :misses) 1))
      (assert (= (getf stats :size) 1))))
  (test-pass "Cache statistics work"))

(format t "~%Test 5: Cache eviction...~%")
(progn
  (let ((cache (make-cache :name "evict-test" :max-size 3)))
    ;; Fill cache
    (cache-put cache "k1" "v1")
    (cache-put cache "k2" "v2")
    (cache-put cache "k3" "v3")

    (assert (= (hash-table-count (cache-storage cache)) 3))

    ;; Add one more - should evict oldest
    (sleep 0.01)  ; Ensure time difference
    (cache-put cache "k4" "v4")

    (assert (= (hash-table-count (cache-storage cache)) 3)))
  (test-pass "Cache eviction works"))

(format t "~%Test 6: with-cache macro...~%")
(progn
  (let ((cache (make-cache :name "macro-test" :max-size 10))
        (call-count 0))
    ;; First call - should execute body
    (let ((result (with-cache cache "test-key"
                    (incf call-count)
                    "computed-value")))
      (assert (string= result "computed-value"))
      (assert (= call-count 1)))

    ;; Second call - should use cache
    (let ((result (with-cache cache "test-key"
                    (incf call-count)
                    "computed-value")))
      (assert (string= result "computed-value"))
      (assert (= call-count 1))))
  (test-pass "with-cache macro works"))

(format t "~%Test 7: Cache TTL expiration...~%")
(progn
  (let ((cache (make-cache :name "ttl-test" :default-ttl 1)))  ; 1 second TTL
    (cache-put cache "expiring-key" "value")

    ;; Should be present
    (multiple-value-bind (value found) (cache-get cache "expiring-key")
      (assert found)
      (assert (string= value "value")))

    ;; Wait for expiration (1.5 seconds to ensure it expires)
    (sleep 1.5)

    ;; Should be expired
    (multiple-value-bind (value found) (cache-get cache "expiring-key")
      (declare (ignore value))
      (assert (not found))))
  (test-pass "Cache TTL expiration works"))

;;; ----------------------------------------------------------------------------
;;; Test Memory Pool
;;; ----------------------------------------------------------------------------

(format t "~%Test 8: Memory pool creation and acquire/release...~%")
(progn
  (let ((pool (make-memory-pool :name "test-pool"
                                :max-size 5
                                :constructor (lambda () (make-hash-table)))))
    ;; Acquire (should allocate)
    (let ((obj1 (pool-acquire pool)))
      (assert (hash-table-p obj1))
      (assert (= (memory-pool-allocations pool) 1))
      (assert (= (memory-pool-reuses pool) 0))

      ;; Release
      (pool-release pool obj1)
      (assert (= (length (memory-pool-objects pool)) 1))

      ;; Acquire again (should reuse)
      (let ((obj2 (pool-acquire pool)))
        (assert (eq obj1 obj2))
        (assert (= (memory-pool-allocations pool) 1))
        (assert (= (memory-pool-reuses pool) 1)))))
  (test-pass "Memory pool works"))

(format t "~%Test 9: Memory pool stats...~%")
(progn
  (let ((pool (make-memory-pool :name "stats-pool"
                                :max-size 3
                                :constructor (lambda () (list)))))
    (let ((obj1 (pool-acquire pool)))
      (pool-release pool obj1)
      (let ((obj2 (pool-acquire pool)))
        (declare (ignore obj2))
        (let ((stats (pool-stats pool)))
          (assert (= (getf stats :allocations) 1))
          (assert (= (getf stats :reuses) 1))
          (assert (= (getf stats :total-ops) 2))))))
  (test-pass "Memory pool statistics work"))

;;; ----------------------------------------------------------------------------
;;; Test Performance Utilities
;;; ----------------------------------------------------------------------------

(format t "~%Test 10: Format bytes...~%")
(progn
  (assert (string= (format-bytes 512) "512 B"))
  (assert (search "KB" (format-bytes 2048)))
  (assert (search "MB" (format-bytes (* 5 1024 1024))))
  (assert (search "GB" (format-bytes (* 2 1024 1024 1024))))
  (test-pass "Format bytes works"))

(format t "~%Test 11: Format duration...~%")
(progn
  (assert (search "ms" (format-duration 0.5)))
  (assert (search "ms" (format-duration 500)))
  (assert (search "sec" (format-duration 5000)))
  (assert (search "min" (format-duration 120000)))
  (test-pass "Format duration works"))

(format t "~%Test 12: Performance monitoring...~%")
(progn
  (clear-performance-monitors)
  (with-performance-monitoring "test-operation"
    (sleep 0.01))
  (with-performance-monitoring "test-operation"
    (sleep 0.01))

  (let ((report (get-performance-report)))
    (assert (= (length report) 1))
    (let ((entry (first report)))
      (assert (string= (getf entry :name) "test-operation"))
      (assert (= (getf entry :calls) 2))
      (assert (= (getf entry :errors) 0))))
  (test-pass "Performance monitoring works"))

(format t "~%Test 13: Performance monitoring with errors...~%")
(progn
  (clear-performance-monitors)
  (handler-case
      (with-performance-monitoring "error-operation"
        (error "Test error"))
    (error ()))

  (let ((report (get-performance-report)))
    (assert (= (length report) 1))
    (let ((entry (first report)))
      (assert (= (getf entry :calls) 0))
      (assert (= (getf entry :errors) 1))))
  (test-pass "Performance monitoring error handling works"))

;;; ----------------------------------------------------------------------------
;;; Test Global Caches
;;; ----------------------------------------------------------------------------

(format t "~%Test 14: Global caches exist...~%")
(progn
  (assert *symbol-cache*)
  (assert *file-cache*)
  (assert *query-cache*)
  (assert (string= (cache-name *symbol-cache*) "symbols"))
  (assert (string= (cache-name *file-cache*) "files"))
  (assert (string= (cache-name *query-cache*) "queries"))
  (test-pass "Global caches exist"))

(format t "~%Test 15: Global caches are functional...~%")
(progn
  (cache-clear *symbol-cache*)
  (cache-put *symbol-cache* "test-symbol" '(:function "factorial"))
  (multiple-value-bind (value found) (cache-get *symbol-cache* "test-symbol")
    (assert found)
    (assert (equal value '(:function "factorial"))))
  (test-pass "Global caches are functional"))

;;; ----------------------------------------------------------------------------
;;; Integration Tests
;;; ----------------------------------------------------------------------------

(format t "~%Test 16: Initialize performance subsystem...~%")
(progn
  (initialize-performance)
  (let ((stats (cache-stats *symbol-cache*)))
    (assert (= (getf stats :size) 0)))
  (test-pass "Performance initialization works"))

(format t "~%Test 17: Benchmark real operations...~%")
(progn
  (let ((result (benchmark "hash-table-ops" 100
                  (let ((ht (make-hash-table)))
                    (setf (gethash "key" ht) "value")
                    (gethash "key" ht)))))
    (assert (> (benchmark-result-ops-per-sec result) 0))
    (format t "    Throughput: ~,0F ops/sec~%"
            (benchmark-result-ops-per-sec result)))
  (test-pass "Real operation benchmarking works"))

(format t "~%Test 18: Cache performance improvement...~%")
(progn
  (let ((cache (make-cache :name "perf-test" :max-size 100))
        (computation-count 0))
    ;; Benchmark without cache
    (benchmark "without-cache" 10
      (incf computation-count)
      (sleep 0.001)
      "result")
    (setf computation-count 0)

    ;; Benchmark with cache
    (benchmark "with-cache" 10
      (with-cache cache "cached-key"
        (incf computation-count)
        (sleep 0.001)
        "result"))
    ;; Should only compute once
    (assert (= computation-count 1)))
  (test-pass "Cache provides performance improvement"))

(format t "~%Test 19: Memory pool reduces allocations...~%")
(progn
  (let ((pool (make-memory-pool :name "alloc-test"
                                :max-size 10
                                :constructor (lambda () (make-hash-table)))))
    ;; Use objects
    (let ((objects nil))
      (dotimes (i 5)
        (push (pool-acquire pool) objects))
      (dolist (obj objects)
        (pool-release pool obj)))

    ;; Reuse objects
    (dotimes (i 5)
      (pool-release pool (pool-acquire pool)))

    (let ((stats (pool-stats pool)))
      (assert (= (getf stats :allocations) 5))
      (assert (>= (getf stats :reuses) 5))
      (assert (> (getf stats :reuse-rate) 0))))
  (test-pass "Memory pool reduces allocations"))

(format t "~%Test 20: End-to-end performance scenario...~%")
(progn
  (clear-performance-monitors)
  (initialize-performance)

  ;; Simulate real workload
  (with-performance-monitoring "process-request"
    (with-cache *query-cache* "user-query"
      (sleep 0.005)
      "cached-result"))

  ;; Check metrics
  (let ((perf-report (get-performance-report))
        (cache-stats (cache-stats *query-cache*)))
    (assert (= (length perf-report) 1))
    (assert (= (getf cache-stats :size) 1)))

  (test-pass "End-to-end performance scenario works"))

(format t "~%=== All Performance Tests Passed (20/20)! ===~%~%")

;; Summary
(format t "Summary:~%")
(format t "  ✓ Benchmarking infrastructure~%")
(format t "  ✓ Caching with TTL and eviction~%")
(format t "  ✓ Memory pooling for object reuse~%")
(format t "  ✓ Performance monitoring~%")
(format t "  ✓ Utility functions (format-bytes, format-duration)~%")
(format t "  ✓ Global caches (symbols, files, queries)~%")
(format t "  ✓ Integration scenarios~%~%")

;; Print some example reports
(format t "Example Performance Report:~%")
(print-performance-report)

(format t "~%Example Cache Statistics:~%")
(let ((stats (cache-stats *query-cache*)))
  (format t "  Cache: ~A~%" (getf stats :name))
  (format t "  Size: ~D/~D~%" (getf stats :size) (getf stats :max-size))
  (format t "  Hits: ~D, Misses: ~D~%" (getf stats :hits) (getf stats :misses))
  (format t "  Hit rate: ~,2F%~%" (getf stats :hit-rate)))
