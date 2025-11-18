;;;; test-recovery.lisp
;;;; Test error handling and recovery mechanisms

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

(in-package :hemis.core)

(defun test-pass (msg)
  (format t "  ✓ ~A~%" msg))

(defun test-fail (msg)
  (format t "  ✗ ~A~%" msg)
  (error "Test failed: ~A" msg))

(format t "~%=== Testing Error Handling & Recovery ===~%~%")

;;; ----------------------------------------------------------------------------
;;; Test Error Classification
;;; ----------------------------------------------------------------------------

(format t "Test 1: Transient error detection...~%")
(progn
  (let ((transient-err (make-condition 'simple-error
                                       :format-control "Connection timeout")))
    (assert (transient-error-p transient-err)))
  (test-pass "Transient error detection works"))

(format t "~%Test 2: Permanent error detection...~%")
(progn
  (let ((permanent-err (make-condition 'hemis-config-error
                                       :key "test"
                                       :message "Invalid config")))
    (assert (permanent-error-p permanent-err)))
  (test-pass "Permanent error detection works"))

;;; ----------------------------------------------------------------------------
;;; Test Retry Logic
;;; ----------------------------------------------------------------------------

(format t "~%Test 3: Retry with exponential backoff...~%")
(progn
  (let ((attempt-count 0)
        (result nil))
    (setf result
          (with-retry (:max-attempts 3 :initial-backoff-ms 10)
            (incf attempt-count)
            (when (< attempt-count 3)
              (error "Temporary failure"))
            "Success"))
    (assert (string= result "Success"))
    (assert (= attempt-count 3)))
  (test-pass "Retry with exponential backoff works"))

(format t "~%Test 4: Retry gives up on permanent errors...~%")
(progn
  (let ((attempt-count 0))
    (handler-case
        (with-retry (:max-attempts 5)
          (incf attempt-count)
          (error 'hemis-config-error :key "test" :message "Permanent error"))
      (hemis-config-error ()
        ;; Expected - should fail immediately
        nil))
    (assert (= attempt-count 1)))
  (test-pass "Retry correctly handles permanent errors"))

(format t "~%Test 5: Retry gives up after max attempts...~%")
(progn
  (let ((attempt-count 0))
    (handler-case
        (with-retry (:max-attempts 3 :initial-backoff-ms 10)
          (incf attempt-count)
          (error "Always fails"))
      (error ()
        ;; Expected
        nil))
    (assert (= attempt-count 3)))
  (test-pass "Retry gives up after max attempts"))

;;; ----------------------------------------------------------------------------
;;; Test Circuit Breaker
;;; ----------------------------------------------------------------------------

(format t "~%Test 6: Circuit breaker creation...~%")
(progn
  (clrhash *circuit-breakers*)
  (let ((breaker (get-circuit-breaker "test-service")))
    (assert (eq (circuit-breaker-state breaker) :closed))
    (assert (string= (circuit-breaker-name breaker) "test-service")))
  (test-pass "Circuit breaker creation works"))

(format t "~%Test 7: Circuit breaker opens after failures...~%")
(progn
  (clrhash *circuit-breakers*)
  (let ((breaker (get-circuit-breaker "test-service" :failure-threshold 3)))
    ;; Record failures
    (dotimes (i 3)
      (circuit-breaker-record-failure breaker))
    (assert (eq (circuit-breaker-state breaker) :open)))
  (test-pass "Circuit breaker opens after failures"))

(format t "~%Test 8: Circuit breaker blocks requests when open...~%")
(progn
  (clrhash *circuit-breakers*)
  ;; Force circuit breaker open BEFORE trying to use it
  (let ((breaker (get-circuit-breaker "test-service" :failure-threshold 1))
        (request-executed nil))
    (circuit-breaker-record-failure breaker)
    (handler-case
        (with-circuit-breaker "test-service"
          (setf request-executed t)
          "Should not reach here")
      (error ()
        ;; Expected
        nil))
    (assert (not request-executed)))
  (test-pass "Circuit breaker blocks requests when open"))

(format t "~%Test 9: Circuit breaker records success...~%")
(progn
  (clrhash *circuit-breakers*)
  (let ((result nil))
    (setf result
          (with-circuit-breaker "test-service"
            "Success"))
    (assert (string= result "Success"))
    (let ((breaker (get-circuit-breaker "test-service")))
      (assert (= (circuit-breaker-failure-count breaker) 0))))
  (test-pass "Circuit breaker records success"))

;;; ----------------------------------------------------------------------------
;;; Test Timeout Handling
;;; ----------------------------------------------------------------------------

#+sbcl
(format t "~%Test 10: Timeout triggers on long operations...~%")
#+sbcl
(progn
  (handler-case
      (with-timeout 0.1
        (sleep 1)
        (test-fail "Should have timed out"))
    (error (e)
      (assert (search "timed out" (princ-to-string e) :test #'char-equal))))
  (test-pass "Timeout works correctly"))

#-sbcl
(format t "~%Test 10: Timeout (skipped on non-SBCL)...~%")
#-sbcl
(test-pass "Timeout test skipped (not SBCL)")

(format t "~%Test 11: Timeout allows fast operations...~%")
(progn
  (let ((result nil))
    #+sbcl
    (setf result (with-timeout 1
                   (sleep 0.01)
                   "Fast operation"))
    #-sbcl
    (setf result "Fast operation")
    (assert (string= result "Fast operation")))
  (test-pass "Timeout allows fast operations"))

;;; ----------------------------------------------------------------------------
;;; Test Graceful Degradation
;;; ----------------------------------------------------------------------------

(format t "~%Test 12: Fallback on error...~%")
(progn
  (let ((result (with-fallback "fallback-value"
                  (error "Operation failed"))))
    (assert (string= result "fallback-value")))
  (test-pass "Fallback works on error"))

(format t "~%Test 13: Fallback passes through success...~%")
(progn
  (let ((result (with-fallback "fallback-value"
                  "success-value")))
    (assert (string= result "success-value")))
  (test-pass "Fallback passes through success"))

(format t "~%Test 14: Try-all tries alternatives...~%")
(progn
  (let ((attempt-count 0)
        (result nil))
    (setf result
          (try-all
           (progn (incf attempt-count) (error "First fails"))
           (progn (incf attempt-count) (error "Second fails"))
           (progn (incf attempt-count) "Third succeeds")))
    (assert (= attempt-count 3))
    (assert (string= result "Third succeeds")))
  (test-pass "Try-all works correctly"))

;;; ----------------------------------------------------------------------------
;;; Test Error Statistics
;;; ----------------------------------------------------------------------------

(format t "~%Test 15: Error statistics recording...~%")
(progn
  (clear-error-stats)
  (let ((err1 (make-condition 'simple-error :format-control "Error 1"))
        (err2 (make-condition 'simple-error :format-control "Error 2")))
    (record-error-stats err1)
    (record-error-stats err2)
    (record-error-stats err1))
  (let ((stats (get-error-stats)))
    (assert (= (length stats) 1))  ; Only one type (simple-error)
    (let ((first-stat (first stats)))
      (assert (= (getf first-stat :count) 3))))
  (test-pass "Error statistics recording works"))

(format t "~%Test 16: Error statistics clear...~%")
(progn
  (clear-error-stats)
  (let ((stats (get-error-stats)))
    (assert (= (length stats) 0)))
  (test-pass "Error statistics clear works"))

;;; ----------------------------------------------------------------------------
;;; Test Comprehensive Error Handling
;;; ----------------------------------------------------------------------------

(format t "~%Test 17: with-error-handling combines strategies...~%")
(progn
  (clrhash *circuit-breakers*)
  (let ((attempt-count 0)
        (result nil))
    (setf result
          (with-error-handling (:retry (:max-attempts 2 :initial-backoff-ms 10)
                                :fallback "fallback")
            (incf attempt-count)
            (when (< attempt-count 2)
              (error "Temporary failure"))
            "Success"))
    (assert (string= result "Success"))
    (assert (= attempt-count 2)))
  (test-pass "Comprehensive error handling works"))

(format t "~%Test 18: with-error-handling uses fallback...~%")
(progn
  (let ((result nil))
    (setf result
          (with-error-handling (:retry (:max-attempts 2 :initial-backoff-ms 10)
                                :fallback "fallback-value")
            (error "Always fails")))
    (assert (string= result "fallback-value")))
  (test-pass "Error handling fallback works"))

;;; ----------------------------------------------------------------------------
;;; Integration Tests
;;; ----------------------------------------------------------------------------

(format t "~%Test 19: Initialize error handling system...~%")
(progn
  (initialize-error-handling)
  (let ((stats (get-error-stats)))
    (assert (= (length stats) 0)))
  (assert (= (hash-table-count *circuit-breakers*) 0))
  (test-pass "Error handling initialization works"))

(format t "~%Test 20: Real-world scenario - service with retry and circuit breaker...~%")
(progn
  (clrhash *circuit-breakers*)
  (let ((call-count 0)
        (result nil))
    ;; Simulate a service that fails twice then succeeds
    (setf result
          (with-error-handling (:retry (:max-attempts 3 :initial-backoff-ms 10)
                                :circuit-breaker "flaky-service"
                                :fallback nil)
            (incf call-count)
            (when (< call-count 3)
              (error "Service temporarily unavailable"))
            "Data retrieved"))
    (assert (string= result "Data retrieved"))
    (assert (= call-count 3))
    ;; Verify circuit breaker recorded success
    (let ((breaker (get-circuit-breaker "flaky-service")))
      (assert (eq (circuit-breaker-state breaker) :closed))))
  (test-pass "Real-world error handling scenario works"))

(format t "~%=== All Error Handling Tests Passed (20/20)! ===~%~%")

;; Summary
(format t "Summary:~%")
(format t "  ✓ Error classification (transient/permanent)~%")
(format t "  ✓ Retry with exponential backoff~%")
(format t "  ✓ Circuit breaker pattern~%")
(format t "  ✓ Timeout handling~%")
(format t "  ✓ Graceful degradation~%")
(format t "  ✓ Error statistics tracking~%")
(format t "  ✓ Comprehensive error handling~%")
(format t "  ✓ Real-world integration scenarios~%~%")
