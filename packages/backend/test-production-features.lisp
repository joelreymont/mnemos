;;;; test-production-features.lisp
;;;; Test enhanced logging and monitoring features

(load "hemis.asd")
(require :asdf)
(asdf:load-system :hemis)

(in-package :hemis.core)

(defun test-pass (msg)
  (format t "  ✓ ~A~%" msg))

(defun test-fail (msg)
  (format t "  ✗ ~A~%" msg)
  (error "Test failed: ~A" msg))

(format t "~%=== Testing Production Features ===~%~%")

;;; ----------------------------------------------------------------------------
;;; Test Enhanced Logging
;;; ----------------------------------------------------------------------------

(format t "Test 1: Structured logging with JSON format...~%")
(progn
  ;; Test JSON logging
  (setf *log-format* :json)
  (setf *log-file* nil) ; Log to stream for testing
  (log-info-module "test" "Test message")
  (test-pass "JSON logging works"))

(format t "~%Test 2: Logging with context...~%")
(progn
  (setf *log-format* :text)
  (log-with-context :info "test" "Operation completed"
                    :duration-ms 123
                    :file-count 42)
  (test-pass "Contextual logging works"))

(format t "~%Test 3: Module-specific log levels...~%")
(progn
  (set-log-level :warn "test-module")
  (set-log-level :debug "debug-module")
  (assert (eq (get-log-level "test-module") :warn))
  (assert (eq (get-log-level "debug-module") :debug))
  (test-pass "Module-specific log levels work"))

(format t "~%Test 4: Timing macro...~%")
(progn
  (with-timing ("test-operation" :info "test")
    (sleep 0.01)) ; Sleep for 10ms
  (test-pass "Timing macro works"))

(format t "~%Test 5: Log level filtering...~%")
(progn
  (set-log-level :error)
  (assert (not (should-log-p :debug nil)))
  (assert (not (should-log-p :info nil)))
  (assert (should-log-p :error nil))
  (set-log-level :info) ; Reset
  (test-pass "Log level filtering works"))

;;; ----------------------------------------------------------------------------
;;; Test Monitoring
;;; ----------------------------------------------------------------------------

(format t "~%Test 6: Metric recording...~%")
(progn
  (clear-metrics)
  (record-metric "test.metric" 42)
  (assert (= (get-metric "test.metric") 42))
  (record-metric "test.metric" 84)
  (assert (= (get-metric "test.metric") 84))
  (test-pass "Metric recording works"))

(format t "~%Test 7: Metric history...~%")
(progn
  (clear-metrics)
  (dotimes (i 5)
    (record-metric "test.counter" i))
  (let ((history (get-metric-history "test.counter" 3)))
    (assert (= (length history) 3))
    (assert (= (metric-value (first history)) 4)))
  (test-pass "Metric history works"))

(format t "~%Test 8: System metrics collection...~%")
(progn
  (clear-metrics)
  (collect-system-metrics)
  (assert (get-metric "system.memory.bytes"))
  (assert (get-metric "system.threads.count"))
  (test-pass "System metrics collection works"))

(format t "~%Test 9: Request tracking...~%")
(progn
  (setf *request-count* 0)
  (setf *request-times* nil)
  (record-request 10)
  (record-request 20)
  (record-request 30)
  (let ((stats (get-request-stats)))
    (assert (= (getf stats :total-count) 3))
    (assert (= (getf stats :recent-count) 3))
    (assert (= (getf stats :avg-ms) 20)))
  (test-pass "Request tracking works"))

(format t "~%Test 10: Error counting...~%")
(progn
  (setf *error-count* 0)
  (record-error)
  (record-error)
  (assert (= *error-count* 2))
  (test-pass "Error counting works"))

;;; ----------------------------------------------------------------------------
;;; Test Health Checks
;;; ----------------------------------------------------------------------------

(format t "~%Test 11: Health check registration...~%")
(progn
  (setf *health-checks* nil)
  (register-health-check "test-check"
                        (lambda () t)
                        :critical-p t
                        :timeout-ms 1000)
  (assert (= (length *health-checks*) 1))
  (test-pass "Health check registration works"))

(format t "~%Test 12: Running health checks...~%")
(progn
  (setf *health-checks* nil)
  (register-health-check "passing-check" (lambda () t) :critical-p t)
  (register-health-check "failing-check" (lambda () nil) :critical-p nil)
  (let ((results (run-all-health-checks)))
    (assert (eq (getf results :status) :degraded))
    (assert (= (length (getf results :checks)) 2)))
  (test-pass "Health check execution works"))

(format t "~%Test 13: Health check response...~%")
(progn
  (setf *health-checks* nil)
  (register-health-check "liveness" (lambda () t) :critical-p t)
  (let ((response (health-check-response)))
    (assert (= (car response) 200))
    (assert (eq (getf (cdr response) :status) :healthy)))
  (test-pass "Health check response works"))

(format t "~%Test 14: Critical health check failure...~%")
(progn
  (setf *health-checks* nil)
  (register-health-check "critical-fail" (lambda () nil) :critical-p t)
  (let ((response (health-check-response)))
    (assert (= (car response) 503)))
  (test-pass "Critical health check failure detected"))

;;; ----------------------------------------------------------------------------
;;; Test Performance Profiling
;;; ----------------------------------------------------------------------------

(format t "~%Test 15: Profiling enable/disable...~%")
(progn
  (enable-profiling)
  (assert *profiling-enabled*)
  (disable-profiling)
  (assert (not *profiling-enabled*))
  (test-pass "Profiling enable/disable works"))

(format t "~%Test 16: Profiling data collection...~%")
(progn
  (enable-profiling)
  (reset-profiling)
  (with-profiling "test-function"
    (sleep 0.01))
  (with-profiling "test-function"
    (sleep 0.01))
  (let ((report (get-profile-report)))
    (assert (= (length report) 1))
    (let ((entry (first report)))
      (assert (string= (getf entry :name) "test-function"))
      (assert (= (getf entry :count) 2))))
  (disable-profiling)
  (test-pass "Profiling data collection works"))

;;; ----------------------------------------------------------------------------
;;; Test Log File Rotation
;;; ----------------------------------------------------------------------------

(format t "~%Test 17: Log file size check...~%")
(progn
  (let ((temp-file "/tmp/hemis-test.log"))
    ;; Clean up any existing test files
    (when (probe-file temp-file)
      (delete-file temp-file))

    (setf *log-file* temp-file)
    (setf *log-max-size* 1000) ; Small size for testing

    ;; Write some logs
    (dotimes (i 50)
      (log-info "Test message ~D" i))

    ;; Check file was created
    (assert (probe-file temp-file))

    ;; Clean up
    (when (probe-file temp-file)
      (delete-file temp-file))
    (setf *log-file* nil)
    (setf *log-max-size* (* 10 1024 1024))) ; Reset
  (test-pass "Log file creation works"))

;;; ----------------------------------------------------------------------------
;;; Integration Tests
;;; ----------------------------------------------------------------------------

(format t "~%Test 18: Initialize monitoring system...~%")
(progn
  (initialize-monitoring)
  (assert (> (length *health-checks*) 0))
  (test-pass "Monitoring initialization works"))

(format t "~%Test 19: Initialize logging system...~%")
(progn
  (initialize-logging :level :info :format :text)
  (assert (eq *log-level* :info))
  (assert (eq *log-format* :text))
  (test-pass "Logging initialization works"))

(format t "~%Test 20: End-to-end logging and monitoring...~%")
(progn
  (clear-metrics)
  (setf *request-count* 0)

  ;; Simulate a request
  (with-timing ("request-handler" :info "server")
    (collect-system-metrics)
    (record-request 25)
    (log-with-context :info "server" "Request completed"
                      :method "test"
                      :duration-ms 25))

  (assert (> *request-count* 0))
  (assert (get-metric "system.memory.bytes"))
  (test-pass "End-to-end logging and monitoring works"))

(format t "~%=== All Production Features Tests Passed! ===~%~%")

;; Print profiling report if enabled
(when *profiling-enabled*
  (print-profile-report))
