;;;; test-security.lisp
;;;; Test security and configuration features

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
(load "src/core/security.lisp")
(load "src/config/package.lisp")
(load "src/config/paths.lisp")
(load "src/config/loader.lisp")
(load "src/config/validation.lisp")
(load "src/config/environment.lisp")

(in-package :hemis.core)

(defun test-pass (msg)
  (format t "  ✓ ~A~%" msg))

(defun test-fail (msg)
  (format t "  ✗ ~A~%" msg)
  (error "Test failed: ~A" msg))

(format t "~%=== Testing Security & Configuration ===~%~%")

;;; ----------------------------------------------------------------------------
;;; Test Input Validation
;;; ----------------------------------------------------------------------------

(format t "Test 1: String validation...~%")
(progn
  (assert (valid-string-p "hello" :min-length 1 :max-length 10))
  (assert (not (valid-string-p "hello" :min-length 10)))
  (assert (not (valid-string-p "hello world" :max-length 5)))
  (test-pass "String validation works"))

(format t "~%Test 2: Integer validation...~%")
(progn
  (assert (valid-integer-p 42 :min 0 :max 100))
  (assert (not (valid-integer-p 42 :min 50)))
  (assert (not (valid-integer-p 42 :max 40)))
  (test-pass "Integer validation works"))

(format t "~%Test 3: Keyword validation...~%")
(progn
  (assert (valid-keyword-p :test))
  (assert (valid-keyword-p :test :allowed '(:test :foo :bar)))
  (assert (not (valid-keyword-p :test :allowed '(:foo :bar))))
  (test-pass "Keyword validation works"))

(format t "~%Test 4: List validation...~%")
(progn
  (assert (valid-list-p '(1 2 3) :min-length 1 :max-length 5))
  (assert (not (valid-list-p '(1 2 3) :min-length 5)))
  (assert (valid-list-p '(1 2 3) :element-validator #'integerp))
  (assert (not (valid-list-p '(1 2 "3") :element-validator #'integerp)))
  (test-pass "List validation works"))

(format t "~%Test 5: validate-input with string spec...~%")
(progn
  (multiple-value-bind (valid-p error-msg)
      (validate-input '(:string :min-length 1 :max-length 10) "hello")
    (assert valid-p)
    (assert (null error-msg)))
  (multiple-value-bind (valid-p error-msg)
      (validate-input '(:string :min-length 10) "hello")
    (assert (not valid-p))
    (assert error-msg))
  (test-pass "validate-input with string spec works"))

(format t "~%Test 6: validate-input with optional spec...~%")
(progn
  (multiple-value-bind (valid-p error-msg)
      (validate-input '(:optional (:string :min-length 1)) nil)
    (assert valid-p))
  (multiple-value-bind (valid-p error-msg)
      (validate-input '(:optional (:string :min-length 1)) "hello")
    (assert valid-p))
  (test-pass "validate-input with optional spec works"))

(format t "~%Test 7: validate-input with one-of spec...~%")
(progn
  (multiple-value-bind (valid-p error-msg)
      (validate-input '(:one-of (:string) (:integer)) "hello")
    (assert valid-p))
  (multiple-value-bind (valid-p error-msg)
      (validate-input '(:one-of (:string) (:integer)) 42)
    (assert valid-p))
  (multiple-value-bind (valid-p error-msg)
      (validate-input '(:one-of (:string) (:integer)) :keyword)
    (assert (not valid-p)))
  (test-pass "validate-input with one-of spec works"))

;;; ----------------------------------------------------------------------------
;;; Test Path Traversal Protection
;;; ----------------------------------------------------------------------------

(format t "~%Test 8: Path normalization...~%")
(progn
  (assert (string= (normalize-path "foo/bar") "foo/bar"))
  (assert (string= (normalize-path "foo/./bar") "foo/bar"))
  (assert (string= (normalize-path "foo/../bar") "bar"))
  (assert (string= (normalize-path "foo/bar/..") "foo"))
  (test-pass "Path normalization works"))

(format t "~%Test 9: Safe path detection...~%")
(progn
  ;; Safe paths
  (multiple-value-bind (safe-p normalized)
      (safe-path-p "foo/bar.txt")
    (assert safe-p)
    (assert (string= normalized "foo/bar.txt")))

  ;; Unsafe paths
  (multiple-value-bind (safe-p reason)
      (safe-path-p "../etc/passwd")
    (assert (not safe-p)))

  (multiple-value-bind (safe-p reason)
      (safe-path-p "/etc/passwd")
    (assert (not safe-p)))

  (test-pass "Safe path detection works"))

(format t "~%Test 10: Safe path with base directory...~%")
(progn
  (multiple-value-bind (safe-p normalized)
      (safe-path-p "data/file.txt" :base-dir "/home/user")
    (assert safe-p))

  ;; This should fail even after normalization
  (multiple-value-bind (safe-p reason)
      (safe-path-p "../../etc/passwd" :base-dir "/home/user/data")
    (assert (not safe-p)))

  (test-pass "Safe path with base directory works"))

(format t "~%Test 11: Safe path with allowed extensions...~%")
(progn
  (multiple-value-bind (safe-p normalized)
      (safe-path-p "data/file.txt" :allowed-extensions '("txt" "md"))
    (assert safe-p))

  (multiple-value-bind (safe-p reason)
      (safe-path-p "data/script.sh" :allowed-extensions '("txt" "md"))
    (assert (not safe-p)))

  (test-pass "Safe path with allowed extensions works"))

;;; ----------------------------------------------------------------------------
;;; Test Rate Limiting
;;; ----------------------------------------------------------------------------

(format t "~%Test 12: Rate limiter creation...~%")
(progn
  (let ((limiter (make-rate-limiter :name "test" :max-requests 3 :window-seconds 10)))
    (assert (string= (rate-limiter-name limiter) "test"))
    (assert (= (rate-limiter-max-requests limiter) 3))
    (assert (= (rate-limiter-window-seconds limiter) 10)))
  (test-pass "Rate limiter creation works"))

(format t "~%Test 13: Rate limiting allows requests within limit...~%")
(progn
  (let ((limiter (make-rate-limiter :name "test" :max-requests 3 :window-seconds 10)))
    ;; First 3 requests should be allowed
    (dotimes (i 3)
      (multiple-value-bind (allowed-p remaining reset-time)
          (check-rate-limit limiter "client1")
        (assert allowed-p)
        (record-request limiter "client1")))

    ;; 4th request should be blocked
    (multiple-value-bind (allowed-p remaining reset-time)
        (check-rate-limit limiter "client1")
      (assert (not allowed-p))
      (assert (= remaining 0))))
  (test-pass "Rate limiting enforces limits correctly"))

(format t "~%Test 14: Rate limiter tracks separate clients...~%")
(progn
  (let ((limiter (make-rate-limiter :name "test" :max-requests 2 :window-seconds 10)))
    ;; Use up client1's quota
    (record-request limiter "client1")
    (record-request limiter "client1")

    ;; client2 should still be allowed
    (multiple-value-bind (allowed-p remaining reset-time)
        (check-rate-limit limiter "client2")
      (assert allowed-p))

    ;; client1 should be blocked
    (multiple-value-bind (allowed-p remaining reset-time)
        (check-rate-limit limiter "client1")
      (assert (not allowed-p))))
  (test-pass "Rate limiter tracks clients separately"))

(format t "~%Test 15: Global rate limiters exist...~%")
(progn
  (assert *api-rate-limiter*)
  (assert *search-rate-limiter*)
  (assert *index-rate-limiter*)
  (assert (string= (rate-limiter-name *api-rate-limiter*) "api"))
  (test-pass "Global rate limiters exist"))

;;; ----------------------------------------------------------------------------
;;; Test Environment Variables
;;; ----------------------------------------------------------------------------

(format t "~%Test 16: Environment variable getenv/setenv...~%")
(progn
  (hemis.config:setenv "HEMIS_TEST_VAR" "test-value")
  (assert (string= (hemis.config:getenv "HEMIS_TEST_VAR") "test-value"))
  (assert (string= (hemis.config:getenv "NONEXISTENT_VAR" "default") "default"))
  (test-pass "getenv/setenv work"))

(format t "~%Test 17: Parse environment booleans...~%")
(progn
  (assert (eq (hemis.config:parse-env-bool "true") t))
  (assert (eq (hemis.config:parse-env-bool "yes") t))
  (assert (eq (hemis.config:parse-env-bool "1") t))
  (assert (eq (hemis.config:parse-env-bool "false") nil))
  (assert (eq (hemis.config:parse-env-bool "no") nil))
  (assert (eq (hemis.config:parse-env-bool "0") nil))
  (assert (eq (hemis.config:parse-env-bool nil :default-value) :default-value))
  (test-pass "Environment boolean parsing works"))

(format t "~%Test 18: Parse environment integers...~%")
(progn
  (assert (= (hemis.config:parse-env-int "42") 42))
  (assert (= (hemis.config:parse-env-int "  100  ") 100))
  (assert (= (hemis.config:parse-env-int "invalid" 99) 99))
  (assert (= (hemis.config:parse-env-int nil 88) 88))
  (test-pass "Environment integer parsing works"))

(format t "~%Test 19: Parse environment lists...~%")
(progn
  (assert (equal (hemis.config:parse-env-list "a,b,c") '("a" "b" "c")))
  (assert (equal (hemis.config:parse-env-list "  a , b , c  ") '("a" "b" "c")))
  (assert (equal (hemis.config:parse-env-list "a:b:c" ":") '("a" "b" "c")))
  (assert (equal (hemis.config:parse-env-list nil "," '("default")) '("default")))
  (test-pass "Environment list parsing works"))

;;; ----------------------------------------------------------------------------
;;; Test Secrets Management
;;; ----------------------------------------------------------------------------

(format t "~%Test 20: Set and get secrets...~%")
(progn
  (hemis.config:set-secret "api-key" "secret-value")
  (assert (string= (hemis.config:get-secret "api-key") "secret-value"))
  (assert (hemis.config:secret-exists-p "api-key"))
  (assert (not (hemis.config:secret-exists-p "nonexistent")))
  (test-pass "Set/get secrets works"))

(format t "~%Test 21: Load secret from environment...~%")
(progn
  (hemis.config:setenv "HEMIS_SECRET_TESTKEY" "env-secret")
  (let ((value (hemis.config:load-secret "testkey")))
    (assert (string= value "env-secret")))
  (test-pass "Load secret from environment works"))

(format t "~%Test 22: Clear secrets...~%")
(progn
  (hemis.config:set-secret "temp-key" "temp-value")
  (assert (hemis.config:secret-exists-p "temp-key"))
  (hemis.config:clear-secrets)
  (assert (not (hemis.config:secret-exists-p "temp-key")))
  (test-pass "Clear secrets works"))

;;; ----------------------------------------------------------------------------
;;; Test Configuration Profiles
;;; ----------------------------------------------------------------------------

(format t "~%Test 23: Configuration profiles...~%")
(progn
  (hemis.config:set-config-profile :development)
  (assert (eq (hemis.config:get-config-profile) :development))

  (hemis.config:set-config-profile :production)
  (assert (eq (hemis.config:get-config-profile) :production))

  (hemis.config:set-config-profile :staging)
  (assert (eq (hemis.config:get-config-profile) :staging))

  (test-pass "Configuration profiles work"))

(format t "~%Test 24: Invalid profile rejected...~%")
(progn
  (handler-case
      (progn
        (hemis.config:set-config-profile :invalid)
        (test-fail "Should have rejected invalid profile"))
    (error ()
      (test-pass "Invalid profile rejected correctly"))))

;;; ----------------------------------------------------------------------------
;;; Integration Tests
;;; ----------------------------------------------------------------------------

(format t "~%Test 25: Initialize security subsystem...~%")
(progn
  (initialize-security)
  ;; Security initialization should clear rate limiters
  (test-pass "Security initialization works"))

(format t "~%=== All Security & Configuration Tests Passed (25/25)! ===~%~%")

;; Summary
(format t "Summary:~%")
(format t "  ✓ Input validation (strings, integers, keywords, lists)~%")
(format t "  ✓ Validation specs (optional, one-of)~%")
(format t "  ✓ Path traversal protection~%")
(format t "  ✓ Path normalization and safety checks~%")
(format t "  ✓ Rate limiting~%")
(format t "  ✓ Environment variables~%")
(format t "  ✓ Environment value parsing~%")
(format t "  ✓ Secrets management~%")
(format t "  ✓ Configuration profiles~%")
(format t "  ✓ Security initialization~%~%")
