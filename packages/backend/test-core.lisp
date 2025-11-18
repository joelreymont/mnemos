;;;; test-core.lisp
;;;; Simple test for hemis.core package

(format t "~%=== Testing Hemis Core Package ===~%~%")

;; Load ASDF (includes UIOP)
(require :asdf)

;; Load the core package
(format t "Loading core package...~%")
(handler-case
    (progn
      (load "src/core/package.lisp")
      (load "src/core/types.lisp")
      (load "src/core/utils.lisp")
      (load "src/core/errors.lisp")
      (format t "✓ Core package loaded successfully~%~%"))
  (error (e)
    (format t "✗ Failed to load core package: ~A~%~%" e)
    (sb-ext:exit :code 1)))

(in-package :hemis.core)

;;; Test types
(format t "Testing types...~%")

(let ((pos1 (make-source-position 10 5))
      (pos2 (make-source-position 10 15))
      (pos3 (make-source-position 10 5)))
  (assert (source-position= pos1 pos3))
  (assert (source-position< pos1 pos2))
  (format t "  ✓ Position types work~%"))

(let* ((start (make-source-position 10 0))
       (end (make-source-position 20 0))
       (range (make-source-range start end))
       (test-pos (make-source-position 15 5)))
  (assert (range-contains-position range test-pos))
  (format t "  ✓ Range types work~%"))

(let ((loc (make-location "/path/to/file.lisp"
                          (make-source-range (make-source-position 1 0)
                                             (make-source-position 10 0)))))
  (assert (string= (loc-file-path loc) "/path/to/file.lisp"))
  (format t "  ✓ Location types work~%"))

;;; Test utilities
(format t "~%Testing utilities...~%")

(assert (string= (ensure-string 'foo) "FOO"))
(assert (string= (ensure-string "bar") "bar"))
(format t "  ✓ ensure-string works~%")

(assert (eq (ensure-keyword "test") :TEST))
(assert (eq (ensure-keyword :test) :TEST))
(format t "  ✓ ensure-keyword works~%")

(assert (string-empty-p ""))
(assert (string-empty-p nil))
(assert (not (string-empty-p "hello")))
(format t "  ✓ string-empty-p works~%")

(assert (string= (join-strings '("a" "b" "c") "-") "a-b-c"))
(format t "  ✓ join-strings works~%")

(let ((ht (make-string-hash-table)))
  (setf (gethash "key1" ht) "value1")
  (setf (gethash "key2" ht) "value2")
  (assert (= (hash-table-count ht) 2))
  (assert (member "key1" (hash-keys ht) :test #'string=))
  (assert (member "value1" (hash-values ht) :test #'string=))
  (format t "  ✓ Hash table utilities work~%"))

(let ((id (generate-id "test")))
  (assert (stringp id))
  (assert (> (length id) 0))
  (format t "  ✓ generate-id works: ~A~%" id))

;;; Test error conditions
(format t "~%Testing error conditions...~%")

(handler-case
    (signal-file-error "/path/to/file" "File not found")
  (hemis-file-error (e)
    (assert (string= (hemis-file-error-path e) "/path/to/file"))
    (format t "  ✓ File error condition works~%")))

(handler-case
    (signal-config-error "missing.key" "Configuration key not found")
  (hemis-config-error (e)
    (assert (string= (hemis-config-error-key e) "missing.key"))
    (format t "  ✓ Config error condition works~%")))

;;; Test logging
(format t "~%Testing logging...~%")

(setf *log-level* :info)
(log-info "This is an info message")
(log-warn "This is a warning")
(log-error "This is an error")
(format t "  ✓ Logging works (check output above)~%")

;;; All tests passed
(format t "~%=== All Core Tests Passed! ===~%~%")
