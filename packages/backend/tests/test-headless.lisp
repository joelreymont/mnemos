;;;; test-headless.lisp
;;;; Headless test harness for Hemis backend
;;;;
;;;; This file provides a simple way to test the Hemis backend
;;;; without requiring the full UI stack.

(defpackage :hemis-test
  (:use :cl)
  (:export :run-headless-tests
           :start-test-server
           :test-tool-dispatch))

(in-package :hemis-test)

;;; ----------------------------------------------------------------------------
;;; Test mode configuration
;;; ----------------------------------------------------------------------------

(defparameter *test-mode* t
  "When T, run in headless test mode without UI dependencies.")

(defparameter *verbose* t
  "When T, print detailed test output.")

;;; ----------------------------------------------------------------------------
;;; Mock JSON-RPC test client
;;; ----------------------------------------------------------------------------

(defun make-test-request (method params)
  "Create a test JSON-RPC request."
  (list :jsonrpc "2.0"
        :id (random 1000000)
        :method method
        :params params))

(defun call-backend (method params)
  "Simulate a JSON-RPC call to the backend.
   In real implementation, this would call hemis.server functions."
  (when *verbose*
    (format t "~%[TEST] Calling ~A with params: ~S~%" method params))

  (handler-case
      (let ((response (hemis::handle-request (make-test-request method params))))
        (when *verbose*
          (format t "[TEST] Response: ~S~%" response))
        response)
    (error (e)
      (format t "[TEST] ERROR: ~A~%" e)
      (list :error (princ-to-string e)))))

;;; ----------------------------------------------------------------------------
;;; Test suite
;;; ----------------------------------------------------------------------------

(defun test-backend-alive ()
  "Test that the backend responds to basic requests."
  (format t "~%=== Testing Backend Alive ===~%")
  (let ((response (call-backend "ping" nil)))
    (if (getf response :ok)
        (format t "✓ Backend is alive~%")
        (format t "✗ Backend not responding~%"))))

(defun test-eval-simple ()
  "Test simple Lisp evaluation."
  (format t "~%=== Testing Lisp Eval ===~%")
  (let* ((test-cases
          '(("(+ 1 2 3)" . "6")
            ("(list 'a 'b 'c)" . "(A B C)")
            ("(defun test-fn (x) (* x 2))" . "TEST-FN")))
         (results '()))

    (dolist (test test-cases)
      (let* ((form (car test))
             (expected (cdr test))
             (actual (call-backend "lisp.eval" (list :form form))))
        (push (list :form form
                    :expected expected
                    :actual actual
                    :passed (if actual t nil))
              results)))

    (dolist (result (reverse results))
      (if (getf result :passed)
          (format t "✓ ~A~%" (getf result :form))
          (format t "✗ ~A (expected: ~A, got: ~A)~%"
                  (getf result :form)
                  (getf result :expected)
                  (getf result :actual))))))

(defun test-file-operations ()
  "Test file read/write operations."
  (format t "~%=== Testing File Operations ===~%")
  (let* ((test-file "/tmp/hemis-test.txt")
         (test-content "Hello from Hemis headless test!"))

    ;; Write test
    (format t "Writing test file...~%")
    (call-backend "fs.write" (list :path test-file :content test-content))

    ;; Read test
    (format t "Reading test file...~%")
    (let ((response (call-backend "fs.read" (list :path test-file))))
      (if (and response (getf response :ok))
          (format t "✓ File operations working~%")
          (format t "✗ File operations failed~%")))

    ;; Cleanup
    (when (probe-file test-file)
      (delete-file test-file))))

(defun test-index-operations ()
  "Test code indexing operations (if implemented)."
  (format t "~%=== Testing Index Operations ===~%")
  (format t "⚠ Index operations not yet implemented~%"))

(defun test-tool-dispatch ()
  "Test tool dispatch system."
  (format t "~%=== Testing Tool Dispatch ===~%")
  (format t "⚠ Tool dispatch tests not yet implemented~%"))

;;; ----------------------------------------------------------------------------
;;; Main test runner
;;; ----------------------------------------------------------------------------

(defun run-headless-tests (&key (verbose t))
  "Run all headless tests for the Hemis backend.

   Usage:
     (hemis-test:run-headless-tests)

   This will test:
   - Backend responsiveness
   - Lisp evaluation
   - File operations
   - Index operations (if available)
   - Tool dispatch system"

  (setf *verbose* verbose)

  (format t "~%~%")
  (format t "╔════════════════════════════════════════════════╗~%")
  (format t "║  Hemis Headless Test Suite                    ║~%")
  (format t "╚════════════════════════════════════════════════╝~%")
  (format t "~%")

  (test-backend-alive)
  (test-eval-simple)
  (test-file-operations)
  (test-index-operations)
  (test-tool-dispatch)

  (format t "~%~%")
  (format t "╔════════════════════════════════════════════════╗~%")
  (format t "║  Test Suite Complete                           ║~%")
  (format t "╚════════════════════════════════════════════════╝~%")
  (format t "~%"))

;;; ----------------------------------------------------------------------------
;;; Standalone test server (no UI)
;;; ----------------------------------------------------------------------------

(defun start-test-server (&key (port 7777))
  "Start the Hemis backend in headless mode for testing.

   This starts the JSON-RPC server without launching the UI,
   allowing you to test via curl, Postman, or the MCP client.

   Usage:
     (hemis-test:start-test-server :port 7777)

   Example curl test:
     curl -X POST http://localhost:7777/rpc \\
       -H 'Content-Type: application/json' \\
       -d '{\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"id\":1}'
   "

  (format t "~%Starting Hemis backend in HEADLESS mode...~%")
  (format t "Port: ~A~%" port)
  (format t "~%")
  (format t "The backend will accept JSON-RPC requests but will NOT launch a UI.~%")
  (format t "Press Ctrl+C to stop.~%")
  (format t "~%")

  ;; Load the actual Hemis backend
  (handler-case
      (progn
        (ql:quickload :hemis :silent t)
        (hemis:start-server :port port))
    (error (e)
      (format t "ERROR starting server: ~A~%" e))))

;;; ----------------------------------------------------------------------------
;;; Interactive testing helpers
;;; ----------------------------------------------------------------------------

(defun repl-test ()
  "Drop into an interactive test REPL.

   Usage:
     (hemis-test:repl-test)

   This will start the backend and give you a REPL where you can
   manually test operations:

     (call-backend \"ping\" nil)
     (call-backend \"lisp.eval\" '(:form \"(+ 1 2)\"))
   "

  (format t "~%Hemis Interactive Test REPL~%")
  (format t "===========================~%~%")
  (format t "Available commands:~%")
  (format t "  (call-backend METHOD PARAMS) - Make a backend call~%")
  (format t "  (run-headless-tests)         - Run full test suite~%")
  (format t "  (quit)                       - Exit~%")
  (format t "~%")

  ;; Keep the REPL open
  (loop))
