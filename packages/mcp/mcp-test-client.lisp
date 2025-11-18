;;;; mcp-test-client.lisp
;;;; Simple MCP client for testing the Hemis MCP server headlessly
;;;;
;;;; This simulates what Codex/Claude Code would do when interacting
;;;; with the MCP server over stdio.

(defpackage :mcp-test-client
  (:use :cl)
  (:export :test-mcp-server
           :send-mcp-request
           :test-all-tools))

(in-package :mcp-test-client)

;;; ----------------------------------------------------------------------------
;;; MCP Protocol Helpers
;;; ----------------------------------------------------------------------------

(defun make-mcp-request (method &key params (id 1))
  "Create an MCP JSON-RPC request."
  `(("jsonrpc" . "2.0")
    ("id" . ,id)
    ("method" . ,method)
    ,@(when params `(("params" . ,params)))))

(defun encode-request (request)
  "Encode a request as JSON (requires Jonathan)."
  ;; This is a placeholder - in real use, you'd use Jonathan
  (format nil "{\"jsonrpc\":\"2.0\",\"id\":~A,\"method\":\"~A\"~@[,\"params\":~A~]}"
          (cdr (assoc "id" request :test #'string=))
          (cdr (assoc "method" request :test #'string=))
          (cdr (assoc "params" request :test #'string=))))

;;; ----------------------------------------------------------------------------
;;; Test Tool Calls
;;; ----------------------------------------------------------------------------

(defun test-tools-list ()
  "Test the tools/list MCP method."
  (format t "~%=== Testing tools/list ===~%")
  (let ((request (make-mcp-request "tools/list")))
    (format t "Request: ~S~%" request)
    (format t "Expected: List of available tools~%")
    (format t "~%Expected tools:~%")
    (format t "  - lisp_eval~%")
    (format t "  - lisp_describe~%")
    (format t "  - fs_read_text~%")
    (format t "  - fs_write_text~%")
    (format t "  - hemis_reload_system~%")
    (format t "  - hemis_reload_file~%")
    (format t "  - hemis_reload_ui~%")
    (format t "  - hemis_apply_patch~%")))

(defun test-lisp-eval ()
  "Test the lisp_eval tool."
  (format t "~%=== Testing lisp_eval ===~%")

  (let ((test-cases
         '(("(+ 1 2 3)" "Should return 6")
           ("(list 'a 'b 'c)" "Should return (A B C)")
           ("(defun square (x) (* x x))" "Should define SQUARE function")
           ("(square 5)" "Should return 25")
           ("(package-name *package*)" "Should return current package name"))))

    (dolist (test test-cases)
      (destructuring-bind (form description) test
        (format t "~%Test: ~A~%" description)
        (format t "Form: ~A~%" form)
        (let ((request (make-mcp-request "tools/call"
                                         :params `(("name" . "lisp_eval")
                                                   ("arguments" . (("form" . ,form)))))))
          (format t "Request: ~S~%" request))))))

(defun test-lisp-describe ()
  "Test the lisp_describe tool."
  (format t "~%=== Testing lisp_describe ===~%")

  (let ((test-cases
         '(("CL:MAPCAR" "Describe MAPCAR function")
           ("CL:LIST" "Describe LIST function")
           ("CL:*PACKAGE*" "Describe *PACKAGE* variable"))))

    (dolist (test test-cases)
      (destructuring-bind (symbol description) test
        (format t "~%Test: ~A~%" description)
        (format t "Symbol: ~A~%" symbol)
        (let ((request (make-mcp-request "tools/call"
                                         :params `(("name" . "lisp_describe")
                                                   ("arguments" . (("symbol" . ,symbol)))))))
          (format t "Request: ~S~%" request))))))

(defun test-file-operations ()
  "Test fs_read_text and fs_write_text tools."
  (format t "~%=== Testing File Operations ===~%")

  (let ((test-file "/tmp/mcp-test-file.txt")
        (test-content "Hello from MCP test client!"))

    ;; Test write
    (format t "~%Writing test file: ~A~%" test-file)
    (let ((write-request (make-mcp-request "tools/call"
                                           :params `(("name" . "fs_write_text")
                                                     ("arguments" . (("path" . ,test-file)
                                                                     ("content" . ,test-content)))))))
      (format t "Write request: ~S~%" write-request))

    ;; Test read
    (format t "~%Reading test file: ~A~%" test-file)
    (let ((read-request (make-mcp-request "tools/call"
                                          :params `(("name" . "fs_read_text")
                                                    ("arguments" . (("path" . ,test-file)))))))
      (format t "Read request: ~S~%" read-request))))

(defun test-hemis-tools ()
  "Test Hemis-specific tools."
  (format t "~%=== Testing Hemis Tools ===~%")

  ;; Test reload system
  (format t "~%Test: Reload ASDF system~%")
  (let ((request (make-mcp-request "tools/call"
                                   :params `(("name" . "hemis_reload_system")
                                             ("arguments" . (("system" . "hemis")))))))
    (format t "Request: ~S~%" request))

  ;; Test reload file
  (format t "~%Test: Reload Lisp file~%")
  (let ((request (make-mcp-request "tools/call"
                                   :params `(("name" . "hemis_reload_file")
                                             ("arguments" . (("path" . "backend/hemis.lisp")))))))
    (format t "Request: ~S~%" request))

  ;; Test reload UI
  (format t "~%Test: Reload UI~%")
  (let ((request (make-mcp-request "tools/call"
                                   :params `(("name" . "hemis_reload_ui")
                                             ("arguments" . nil)))))
    (format t "Request: ~S~%" request)))

;;; ----------------------------------------------------------------------------
;;; Main Test Runner
;;; ----------------------------------------------------------------------------

(defun test-all-tools ()
  "Run all MCP tool tests."
  (format t "~%~%")
  (format t "╔════════════════════════════════════════════════╗~%")
  (format t "║  MCP Server Test Suite                        ║~%")
  (format t "║  (Headless Mode)                               ║~%")
  (format t "╚════════════════════════════════════════════════╝~%")

  (test-tools-list)
  (test-lisp-eval)
  (test-lisp-describe)
  (test-file-operations)
  (test-hemis-tools)

  (format t "~%~%")
  (format t "╔════════════════════════════════════════════════╗~%")
  (format t "║  MCP Test Suite Complete                       ║~%")
  (format t "╚════════════════════════════════════════════════╝~%")
  (format t "~%")
  (format t "Note: These tests generate request structures.~%")
  (format t "To actually test the MCP server, you need to:~%")
  (format t "~%")
  (format t "1. Start the MCP server:~%")
  (format t "   sbcl --load mcp-lisp-server.lisp --eval '(mcp-lisp:main)'~%")
  (format t "~%")
  (format t "2. Send requests via stdio (JSON-RPC over stdin/stdout)~%")
  (format t "~%")
  (format t "3. Or use the MCP client from your editor/IDE~%"))

(defun test-mcp-server ()
  "Entry point for MCP server testing."
  (test-all-tools))

;;; ----------------------------------------------------------------------------
;;; Interactive MCP Testing
;;; ----------------------------------------------------------------------------

(defun interactive-mcp-test ()
  "Interactive REPL for testing MCP server.

   Usage:
     (mcp-test-client:interactive-mcp-test)

   You can then manually create and send MCP requests."

  (format t "~%MCP Interactive Test REPL~%")
  (format t "========================~%~%")
  (format t "Available commands:~%")
  (format t "  (test-all-tools)     - Run all tool tests~%")
  (format t "  (test-lisp-eval)     - Test lisp_eval tool~%")
  (format t "  (test-file-operations) - Test file I/O~%")
  (format t "  (quit)               - Exit~%")
  (format t "~%")

  ;; Keep REPL open
  (loop))

;;; ----------------------------------------------------------------------------
;;; Documentation and Usage Examples
;;; ----------------------------------------------------------------------------

(defun usage ()
  "Print usage information."
  (format t "~%")
  (format t "MCP Test Client - Usage Guide~%")
  (format t "============================~%")
  (format t "~%")
  (format t "This test client helps you test the Hemis MCP server in headless mode.~%")
  (format t "~%")
  (format t "Quick Start:~%")
  (format t "------------~%")
  (format t "~%")
  (format t "1. Load this file:~%")
  (format t "   (load \"mcp-test-client.lisp\")~%")
  (format t "~%")
  (format t "2. Run all tests:~%")
  (format t "   (mcp-test-client:test-all-tools)~%")
  (format t "~%")
  (format t "3. Or run specific tests:~%")
  (format t "   (mcp-test-client:test-lisp-eval)~%")
  (format t "   (mcp-test-client:test-file-operations)~%")
  (format t "~%")
  (format t "Testing with actual MCP server:~%")
  (format t "-------------------------------~%")
  (format t "~%")
  (format t "The MCP server from hemis-mcp-context.md can be tested by:~%")
  (format t "~%")
  (format t "1. Save the server code to mcp-lisp-server.lisp~%")
  (format t "~%")
  (format t "2. Start it:~%")
  (format t "   sbcl --load mcp-lisp-server.lisp --eval '(mcp-lisp:main)'~%")
  (format t "~%")
  (format t "3. Send JSON-RPC requests via stdin~%")
  (format t "~%")
  (format t "4. Read responses from stdout~%")
  (format t "~%"))
