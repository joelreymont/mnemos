;;;; test-llm-runner.lisp
;;;; Test suite for LLM Runner package

(require :asdf)

;; Load the package (when available)
;; For now, we'll test what we can without dependencies

(defpackage :llm-runner-tests
  (:use :cl)
  (:export #:run-tests))

(in-package :llm-runner-tests)

(defvar *test-count* 0)
(defvar *test-passed* 0)
(defvar *test-failed* 0)

(defmacro assert-equal (expected actual &optional description)
  "Assert that expected equals actual."
  `(progn
     (incf *test-count*)
     (if (equal ,expected ,actual)
         (progn
           (incf *test-passed*)
           (format t "  ✓ ~A~%" (or ,description "Test passed")))
         (progn
           (incf *test-failed*)
           (format t "  ✗ ~A~%    Expected: ~S~%    Got: ~S~%"
                   (or ,description "Test failed")
                   ,expected ,actual)))))

(defmacro assert-true (expr &optional description)
  "Assert that expression is true."
  `(progn
     (incf *test-count*)
     (if ,expr
         (progn
           (incf *test-passed*)
           (format t "  ✓ ~A~%" (or ,description "Test passed")))
         (progn
           (incf *test-failed*)
           (format t "  ✗ ~A~%    Expression failed: ~S~%"
                   (or ,description "Test failed")
                   ',expr)))))

(defmacro assert-not-nil (expr &optional description)
  "Assert that expression is not nil."
  `(assert-true (not (null ,expr)) ,description))

;;; ----------------------------------------------------------------------------
;;; Mock LLM Client Tests
;;; ----------------------------------------------------------------------------

(defun test-client-creation ()
  "Test creating LLM client instances."
  (format t "~%Testing LLM Client Creation...~%")

  ;; We'll use simplified versions since we can't load the package yet
  ;; These tests verify the data structures work

  (let ((client-data (list :base-url "http://localhost:11434"
                           :model "qwen2.5-coder:7b"
                           :timeout 60)))
    (assert-equal "http://localhost:11434"
                  (getf client-data :base-url)
                  "Client base URL")
    (assert-equal "qwen2.5-coder:7b"
                  (getf client-data :model)
                  "Client model")
    (assert-equal 60
                  (getf client-data :timeout)
                  "Client timeout")))

;;; ----------------------------------------------------------------------------
;;; Prompt Template Tests
;;; ----------------------------------------------------------------------------

(defun test-prompt-substitution ()
  "Test prompt template variable substitution."
  (format t "~%Testing Prompt Substitution...~%")

  ;; Simple variable substitution logic
  (flet ((substitute-var (template var value)
           (let ((pattern (format nil "{{~A}}" var)))
             (loop with result = template
                   while (search pattern result :test #'string=)
                   do (setf result
                            (concatenate 'string
                                         (subseq result 0 (search pattern result :test #'string=))
                                         (format nil "~A" value)
                                         (subseq result (+ (search pattern result :test #'string=)
                                                           (length pattern)))))
                   finally (return result)))))

    (let* ((template "Hello, {{name}}! You are {{age}} years old.")
           (step1 (substitute-var template "name" "Alice"))
           (step2 (substitute-var step1 "age" 30)))

      (assert-equal "Hello, Alice! You are 30 years old."
                    step2
                    "Template substitution"))))

;;; ----------------------------------------------------------------------------
;;; Tool Schema Tests
;;; ----------------------------------------------------------------------------

(defun test-tool-schema-generation ()
  "Test generating OpenAI-compatible tool schemas."
  (format t "~%Testing Tool Schema Generation...~%")

  ;; Mock tool definition
  (let* ((tool-def (list :name "code/search"
                         :description "Search for code"
                         :schema (list (cons "type" "object")
                                       (cons "properties"
                                             (list (cons "query"
                                                         (list (cons "type" "string"))))))))
         (schema (list (cons "type" "function")
                       (cons "function"
                             (list (cons "name" (getf tool-def :name))
                                   (cons "description" (getf tool-def :description))
                                   (cons "parameters" (getf tool-def :schema)))))))

    (assert-equal "function"
                  (cdr (assoc "type" schema :test #'string=))
                  "Schema type is 'function'")

    (let ((function-obj (cdr (assoc "function" schema :test #'string=))))
      (assert-equal "code/search"
                    (cdr (assoc "name" function-obj :test #'string=))
                    "Function name")
      (assert-equal "Search for code"
                    (cdr (assoc "description" function-obj :test #'string=))
                    "Function description"))))

;;; ----------------------------------------------------------------------------
;;; Conversation Tests
;;; ----------------------------------------------------------------------------

(defun test-conversation-management ()
  "Test conversation state management."
  (format t "~%Testing Conversation Management...~%")

  ;; Mock conversation structure
  (let ((conversation (list :id "conv-123"
                            :messages '()
                            :max-messages 50)))

    ;; Add messages
    (let ((msg1 (list (cons "role" "user")
                      (cons "content" "Hello")))
          (msg2 (list (cons "role" "assistant")
                      (cons "content" "Hi there!"))))

      (setf (getf conversation :messages)
            (list msg1 msg2))

      (assert-equal 2
                    (length (getf conversation :messages))
                    "Message count")

      (assert-equal "user"
                    (cdr (assoc "role" (first (getf conversation :messages)) :test #'string=))
                    "First message role")

      (assert-equal "assistant"
                    (cdr (assoc "role" (second (getf conversation :messages)) :test #'string=))
                    "Second message role"))))

;;; ----------------------------------------------------------------------------
;;; Token Counting Tests
;;; ----------------------------------------------------------------------------

(defun test-token-estimation ()
  "Test token count estimation."
  (format t "~%Testing Token Estimation...~%")

  (flet ((estimate-tokens (text)
           (ceiling (length text) 4)))

    (assert-equal 3 (estimate-tokens "Hello World") "Short text tokens")
    (assert-equal 25 (estimate-tokens (make-string 100 :initial-element #\a)) "100 char text tokens")))

;;; ----------------------------------------------------------------------------
;;; Alist/Plist Conversion Tests
;;; ----------------------------------------------------------------------------

(defun test-alist-plist-conversion ()
  "Test alist to plist conversion."
  (format t "~%Testing Alist/Plist Conversion...~%")

  ;; Alist to Plist
  (flet ((alist-to-plist (alist)
           (loop for (key . value) in alist
                 append (list (intern (string-upcase key) :keyword) value))))

    (let* ((alist '(("name" . "Alice") ("age" . 30)))
           (plist (alist-to-plist alist)))

      (assert-equal "Alice" (getf plist :name) "Name from plist")
      (assert-equal 30 (getf plist :age) "Age from plist")))

  ;; Plist to Alist
  (flet ((plist-to-alist (plist)
           (loop for (key value) on plist by #'cddr
                 collect (cons (string-downcase (symbol-name key)) value))))

    (let* ((plist '(:name "Bob" :age 25))
           (alist (plist-to-alist plist)))

      (assert-equal "Bob"
                    (cdr (assoc "name" alist :test #'string=))
                    "Name from alist")
      (assert-equal 25
                    (cdr (assoc "age" alist :test #'string=))
                    "Age from alist"))))

;;; ----------------------------------------------------------------------------
;;; Response Parsing Tests
;;; ----------------------------------------------------------------------------

(defun test-response-parsing ()
  "Test parsing LLM completion responses."
  (format t "~%Testing Response Parsing...~%")

  ;; Mock response structure
  (let ((response '(("jsonrpc" . "2.0")
                    ("id" . 1)
                    ("choices" .
                     ((("message" .
                        (("role" . "assistant")
                         ("content" . "Hello, how can I help?")))
                       ("finish_reason" . "stop")))))))

    (let* ((choices (cdr (assoc "choices" response :test #'string=)))
           (choice (elt choices 0))
           (message (cdr (assoc "message" choice :test #'string=)))
           (content (cdr (assoc "content" message :test #'string=))))

      (assert-equal "Hello, how can I help?"
                    content
                    "Extracted content from response"))))

;;; ----------------------------------------------------------------------------
;;; Supervisor Tests
;;; ----------------------------------------------------------------------------

(defun test-supervisor-config ()
  "Test supervisor configuration."
  (format t "~%Testing Supervisor Configuration...~%")

  (flet ((default-port-for-runner (runner-type)
           (case runner-type
             (:ollama 11434)
             (:llama-server 8080)
             (:mlx 8080)
             (otherwise 8080))))

    (assert-equal 11434 (default-port-for-runner :ollama) "Ollama default port")
    (assert-equal 8080 (default-port-for-runner :llama-server) "llama-server default port")
    (assert-equal 8080 (default-port-for-runner :mlx) "MLX default port")))

;;; ----------------------------------------------------------------------------
;;; Integration Tests (Mock)
;;; ----------------------------------------------------------------------------

(defun test-end-to-end-conversation ()
  "Test a complete conversation flow with mocked LLM."
  (format t "~%Testing End-to-End Conversation (Mocked)...~%")

  ;; This would test the full flow:
  ;; 1. Create conversation
  ;; 2. Add user message
  ;; 3. Call LLM (mocked)
  ;; 4. Parse response
  ;; 5. Handle tool calls
  ;; 6. Add results back

  (let ((conversation (list :id "test-conv"
                            :messages '())))

    ;; Add user message
    (let ((user-msg (list (cons "role" "user")
                          (cons "content" "What is the weather?"))))
      (push user-msg (getf conversation :messages))

      ;; Mock LLM response with tool call
      (let ((llm-response (list (cons "role" "assistant")
                                (cons "content" nil)
                                (cons "tool_calls"
                                      (list (list (cons "id" "call_123")
                                                  (cons "function"
                                                        (list (cons "name" "get_weather")
                                                              (cons "arguments" "{\"location\": \"NYC\"}")))))))))

        (push llm-response (getf conversation :messages))

        ;; Mock tool execution
        (let ((tool-result (list (cons "role" "tool")
                                 (cons "tool_call_id" "call_123")
                                 (cons "content" "Sunny, 72F"))))

          (push tool-result (getf conversation :messages))

          ;; Verify conversation flow
          (assert-equal 3
                        (length (getf conversation :messages))
                        "Three messages in conversation"))))))

;;; ----------------------------------------------------------------------------
;;; Run All Tests
;;; ----------------------------------------------------------------------------

(defun run-tests ()
  "Run all tests and report results."
  (setf *test-count* 0
        *test-passed* 0
        *test-failed* 0)

  (format t "~%========================================~%")
  (format t "LLM Runner Package Test Suite~%")
  (format t "========================================~%")

  ;; Run test suites
  (test-client-creation)
  (test-prompt-substitution)
  (test-tool-schema-generation)
  (test-conversation-management)
  (test-token-estimation)
  (test-alist-plist-conversion)
  (test-response-parsing)
  (test-supervisor-config)
  (test-end-to-end-conversation)

  ;; Report results
  (format t "~%========================================~%")
  (format t "Test Results:~%")
  (format t "  Total:  ~A~%" *test-count*)
  (format t "  Passed: ~A~%" *test-passed*)
  (format t "  Failed: ~A~%" *test-failed*)
  (format t "========================================~%")

  (if (= *test-failed* 0)
      (format t "~%✓ All tests passed!~%")
      (format t "~%✗ Some tests failed.~%"))

  ;; Return T if all passed
  (= *test-failed* 0))

;;; Run tests if loaded directly
(when (find-package :llm-runner-tests)
  (in-package :llm-runner-tests)
  (run-tests))
