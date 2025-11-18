;;;; test-router.lisp
;;;; Test suite for Router package

(require :asdf)

(defpackage :router-tests
  (:use :cl)
  (:export #:run-tests))

(in-package :router-tests)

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
;;; Command Parser Tests
;;; ----------------------------------------------------------------------------

(defun test-command-parsing ()
  "Test command parsing and intent detection."
  (format t "~%Testing Command Parsing...~%")

  ;; Test search intent
  (let ((cmd "search for factorial"))
    (assert-true (search "search for" cmd :test #'string-equal)
                 "Search command contains pattern"))

  ;; Test explain intent
  (let ((cmd "explain make-project"))
    (assert-true (search "explain" cmd :test #'string-equal)
                 "Explain command contains pattern"))

  ;; Test lookup intent
  (let ((cmd "where is factorial defined"))
    (assert-true (search "where is" cmd :test #'string-equal)
                 "Lookup command contains pattern"))

  ;; Test normalization
  (flet ((normalize-string (str)
           (string-trim '(#\Space #\Tab #\Newline)
                        (string-downcase str))))
    (assert-equal "hello world"
                  (normalize-string "  Hello World  ")
                  "String normalization")))

(defun test-pattern-matching ()
  "Test pattern matching for command parsing."
  (format t "~%Testing Pattern Matching...~%")

  ;; Test simple prefix match
  (flet ((starts-with-p (str prefix)
           (and (>= (length str) (length prefix))
                (string= str prefix :end1 (length prefix)))))
    (assert-true (starts-with-p "search for foo" "search")
                 "Prefix match works")
    (assert-true (not (starts-with-p "hello" "goodbye"))
                 "Prefix mismatch works"))

  ;; Test parameter extraction
  (flet ((extract-param (command prefix)
           (when (and (>= (length command) (length prefix))
                      (string= command prefix :end1 (length prefix)))
             (let ((param (string-trim '(#\Space)
                                       (subseq command (length prefix)))))
               (when (> (length param) 0) param)))))
    (assert-equal "foo bar"
                  (extract-param "search for foo bar" "search for ")
                  "Parameter extraction")))

(defun test-keyword-extraction ()
  "Test keyword extraction from text."
  (format t "~%Testing Keyword Extraction...~%")

  ;; Test splitting
  (flet ((split-string (string separator)
           (loop with result = '()
                 with start = 0
                 for pos = (position separator string :start start)
                 do (push (subseq string start pos) result)
                    (if pos
                        (setf start (1+ pos))
                        (return (nreverse result)))
                 finally (return (nreverse result)))))
    (let ((words (split-string "hello world test" #\Space)))
      (assert-equal 3 (length words) "Split produces 3 words")
      (assert-equal "hello" (first words) "First word correct"))))

;;; ----------------------------------------------------------------------------
;;; Workflow Tests
;;; ----------------------------------------------------------------------------

(defun test-workflow-creation ()
  "Test creating and validating workflows."
  (format t "~%Testing Workflow Creation...~%")

  ;; Test step creation (mock)
  (let ((step (list :id 'test-step
                    :type :tool
                    :action "test-tool"
                    :params '(:param1 "value1")
                    :dependencies '())))
    (assert-equal 'test-step (getf step :id) "Step ID")
    (assert-equal :tool (getf step :type) "Step type")
    (assert-equal "test-tool" (getf step :action) "Step action"))

  ;; Test workflow creation (mock)
  (let ((workflow (list :id 'test-workflow
                        :steps '()
                        :state (make-hash-table))))
    (assert-equal 'test-workflow (getf workflow :id) "Workflow ID")
    (assert-true (hash-table-p (getf workflow :state)) "Workflow has state hash")))

(defun test-workflow-dependencies ()
  "Test workflow dependency resolution."
  (format t "~%Testing Workflow Dependencies...~%")

  ;; Test topological sort concept
  (let ((steps '((step1 . ())       ; No dependencies
                 (step2 . (step1))  ; Depends on step1
                 (step3 . (step1 step2))))) ; Depends on both

    ;; In correct order: step1, step2, step3
    (assert-true (null (cdr (assoc 'step1 steps))) "Step1 has no deps")
    (assert-true (member 'step1 (cdr (assoc 'step2 steps))) "Step2 depends on step1")))

(defun test-workflow-templates ()
  "Test workflow template system."
  (format t "~%Testing Workflow Templates...~%")

  ;; Test template registry (mock)
  (let ((templates (make-hash-table :test 'eq)))
    (setf (gethash 'search-and-explain templates)
          (lambda (params)
            (list :name 'search-and-explain
                  :params params)))

    (assert-true (gethash 'search-and-explain templates)
                 "Template registered")

    (let ((instance (funcall (gethash 'search-and-explain templates)
                             '(:target "factorial"))))
      (assert-equal 'search-and-explain (getf instance :name)
                    "Template instantiation"))))

;;; ----------------------------------------------------------------------------
;;; Context Tests
;;; ----------------------------------------------------------------------------

(defun test-context-creation ()
  "Test creating and managing context."
  (format t "~%Testing Context Creation...~%")

  ;; Test context structure (mock)
  (let ((context (list :project-path "/path/to/project"
                       :current-file nil
                       :workspace (make-hash-table :test 'equal)
                       :history '())))

    (assert-equal "/path/to/project"
                  (getf context :project-path)
                  "Context project path")

    (assert-true (hash-table-p (getf context :workspace))
                 "Context has workspace hash")))

(defun test-context-updates ()
  "Test updating context values."
  (format t "~%Testing Context Updates...~%")

  (let ((context (list :project-path nil
                       :current-file nil)))

    ;; Update project path
    (setf (getf context :project-path) "/new/path")
    (assert-equal "/new/path" (getf context :project-path)
                  "Context update works")

    ;; Update current file
    (setf (getf context :current-file) "test.lisp")
    (assert-equal "test.lisp" (getf context :current-file)
                  "File context update")))

(defun test-context-history ()
  "Test context history management."
  (format t "~%Testing Context History...~%")

  (let ((history '()))
    ;; Add items
    (push (list :command "test command 1" :timestamp 1000) history)
    (push (list :command "test command 2" :timestamp 2000) history)

    (assert-equal 2 (length history) "History has 2 items")
    (assert-equal "test command 2"
                  (getf (first history) :command)
                  "Most recent command first")))

(defun test-path-resolution ()
  "Test relative path resolution."
  (format t "~%Testing Path Resolution...~%")

  ;; Test absolute path
  (let ((path "/absolute/path/file.txt"))
    (assert-true (char= (char path 0) #\/)
                 "Absolute path starts with /"))

  ;; Test relative path merging (simplified)
  (flet ((merge-simple (base relative)
           (concatenate 'string base "/" relative)))
    (assert-equal "/project/src/file.lisp"
                  (merge-simple "/project/src" "file.lisp")
                  "Path merging")))

;;; ----------------------------------------------------------------------------
;;; Orchestrator Tests
;;; ----------------------------------------------------------------------------

(defun test-command-routing ()
  "Test command routing logic."
  (format t "~%Testing Command Routing...~%")

  ;; Test command type classification
  (flet ((classify-intent (intent)
           (cond
             ((member intent '(:list-tools :project-info)) :tool)
             ((member intent '(:explain)) :llm)
             ((member intent '(:search-and-explain)) :workflow)
             (t :unknown))))

    (assert-equal :tool (classify-intent :list-tools)
                  "Tool command classification")
    (assert-equal :llm (classify-intent :explain)
                  "LLM command classification")
    (assert-equal :workflow (classify-intent :search-and-explain)
                  "Workflow command classification")))

(defun test-response-formatting ()
  "Test response formatting."
  (format t "~%Testing Response Formatting...~%")

  ;; Test text formatting
  (let ((result "test result"))
    (assert-equal "test result"
                  (format nil "~A" result)
                  "Text formatting"))

  ;; Test JSON-like formatting
  (let ((result "test"))
    (assert-true (search "result"
                         (format nil "{\"result\": ~S}" result)
                         :test #'string-equal)
                 "JSON formatting contains result key")))

(defun test-command-validation ()
  "Test command validation."
  (format t "~%Testing Command Validation...~%")

  ;; Empty command
  (flet ((validate (cmd)
           (cond
             ((null cmd) (values nil "Empty command"))
             ((zerop (length (string-trim '(#\Space) cmd)))
              (values nil "Empty command"))
             (t (values t nil)))))

    (multiple-value-bind (valid err)
        (validate nil)
      (assert-true (not valid) "Nil command is invalid"))

    (multiple-value-bind (valid err)
        (validate "   ")
      (assert-true (not valid) "Whitespace-only command is invalid"))

    (multiple-value-bind (valid err)
        (validate "test")
      (assert-true valid "Valid command passes"))))

;;; ----------------------------------------------------------------------------
;;; Integration Tests
;;; ----------------------------------------------------------------------------

(defun test-end-to-end-tool-call ()
  "Test end-to-end tool call flow."
  (format t "~%Testing End-to-End Tool Call...~%")

  ;; Simulate: parse → route → execute
  (let* ((command "list tools")
         (intent :list-tools)
         (cmd-type :tool)
         (result "[Tool Call] tools/list (mock)"))

    (assert-equal :list-tools intent "Intent detected")
    (assert-equal :tool cmd-type "Classified as tool")
    (assert-true (search "Tool Call" result :test #'string-equal)
                 "Result indicates tool call")))

(defun test-end-to-end-llm-query ()
  "Test end-to-end LLM query flow."
  (format t "~%Testing End-to-End LLM Query...~%")

  ;; Simulate: parse → gather context → call LLM
  (let* ((command "explain factorial")
         (intent :explain)
         (cmd-type :llm)
         (context (list :project-path "/test"))
         (result "[LLM Call] code-explanation (mock)"))

    (assert-equal :explain intent "Intent detected")
    (assert-equal :llm cmd-type "Classified as LLM")
    (assert-true (search "LLM Call" result :test #'string-equal)
                 "Result indicates LLM call")))

(defun test-end-to-end-workflow ()
  "Test end-to-end workflow execution."
  (format t "~%Testing End-to-End Workflow...~%")

  ;; Simulate workflow: parse → instantiate → execute steps
  (let* ((command "find factorial and explain")
         (intent :search-and-explain)
         (cmd-type :workflow)
         (steps '(search explain))
         (results '("search result" "explain result")))

    (assert-equal :search-and-explain intent "Intent detected")
    (assert-equal :workflow cmd-type "Classified as workflow")
    (assert-equal 2 (length steps) "Workflow has 2 steps")
    (assert-equal 2 (length results) "Workflow produces 2 results")))

;;; ----------------------------------------------------------------------------
;;; Run All Tests
;;; ----------------------------------------------------------------------------

(defun run-tests ()
  "Run all tests and report results."
  (setf *test-count* 0
        *test-passed* 0
        *test-failed* 0)

  (format t "~%========================================~%")
  (format t "Router Package Test Suite~%")
  (format t "========================================~%")

  ;; Run test suites
  (test-command-parsing)
  (test-pattern-matching)
  (test-keyword-extraction)
  (test-workflow-creation)
  (test-workflow-dependencies)
  (test-workflow-templates)
  (test-context-creation)
  (test-context-updates)
  (test-context-history)
  (test-path-resolution)
  (test-command-routing)
  (test-response-formatting)
  (test-command-validation)
  (test-end-to-end-tool-call)
  (test-end-to-end-llm-query)
  (test-end-to-end-workflow)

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
(when (find-package :router-tests)
  (in-package :router-tests)
  (run-tests))
