;;;; parser.lisp
;;;; Command parsing and intent detection

(in-package :hemis.router)

;;; ----------------------------------------------------------------------------
;;; Error Conditions
;;; ----------------------------------------------------------------------------

(define-condition router-error (error)
  ((message :initarg :message :reader router-error-message))
  (:report (lambda (condition stream)
             (format stream "Router Error: ~A" (router-error-message condition)))))

(define-condition command-parse-error (router-error)
  ()
  (:report (lambda (condition stream)
             (format stream "Command Parse Error: ~A" (router-error-message condition)))))

;;; ----------------------------------------------------------------------------
;;; Command Structure
;;; ----------------------------------------------------------------------------

(defstruct (parsed-command (:constructor %make-parsed-command))
  "Represents a parsed user command."
  (intent :unknown :type keyword)         ; :search, :explain, :refactor, etc.
  (params nil :type list)                  ; Parameters as plist
  (original "" :type string)               ; Original command text
  (confidence 0.0 :type float))            ; Confidence in parse (0.0-1.0)

(defun make-parsed-command (intent params original &optional (confidence 1.0))
  "Create a parsed command."
  (%make-parsed-command :intent intent
                        :params params
                        :original original
                        :confidence confidence))

;;; ----------------------------------------------------------------------------
;;; Intent Patterns
;;; ----------------------------------------------------------------------------

(defparameter *intent-patterns*
  '(;; Search patterns
    (:search
     ("search for ~A" :target)
     ("find ~A" :target)
     ("look for ~A" :target)
     ("locate ~A" :target))

    ;; Explanation patterns
    (:explain
     ("explain ~A" :target)
     ("what does ~A do" :target)
     ("how does ~A work" :target)
     ("describe ~A" :target))

    ;; Symbol lookup patterns
    (:lookup
     ("where is ~A defined" :symbol)
     ("find definition of ~A" :symbol)
     ("show definition ~A" :symbol)
     ("lookup ~A" :symbol))

    ;; File operations
    (:read-file
     ("read file ~A" :path)
     ("show file ~A" :path)
     ("cat ~A" :path))

    (:write-file
     ("write to ~A" :path)
     ("save to ~A" :path))

    ;; Project operations
    (:project-info
     ("project info")
     ("show project")
     ("current project"))

    (:list-tools
     ("list tools")
     ("show tools")
     ("what tools"))

    ;; Multi-step workflows
    (:search-and-explain
     ("find ~A and explain" :target)
     ("search for ~A and explain it" :target)
     ("explain the ~A function" :target))

    (:lookup-and-usage
     ("where is ~A used" :symbol)
     ("show usage of ~A" :symbol)
     ("find references to ~A" :symbol))

    ;; Context switches
    (:switch-project
     ("switch to ~A" :project)
     ("open project ~A" :project)
     ("load ~A" :project)))

  "Intent patterns for command parsing. Each pattern is (intent . patterns).")

;;; ----------------------------------------------------------------------------
;;; Pattern Matching
;;; ----------------------------------------------------------------------------

(defun normalize-string (str)
  "Normalize a string for matching (lowercase, trim)."
  (string-trim '(#\Space #\Tab #\Newline)
               (string-downcase str)))

(defun match-pattern (command pattern param-name)
  "Try to match a command against a pattern.
   PATTERN is a string like 'search for ~A'
   PARAM-NAME is the keyword for the captured parameter
   Returns (values matched-p params) where params is a plist"
  (let* ((norm-command (normalize-string command))
         (norm-pattern (normalize-string pattern))
         (pattern-parts (split-pattern norm-pattern)))

    ;; Simple implementation: check if pattern prefix matches
    ;; and extract everything after as the parameter
    (when (starts-with-p norm-command (first pattern-parts))
      (let ((param-value (extract-param norm-command (first pattern-parts))))
        (when param-value
          (values t (list param-name param-value)))))))

(defun split-pattern (pattern)
  "Split a pattern at ~A placeholder."
  (let ((tilde-pos (search "~a" pattern :test #'string-equal)))
    (if tilde-pos
        (list (subseq pattern 0 tilde-pos)
              (subseq pattern (+ tilde-pos 2)))
        (list pattern ""))))

(defun starts-with-p (str prefix)
  "Check if string starts with prefix."
  (and (>= (length str) (length prefix))
       (string= str prefix :end1 (length prefix))))

(defun extract-param (command prefix)
  "Extract parameter from command after prefix."
  (when (starts-with-p command prefix)
    (let ((param (string-trim '(#\Space) (subseq command (length prefix)))))
      (when (> (length param) 0)
        param))))

;;; ----------------------------------------------------------------------------
;;; Intent Detection
;;; ----------------------------------------------------------------------------

(defun detect-intent (command)
  "Detect the intent from a command string.
   Returns (values intent params confidence)"
  (loop for (intent . patterns) in *intent-patterns*
        do (loop for (pattern param-name) in patterns
                 do (multiple-value-bind (matched params)
                        (match-pattern command pattern param-name)
                      (when matched
                        (return-from detect-intent
                          (values intent params 1.0)))))
        finally (return (values :unknown nil 0.0))))

;;; ----------------------------------------------------------------------------
;;; Keyword Extraction
;;; ----------------------------------------------------------------------------

(defun extract-keywords (text)
  "Extract potential keywords from text.
   Simple implementation: split on spaces, filter short words."
  (let ((words (split-string text #\Space)))
    (remove-if (lambda (word)
                 (or (< (length word) 3)
                     (member word '("the" "and" "or" "for" "with" "from" "to")
                             :test #'string-equal)))
               words)))

(defun split-string (string separator)
  "Split a string by separator character."
  (loop with result = '()
        with start = 0
        for pos = (position separator string :start start)
        do (push (subseq string start pos) result)
           (if pos
               (setf start (1+ pos))
               (return (nreverse result)))
        finally (return (nreverse result))))

;;; ----------------------------------------------------------------------------
;;; Command Parsing
;;; ----------------------------------------------------------------------------

(defun parse-command (command-string)
  "Parse a command string and return a parsed-command structure."
  (when (null command-string)
    (error 'command-parse-error :message "Empty command"))

  (multiple-value-bind (intent params confidence)
      (detect-intent command-string)

    ;; If no intent detected, try to extract keywords for generic search
    (when (eq intent :unknown)
      (let ((keywords (extract-keywords command-string)))
        (when keywords
          (setf intent :search
                params (list :target (format nil "~{~A~^ ~}" keywords))
                confidence 0.5))))

    (make-parsed-command intent params command-string confidence)))

;;; ----------------------------------------------------------------------------
;;; Command Classification
;;; ----------------------------------------------------------------------------

(defun command-type (parsed-command)
  "Classify a parsed command into execution type.
   Returns: :tool (direct tool call)
            :llm (LLM query)
            :workflow (multi-step workflow)
            :context (context switch)"
  (case (parsed-command-intent parsed-command)
    ;; Direct tool calls
    ((:list-tools :project-info :read-file :write-file)
     :tool)

    ;; LLM queries
    ((:explain)
     :llm)

    ;; Multi-step workflows
    ((:search-and-explain :lookup-and-usage)
     :workflow)

    ;; Context switches
    ((:switch-project)
     :context)

    ;; Ambiguous - could be tool or LLM depending on complexity
    ((:search :lookup)
     :tool)

    ;; Unknown - default to LLM
    (otherwise :llm)))

;;; ----------------------------------------------------------------------------
;;; Parameter Helpers
;;; ----------------------------------------------------------------------------

(defun get-param (parsed-command param-name &optional default)
  "Get a parameter from a parsed command."
  (getf (parsed-command-params parsed-command) param-name default))

(defun has-param-p (parsed-command param-name)
  "Check if a parsed command has a parameter."
  (member param-name (parsed-command-params parsed-command)))

;;; ----------------------------------------------------------------------------
;;; Command Metadata
;;; ----------------------------------------------------------------------------

(defun command-requires-llm-p (parsed-command)
  "Check if a command requires LLM processing."
  (member (command-type parsed-command) '(:llm :workflow)))

(defun command-is-query-p (parsed-command)
  "Check if a command is asking a question."
  (member (parsed-command-intent parsed-command)
          '(:explain :lookup-and-usage)))

(defun command-modifies-state-p (parsed-command)
  "Check if a command will modify state."
  (member (parsed-command-intent parsed-command)
          '(:write-file :switch-project)))
