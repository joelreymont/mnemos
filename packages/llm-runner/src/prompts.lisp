;;;; prompts.lisp
;;;; Prompt templates and context assembly for LLM

(in-package :hemis.llm)

;;; ----------------------------------------------------------------------------
;;; Prompt Template System
;;; ----------------------------------------------------------------------------

(defstruct (prompt-template (:constructor %make-prompt-template))
  "A prompt template with variable substitution."
  (name "" :type string)
  (template "" :type string)
  (variables '() :type list))

(defun make-prompt-template (name template &optional variables)
  "Create a new prompt template.
   TEMPLATE is a string with {{variable}} placeholders.
   VARIABLES is a list of expected variable names."
  (%make-prompt-template :name name
                         :template template
                         :variables variables))

(defun substitute-variable (template var value)
  "Replace {{var}} with value in template."
  (let ((pattern (format nil "{{~A}}" var)))
    (loop with result = template
          while (search pattern result :test #'string=)
          do (setf result
                   (concatenate 'string
                                (subseq result 0 (search pattern result :test #'string=))
                                (format nil "~A" value)
                                (subseq result (+ (search pattern result :test #'string=)
                                                  (length pattern)))))
          finally (return result))))

(defun render-prompt (template variables)
  "Render a prompt template with variable substitutions.
   VARIABLES is an alist of (name . value) pairs."
  (let ((rendered (prompt-template-template template)))
    (dolist (var-pair variables)
      (let ((var-name (car var-pair))
            (var-value (cdr var-pair)))
        (setf rendered (substitute-variable rendered var-name var-value))))
    rendered))

;;; ----------------------------------------------------------------------------
;;; System Prompts
;;; ----------------------------------------------------------------------------

(defparameter *hemis-system-prompt*
  "You are Hemis, an intelligent code assistant with deep knowledge of software development.
You have access to a codebase index and can query code, symbols, and documentation.
Your role is to help developers understand and work with their code effectively.

When answering questions:
- Be concise and precise
- Cite specific code locations when relevant
- Use the available tools to gather information
- Explain complex concepts clearly
- Suggest improvements when appropriate

You have access to the following types of tools:
- Code search and symbol lookup
- File reading and writing
- Project structure analysis
- Documentation queries"
  "The main system prompt for Hemis.")

(defparameter *code-explanation-prompt*
  (make-prompt-template
   "code-explanation"
   "Explain the following code from {{file}}:

```{{language}}
{{code}}
```

Context:
- File: {{file}}
- Lines: {{start_line}}-{{end_line}}
- Project: {{project}}

Please provide:
1. A brief summary of what this code does
2. Key functions or classes and their purposes
3. Any notable patterns or techniques used
4. Potential issues or improvements"
   '(file language code start_line end_line project))
  "Template for code explanation requests.")

(defparameter *symbol-lookup-prompt*
  (make-prompt-template
   "symbol-lookup"
   "Find information about the symbol: {{symbol}}

Search scope: {{scope}}
Project: {{project}}

Please provide:
1. Where the symbol is defined
2. Its type (function, class, variable, etc.)
3. Brief description of its purpose
4. Where it's used in the codebase"
   '(symbol scope project))
  "Template for symbol lookup requests.")

(defparameter *project-summary-prompt*
  (make-prompt-template
   "project-summary"
   "Provide a summary of the project at: {{path}}

Project stats:
- Files indexed: {{file_count}}
- Primary language: {{language}}
- Key directories: {{directories}}

Please provide:
1. Overall project structure
2. Main components or modules
3. Technology stack
4. Entry points or main files"
   '(path file_count language directories))
  "Template for project summary requests.")

;;; ----------------------------------------------------------------------------
;;; Context Assembly
;;; ----------------------------------------------------------------------------

(defun collect-code-snippet (file-path start-line end-line)
  "Collect a code snippet from a file.
   Returns a string with the code content."
  ;; TODO: Integrate with hemis.index to get actual file content
  (format nil ";; Code from ~A:~A-~A~%;; (To be implemented)"
          file-path start-line end-line))

(defun collect-symbol-definition (symbol-name)
  "Collect the definition of a symbol.
   Returns information about where and how the symbol is defined."
  ;; TODO: Integrate with hemis.index to query symbol graph
  (format nil ";; Definition of ~A~%;; (To be implemented)" symbol-name))

(defun collect-related-notes (topic)
  "Collect notes related to a topic.
   Returns a list of note content."
  ;; TODO: Integrate with hemis.index to query notes
  (format nil ";; Notes about ~A~%;; (To be implemented)" topic))

(defun assemble-context (elements)
  "Assemble context from various elements.
   ELEMENTS is a list of context items, each being:
   (:code file start end) or
   (:symbol name) or
   (:note topic) or
   (:text string)"
  (with-output-to-string (stream)
    (dolist (element elements)
      (case (car element)
        (:code
         (destructuring-bind (file start end) (cdr element)
           (format stream "~A~%~%" (collect-code-snippet file start end))))
        (:symbol
         (let ((symbol-name (cadr element)))
           (format stream "~A~%~%" (collect-symbol-definition symbol-name))))
        (:note
         (let ((topic (cadr element)))
           (format stream "~A~%~%" (collect-related-notes topic))))
        (:text
         (format stream "~A~%~%" (cadr element)))
        (otherwise
         (format stream "Unknown context element: ~S~%~%" element))))))

;;; ----------------------------------------------------------------------------
;;; Token Management
;;; ----------------------------------------------------------------------------

(defun estimate-token-count (text)
  "Estimate the number of tokens in text.
   This is a rough approximation: ~4 characters per token."
  (ceiling (length text) 4))

(defun truncate-context (context max-tokens)
  "Truncate context to fit within max-tokens.
   Returns the truncated context string."
  (let ((estimated-tokens (estimate-token-count context)))
    (if (<= estimated-tokens max-tokens)
        context
        ;; Truncate to approximately max-tokens
        (let ((max-chars (* max-tokens 4)))
          (if (> (length context) max-chars)
              (concatenate 'string
                           (subseq context 0 max-chars)
                           "\n\n[... context truncated ...]")
              context)))))

;;; ----------------------------------------------------------------------------
;;; Message Builders
;;; ----------------------------------------------------------------------------

(defmacro defmessage (role content-expr)
  "Macro to build a message object.
   Reusable across different message types."
  `(list (cons "role" ,role)
         (cons "content" ,content-expr)))

(defun make-system-message (content)
  "Create a system message."
  (defmessage "system" content))

(defun make-user-message (content)
  "Create a user message."
  (defmessage "user" content))

(defun make-assistant-message (content &optional tool-calls)
  "Create an assistant message, optionally with tool calls."
  (if tool-calls
      (list (cons "role" "assistant")
            (cons "content" content)
            (cons "tool_calls" tool-calls))
      (defmessage "assistant" content)))

(defun make-tool-message (tool-call-id content)
  "Create a tool result message."
  (list (cons "role" "tool")
        (cons "tool_call_id" tool-call-id)
        (cons "content" content)))

;;; ----------------------------------------------------------------------------
;;; Conversation Helpers
;;; ----------------------------------------------------------------------------

(defun build-conversation-messages (system-prompt user-query &optional context)
  "Build a complete conversation message list.
   Returns a list suitable for chat-completion."
  (let ((messages (list (make-system-message system-prompt))))
    (when context
      (push (make-user-message (format nil "Context:~%~%~A" context)) messages))
    (push (make-user-message user-query) messages)
    (nreverse messages)))
