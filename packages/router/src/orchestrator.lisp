;;;; orchestrator.lisp
;;;; Main orchestration logic for command routing

(in-package :hemis.router)

;;; ----------------------------------------------------------------------------
;;; Main Entry Point
;;; ----------------------------------------------------------------------------

(defun handle-command (command-string context)
  "Handle a user command.
   This is the main entry point for command routing.
   Returns a response suitable for sending back to the user."
  (format t "~%=== Handling Command: ~A ===~%" command-string)

  ;; Parse the command
  (let ((parsed (parse-command command-string)))
    (format t "Intent: ~A (confidence: ~,2F)~%"
            (parsed-command-intent parsed)
            (parsed-command-confidence parsed))
    (format t "Params: ~S~%" (parsed-command-params parsed))

    ;; Route based on command type
    (let ((cmd-type (command-type parsed)))
      (format t "Command type: ~A~%" cmd-type)

      (let ((result
              (case cmd-type
                (:tool
                 (execute-simple-tool parsed context))
                (:llm
                 (execute-llm-query parsed context))
                (:workflow
                 (execute-workflow-command parsed context))
                (:context
                 (execute-context-switch parsed context))
                (otherwise
                 (format nil "Unknown command type: ~A" cmd-type)))))

        ;; Add to history
        (add-to-history context command-string result)

        ;; Return result
        result))))

;;; ----------------------------------------------------------------------------
;;; Simple Tool Execution
;;; ----------------------------------------------------------------------------

(defun execute-simple-tool (parsed-command context)
  "Execute a simple tool call without LLM involvement."
  (let ((intent (parsed-command-intent parsed-command))
        (params (parsed-command-params parsed-command)))

    (format t "~%Executing tool for intent: ~A~%" intent)

    (case intent
      (:search
       (let ((target (get-param parsed-command :target)))
         (call-tool "code/search" (list :query target) context)))

      (:lookup
       (let ((symbol (get-param parsed-command :symbol)))
         (call-tool "symbol/lookup" (list :symbol symbol) context)))

      (:read-file
       (let ((path (get-param parsed-command :path)))
         (call-tool "file/read" (list :path (resolve-relative-path context path)) context)))

      (:write-file
       (let ((path (get-param parsed-command :path)))
         (call-tool "file/write" (list :path (resolve-relative-path context path)) context)))

      (:list-tools
       (call-tool "tools/list" nil context))

      (:project-info
       (call-tool "project/info" nil context))

      (otherwise
       (format nil "No tool mapping for intent: ~A" intent)))))

;;; ----------------------------------------------------------------------------
;;; LLM Query Execution
;;; ----------------------------------------------------------------------------

(defun execute-llm-query (parsed-command context)
  "Execute an LLM query with appropriate context."
  (let ((intent (parsed-command-intent parsed-command))
        (params (parsed-command-params parsed-command)))

    (format t "~%Executing LLM query for intent: ~A~%" intent)

    ;; Gather context for LLM
    (let ((llm-context (gather-llm-context context)))

      (case intent
        (:explain
         (let ((target (get-param parsed-command :target)))
           ;; Gather code context for the target
           (let ((code-context (gather-code-context context target)))
             (call-llm "code-explanation"
                       (list :target target
                             :code code-context
                             :context llm-context)
                       context))))

        (otherwise
         ;; Generic LLM query
         (call-llm "generic-query"
                   (list :query (parsed-command-original parsed-command)
                         :context llm-context)
                   context))))))

;;; ----------------------------------------------------------------------------
;;; Workflow Execution
;;; ----------------------------------------------------------------------------

(defun execute-workflow-command (parsed-command context)
  "Execute a multi-step workflow."
  (let ((intent (parsed-command-intent parsed-command))
        (params (parsed-command-params parsed-command)))

    (format t "~%Executing workflow for intent: ~A~%" intent)

    ;; Map intent to workflow template
    (let ((workflow-name (intent-to-workflow-name intent)))
      (if workflow-name
          (let ((workflow (instantiate-workflow workflow-name params)))
            (execute-workflow workflow context))
          (format nil "No workflow defined for intent: ~A" intent)))))

(defun intent-to-workflow-name (intent)
  "Map a command intent to a workflow template name."
  (case intent
    (:search-and-explain 'search-and-explain)
    (:lookup-and-usage 'lookup-and-usage)
    (otherwise nil)))

;;; ----------------------------------------------------------------------------
;;; Context Switch Execution
;;; ----------------------------------------------------------------------------

(defun execute-context-switch (parsed-command context)
  "Execute a context switch command."
  (let ((intent (parsed-command-intent parsed-command))
        (params (parsed-command-params parsed-command)))

    (format t "~%Executing context switch for intent: ~A~%" intent)

    (case intent
      (:switch-project
       (let ((project-path (get-param parsed-command :project)))
         (update-context context :project-path project-path)
         (update-context context :current-file nil)  ; Clear file context
         (update-context context :current-symbol nil) ; Clear symbol context
         (format nil "Switched to project: ~A" project-path)))

      (otherwise
       (format nil "No context switch defined for intent: ~A" intent)))))

;;; ----------------------------------------------------------------------------
;;; Tool Call Interface
;;; ----------------------------------------------------------------------------

(defun call-tool (tool-name params context)
  "Call a backend tool.
   This is a placeholder that will integrate with hemis.tools."
  (declare (ignore context))
  (format nil "[Tool Call] ~A with params ~S~%(To be integrated with hemis.tools)"
          tool-name params))

;;; ----------------------------------------------------------------------------
;;; LLM Call Interface
;;; ----------------------------------------------------------------------------

(defun call-llm (prompt-type params context)
  "Call the LLM with a specific prompt type.
   This is a placeholder that will integrate with hemis.llm."
  (declare (ignore context))
  (format nil "[LLM Call] ~A with params ~S~%(To be integrated with hemis.llm)"
          prompt-type params))

;;; ----------------------------------------------------------------------------
;;; Response Formatting
;;; ----------------------------------------------------------------------------

(defun format-response (result &key (format-type :text))
  "Format a response for the user.
   FORMAT-TYPE can be :text, :json, :markdown."
  (case format-type
    (:text
     (format nil "~A" result))
    (:json
     ;; Would use Jonathan to encode as JSON
     (format nil "{\"result\": ~S}" result))
    (:markdown
     (format nil "```~%~A~%```" result))
    (otherwise
     (format nil "~A" result))))

;;; ----------------------------------------------------------------------------
;;; Streaming Support
;;; ----------------------------------------------------------------------------

(defun handle-command-streaming (command-string context callback)
  "Handle a command with streaming response.
   CALLBACK is called for each chunk: (lambda (chunk) ...)"
  ;; Parse and route
  (let ((parsed (parse-command command-string)))
    (if (command-requires-llm-p parsed)
        ;; Stream from LLM
        (stream-llm-response parsed context callback)
        ;; Non-streaming - just call callback once with full result
        (let ((result (handle-command command-string context)))
          (funcall callback result)))))

(defun stream-llm-response (parsed-command context callback)
  "Stream LLM response in chunks.
   Placeholder for hemis.llm integration."
  (declare (ignore parsed-command context))
  ;; Simulate streaming
  (let ((chunks '("This " "is " "a " "streaming " "response " "from " "LLM")))
    (dolist (chunk chunks)
      (funcall callback chunk))))

;;; ----------------------------------------------------------------------------
;;; Batch Command Processing
;;; ----------------------------------------------------------------------------

(defun handle-commands (command-strings context)
  "Handle multiple commands in sequence.
   Returns a list of results."
  (mapcar (lambda (cmd) (handle-command cmd context))
          command-strings))

;;; ----------------------------------------------------------------------------
;;; Error Recovery
;;; ----------------------------------------------------------------------------

(defun handle-command-with-retry (command-string context &optional (max-retries 3))
  "Handle a command with retry logic for transient failures."
  (let ((attempt 0))
    (loop
      (handler-case
          (return (handle-command command-string context))
        (router-error (e)
          (incf attempt)
          (if (>= attempt max-retries)
              (error e)
              (progn
                (format t "~%Command failed (attempt ~A/~A): ~A~%Retrying...~%"
                        attempt max-retries (router-error-message e))
                (sleep (* attempt 0.5))))))))) ; Exponential backoff

;;; ----------------------------------------------------------------------------
;;; Command Validation
;;; ----------------------------------------------------------------------------

(defun validate-command (command-string)
  "Validate a command before execution.
   Returns (values valid-p error-message)"
  (cond
    ((null command-string)
     (values nil "Empty command"))
    ((zerop (length (string-trim '(#\Space #\Tab #\Newline) command-string)))
     (values nil "Empty command"))
    ((> (length command-string) 10000)
     (values nil "Command too long (max 10000 characters)"))
    (t
     (values t nil))))

;;; ----------------------------------------------------------------------------
;;; Router Statistics
;;; ----------------------------------------------------------------------------

(defparameter *router-stats* (make-hash-table :test 'eq)
  "Statistics about command routing.")

(defun record-command-stat (intent)
  "Record a command execution for statistics."
  (incf (gethash intent *router-stats* 0)))

(defun get-router-stats ()
  "Get router statistics."
  (loop for intent being the hash-keys of *router-stats*
        using (hash-value count)
        collect (list intent count)))

(defun reset-router-stats ()
  "Reset router statistics."
  (setf *router-stats* (make-hash-table :test 'eq)))
