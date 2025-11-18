;;;; conversation.lisp
;;;; Conversation state and history management

(in-package :hemis.llm)

;;; ----------------------------------------------------------------------------
;;; Conversation Structure
;;; ----------------------------------------------------------------------------

(defstruct (conversation (:constructor %make-conversation))
  "Manages conversation state and message history."
  (id (generate-conversation-id) :type string)
  (messages '() :type list)                ; List of message objects
  (system-prompt "" :type string)          ; System prompt for this conversation
  (max-messages 50 :type integer)          ; Max messages to keep
  (max-tokens 4000 :type integer)          ; Token budget
  (metadata nil :type list))               ; Additional metadata as plist

(defun generate-conversation-id ()
  "Generate a unique conversation ID."
  (format nil "conv-~A-~A"
          (get-universal-time)
          (random 1000000)))

(defun make-conversation (&key (system-prompt *hemis-system-prompt*)
                               (max-messages 50)
                               (max-tokens 4000)
                               (metadata nil))
  "Create a new conversation."
  (%make-conversation :system-prompt system-prompt
                      :max-messages max-messages
                      :max-tokens max-tokens
                      :metadata metadata))

;;; ----------------------------------------------------------------------------
;;; Message Management
;;; ----------------------------------------------------------------------------

(defun add-message (conversation role content &optional tool-calls tool-call-id)
  "Add a message to the conversation.
   ROLE: 'user', 'assistant', 'system', or 'tool'
   CONTENT: Message content
   TOOL-CALLS: Optional list of tool calls (for assistant messages)
   TOOL-CALL-ID: Optional tool call ID (for tool messages)"
  (let ((message
          (cond
            (tool-calls
             (list (cons "role" role)
                   (cons "content" content)
                   (cons "tool_calls" tool-calls)))
            (tool-call-id
             (list (cons "role" role)
                   (cons "tool_call_id" tool-call-id)
                   (cons "content" content)))
            (t
             (list (cons "role" role)
                   (cons "content" content))))))

    ;; Add to messages list (most recent at end)
    (setf (conversation-messages conversation)
          (append (conversation-messages conversation)
                  (list message)))

    ;; Trim if exceeded max messages
    (trim-conversation-messages conversation)

    message))

(defun add-user-message (conversation content)
  "Add a user message to the conversation."
  (add-message conversation "user" content))

(defun add-assistant-message (conversation content &optional tool-calls)
  "Add an assistant message to the conversation."
  (add-message conversation "assistant" content tool-calls))

(defun add-tool-result (conversation tool-call-id result)
  "Add a tool result message to the conversation."
  (add-message conversation "tool" result nil tool-call-id))

;;; ----------------------------------------------------------------------------
;;; Message Retrieval
;;; ----------------------------------------------------------------------------

(defun get-messages (conversation &key (include-system t))
  "Get all messages from the conversation.
   If INCLUDE-SYSTEM is T, prepend system prompt."
  (let ((messages (conversation-messages conversation)))
    (if (and include-system (conversation-system-prompt conversation))
        (cons (make-system-message (conversation-system-prompt conversation))
              messages)
        messages)))

(defun get-last-message (conversation)
  "Get the most recent message."
  (car (last (conversation-messages conversation))))

(defun get-last-n-messages (conversation n &key (include-system nil))
  "Get the last N messages."
  (let* ((messages (conversation-messages conversation))
         (len (length messages))
         (start (max 0 (- len n)))
         (last-n (subseq messages start)))
    (if (and include-system (conversation-system-prompt conversation))
        (cons (make-system-message (conversation-system-prompt conversation))
              last-n)
        last-n)))

;;; ----------------------------------------------------------------------------
;;; Conversation Trimming
;;; ----------------------------------------------------------------------------

(defun trim-conversation-messages (conversation)
  "Trim conversation to stay within max-messages limit.
   Keeps most recent messages, preserves system prompt."
  (let* ((messages (conversation-messages conversation))
         (max-msgs (conversation-max-messages conversation))
         (msg-count (length messages)))

    (when (> msg-count max-msgs)
      (let ((trim-count (- msg-count max-msgs)))
        (setf (conversation-messages conversation)
              (nthcdr trim-count messages))
        (format t "Trimmed ~A old messages from conversation~%" trim-count)))))

(defun trim-conversation-by-tokens (conversation)
  "Trim conversation to stay within token budget.
   More sophisticated than message count - considers actual token usage."
  (let ((max-tokens (conversation-max-tokens conversation))
        (messages (conversation-messages conversation))
        (total-tokens 0)
        (kept-messages '()))

    ;; Count tokens from most recent to oldest
    (dolist (msg (reverse messages))
      (let* ((content (cdr (assoc "content" msg :test #'string=)))
             (msg-tokens (estimate-token-count (or content ""))))
        (when (< (+ total-tokens msg-tokens) max-tokens)
          (incf total-tokens msg-tokens)
          (push msg kept-messages))))

    ;; Update messages (they're already in correct order from reverse + push)
    (setf (conversation-messages conversation) kept-messages)

    (format t "Conversation using ~A/~A tokens~%" total-tokens max-tokens)
    total-tokens))

;;; ----------------------------------------------------------------------------
;;; Token Counting
;;; ----------------------------------------------------------------------------

(defun conversation-token-count (conversation &key (include-system t))
  "Estimate total tokens in the conversation."
  (let ((messages (get-messages conversation :include-system include-system))
        (total 0))
    (dolist (msg messages)
      (let ((content (cdr (assoc "content" msg :test #'string=))))
        (when content
          (incf total (estimate-token-count content)))))
    total))

;;; ----------------------------------------------------------------------------
;;; Conversation Clearing
;;; ----------------------------------------------------------------------------

(defun clear-conversation (conversation &key (keep-system-prompt t))
  "Clear all messages from the conversation.
   If KEEP-SYSTEM-PROMPT is T, preserve the system prompt."
  (setf (conversation-messages conversation) '())
  (unless keep-system-prompt
    (setf (conversation-system-prompt conversation) ""))
  (format t "Conversation cleared~%"))

;;; ----------------------------------------------------------------------------
;;; Conversation Persistence (Placeholders)
;;; ----------------------------------------------------------------------------

(defun save-conversation (conversation file-path)
  "Save conversation to a file.
   TODO: Implement JSON serialization when jonathan available."
  (with-open-file (stream file-path
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (format stream "~S"
            (list :id (conversation-id conversation)
                  :system-prompt (conversation-system-prompt conversation)
                  :messages (conversation-messages conversation)
                  :metadata (conversation-metadata conversation))))
  (format t "Conversation saved to ~A~%" file-path))

(defun load-conversation (file-path)
  "Load conversation from a file.
   TODO: Implement JSON deserialization when jonathan available."
  (with-open-file (stream file-path :direction :input)
    (let ((data (read stream)))
      (let ((conv (make-conversation
                   :system-prompt (getf data :system-prompt)
                   :metadata (getf data :metadata))))
        (setf (conversation-id conv) (getf data :id))
        (setf (conversation-messages conv) (getf data :messages))
        (format t "Conversation loaded from ~A~%" file-path)
        conv))))

;;; ----------------------------------------------------------------------------
;;; Conversation Helpers
;;; ----------------------------------------------------------------------------

(defmacro with-conversation ((var &rest conv-args) &body body)
  "Macro to create a conversation for a scope.
   Automatically manages conversation lifecycle."
  `(let ((,var (make-conversation ,@conv-args)))
     ,@body))

(defun conversation-summary (conversation)
  "Get a summary of the conversation state."
  (list :id (conversation-id conversation)
        :message-count (length (conversation-messages conversation))
        :token-count (conversation-token-count conversation)
        :max-messages (conversation-max-messages conversation)
        :max-tokens (conversation-max-tokens conversation)))

;;; ----------------------------------------------------------------------------
;;; Multi-Turn Conversation Flow
;;; ----------------------------------------------------------------------------

(defun run-conversation-turn (client conversation user-input &key tools)
  "Execute one turn of a conversation.
   1. Add user message
   2. Get LLM response
   3. Handle any tool calls
   4. Return final response

   Returns the assistant's response content."
  ;; Add user input to conversation
  (add-user-message conversation user-input)

  ;; Get messages for API call
  (let ((messages (get-messages conversation :include-system t)))

    ;; Call LLM
    (let ((response (chat-completion client messages :tools tools)))

      ;; Extract response components
      (let ((content (extract-content response))
            (tool-calls (extract-tool-calls response)))

        ;; Add assistant response to conversation
        (add-assistant-message conversation content tool-calls)

        ;; Handle tool calls if any
        (when tool-calls
          (dolist (tool-call tool-calls)
            (let* ((parsed (parse-tool-call tool-call))
                   (result (execute-tool-call parsed))
                   (tool-id (getf parsed :id)))
              ;; Add tool result to conversation
              (add-tool-result conversation tool-id result)))

          ;; Get another response from LLM after tool execution
          (let ((follow-up-messages (get-messages conversation :include-system t)))
            (let ((follow-up-response (chat-completion client follow-up-messages :tools tools)))
              (let ((follow-up-content (extract-content follow-up-response)))
                ;; Add follow-up to conversation
                (add-assistant-message conversation follow-up-content)
                ;; Return the follow-up content
                follow-up-content))))

        ;; If no tool calls, return the original content
        (or content "")))))
