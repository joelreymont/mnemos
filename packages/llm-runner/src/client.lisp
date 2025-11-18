;;;; client.lisp
;;;; HTTP client for LLM API (Ollama, llama-server, etc.)

(in-package :hemis.llm)

;;; ----------------------------------------------------------------------------
;;; Error Conditions
;;; ----------------------------------------------------------------------------

(define-condition llm-error (error)
  ((message :initarg :message :reader llm-error-message))
  (:report (lambda (condition stream)
             (format stream "LLM Error: ~A" (llm-error-message condition)))))

(define-condition llm-connection-error (llm-error)
  ()
  (:report (lambda (condition stream)
             (format stream "LLM Connection Error: ~A" (llm-error-message condition)))))

(define-condition llm-timeout-error (llm-error)
  ()
  (:report (lambda (condition stream)
             (format stream "LLM Timeout Error: ~A" (llm-error-message condition)))))

(define-condition llm-response-error (llm-error)
  ((status-code :initarg :status-code :reader llm-error-status-code))
  (:report (lambda (condition stream)
             (format stream "LLM Response Error (~A): ~A"
                     (llm-error-status-code condition)
                     (llm-error-message condition)))))

;;; ----------------------------------------------------------------------------
;;; Client Structure
;;; ----------------------------------------------------------------------------

(defstruct (llm-client (:constructor %make-llm-client))
  "LLM client configuration."
  (base-url "http://localhost:11434" :type string)  ; Ollama default
  (model "qwen2.5-coder:7b" :type string)           ; Default model
  (timeout 60 :type integer)                         ; Timeout in seconds
  (api-key nil :type (or null string)))              ; Optional API key

(defun make-llm-client (&key (base-url "http://localhost:11434")
                             (model "qwen2.5-coder:7b")
                             (timeout 60)
                             (api-key nil))
  "Create a new LLM client instance."
  (%make-llm-client :base-url base-url
                    :model model
                    :timeout timeout
                    :api-key api-key))

;;; ----------------------------------------------------------------------------
;;; HTTP Request Helpers (Placeholders)
;;; ----------------------------------------------------------------------------

(defun http-post (url data &key headers timeout)
  "Send HTTP POST request.
   TODO: Replace with dexador:post when available."
  (declare (ignore headers timeout))
  ;; Placeholder implementation
  (format nil "POST ~A with data: ~S" url data))

(defun http-post-streaming (url data callback &key headers timeout)
  "Send HTTP POST request with streaming response.
   TODO: Replace with dexador:post with :want-stream t when available."
  (declare (ignore headers timeout))
  ;; Placeholder implementation
  (format nil "Streaming POST ~A with data: ~S, callback: ~A" url data callback))

;;; ----------------------------------------------------------------------------
;;; JSON Helpers (Placeholders)
;;; ----------------------------------------------------------------------------

(defun encode-json (object)
  "Encode object as JSON string.
   TODO: Replace with jonathan:to-json when available."
  ;; Placeholder - just use format for now
  (format nil "~S" object))

(defun decode-json (string)
  "Decode JSON string to object.
   TODO: Replace with jonathan:parse when available."
  ;; Placeholder - just read s-expression for now
  (handler-case
      (read-from-string string)
    (error (e)
      (error 'llm-response-error
             :message (format nil "Failed to parse JSON: ~A" e)
             :status-code 0))))

;;; ----------------------------------------------------------------------------
;;; Chat Completion API
;;; ----------------------------------------------------------------------------

(defun build-completion-request (client messages &key tools temperature max-tokens stream)
  "Build a chat completion request payload."
  (let ((request (list (cons "model" (llm-client-model client))
                       (cons "messages" messages))))
    (when temperature
      (push (cons "temperature" temperature) request))
    (when max-tokens
      (push (cons "max_tokens" max-tokens) request))
    (when stream
      (push (cons "stream" t) request))
    (when tools
      (push (cons "tools" tools) request))
    request))

(defun chat-completion (client messages &key tools temperature max-tokens)
  "Send a chat completion request and return the response.

   MESSAGES should be a list of message objects:
   ((\"role\" . \"user\") (\"content\" . \"Hello\"))

   TOOLS is an optional list of tool schemas.
   TEMPERATURE controls randomness (0.0-1.0).
   MAX-TOKENS limits the response length."
  (let* ((url (format nil "~A/v1/chat/completions" (llm-client-base-url client)))
         (request (build-completion-request client messages
                                            :tools tools
                                            :temperature temperature
                                            :max-tokens max-tokens))
         (json-request (encode-json request))
         (headers (when (llm-client-api-key client)
                    (list (cons "Authorization"
                                (format nil "Bearer ~A" (llm-client-api-key client))))))
         (timeout (* (llm-client-timeout client) 1000))) ; Convert to milliseconds

    (handler-case
        (let ((response (http-post url json-request
                                   :headers headers
                                   :timeout timeout)))
          (parse-completion-response response))
      (error (e)
        (error 'llm-connection-error
               :message (format nil "Failed to connect to LLM: ~A" e))))))

(defun chat-completion-streaming (client messages callback &key tools temperature max-tokens)
  "Send a streaming chat completion request.

   CALLBACK is called for each chunk: (lambda (chunk) ...)
   where CHUNK is the parsed JSON chunk from the stream."
  (let* ((url (format nil "~A/v1/chat/completions" (llm-client-base-url client)))
         (request (build-completion-request client messages
                                            :tools tools
                                            :temperature temperature
                                            :max-tokens max-tokens
                                            :stream t))
         (json-request (encode-json request))
         (headers (when (llm-client-api-key client)
                    (list (cons "Authorization"
                                (format nil "Bearer ~A" (llm-client-api-key client))))))
         (timeout (* (llm-client-timeout client) 1000)))

    (handler-case
        (http-post-streaming url json-request callback
                             :headers headers
                             :timeout timeout)
      (error (e)
        (error 'llm-connection-error
               :message (format nil "Failed to connect to LLM: ~A" e))))))

;;; ----------------------------------------------------------------------------
;;; Response Parsing
;;; ----------------------------------------------------------------------------

(defun parse-completion-response (response-string)
  "Parse a chat completion response.
   Returns an alist with:
   - content: The text response
   - tool-calls: List of tool calls (if any)
   - finish-reason: Why generation stopped"
  (let* ((response (decode-json response-string))
         (choices (cdr (assoc "choices" response :test #'string=))))
    (when (and choices (> (length choices) 0))
      (let* ((choice (elt choices 0))
             (message (cdr (assoc "message" choice :test #'string=)))
             (content (cdr (assoc "content" message :test #'string=)))
             (tool-calls (cdr (assoc "tool_calls" message :test #'string=)))
             (finish-reason (cdr (assoc "finish_reason" choice :test #'string=))))
        (list (cons "content" content)
              (cons "tool_calls" tool-calls)
              (cons "finish_reason" finish-reason))))))

(defun extract-content (parsed-response)
  "Extract just the content text from a parsed response."
  (cdr (assoc "content" parsed-response :test #'string=)))

(defun extract-tool-calls (parsed-response)
  "Extract tool calls from a parsed response."
  (cdr (assoc "tool_calls" parsed-response :test #'string=)))

;;; ----------------------------------------------------------------------------
;;; Health Check
;;; ----------------------------------------------------------------------------

(defun check-llm-health (client)
  "Check if the LLM server is accessible.
   Returns T if healthy, NIL otherwise."
  (handler-case
      (let ((url (format nil "~A/v1/models" (llm-client-base-url client))))
        ;; Try to list models as a health check
        (http-post url "{}" :timeout 5000)
        t)
    (error ()
      nil)))
