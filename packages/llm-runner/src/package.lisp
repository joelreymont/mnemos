;;;; package.lisp
;;;; Package definition for hemis.llm

(defpackage :hemis.llm
  (:use :cl)
  (:import-from :uiop
                #:run-program
                #:launch-program
                #:process-alive-p
                #:terminate-process
                #:wait-process)

  (:export
   ;; Client API
   #:llm-client
   #:make-llm-client
   #:client-base-url
   #:client-model
   #:client-timeout

   ;; Chat completion
   #:chat-completion
   #:chat-completion-streaming
   #:parse-completion-response

   ;; Prompt system
   #:prompt-template
   #:make-prompt-template
   #:render-prompt
   #:assemble-context

   ;; System prompts
   #:*hemis-system-prompt*
   #:*code-explanation-prompt*
   #:*symbol-lookup-prompt*

   ;; Tool integration
   #:generate-tool-schema
   #:generate-tool-schemas
   #:parse-tool-call
   #:execute-tool-call

   ;; Process supervision
   #:llm-supervisor
   #:make-llm-supervisor
   #:start-llm-process
   #:stop-llm-process
   #:llm-process-alive-p
   #:check-llm-health

   ;; Conversation management
   #:conversation
   #:make-conversation
   #:add-message
   #:get-messages
   #:clear-conversation
   #:conversation-token-count

   ;; Errors
   #:llm-error
   #:llm-connection-error
   #:llm-timeout-error
   #:llm-response-error))
