;;;; llm-runner.asd
;;;; ASDF system definition for LLM Runner

(defsystem "llm-runner"
  :description "LLM integration for Hemis - HTTP client, prompts, and tool integration"
  :version "0.1.0"
  :author "Hemis Team"
  :license "MIT"

  :depends-on (:dexador      ; HTTP client (placeholder for now)
               :jonathan     ; JSON encoding/decoding (placeholder)
               :uiop)        ; File and process utilities

  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "package")       ; Package definition
     (:file "client")        ; HTTP client for LLM API
     (:file "prompts")       ; Prompt templates and context
     (:file "tools")         ; Tool schema generation
     (:file "supervisor")    ; Process management
     (:file "conversation")) ; Conversation state
    ))

  :in-order-to ((test-op (test-op "llm-runner/tests"))))

(defsystem "llm-runner/tests"
  :description "Tests for LLM Runner"
  :depends-on (:llm-runner)
  :components
  ((:file "test-llm-runner"))
  :perform (test-op (o c)
                    (uiop:symbol-call :llm-runner-tests :run-tests)))
