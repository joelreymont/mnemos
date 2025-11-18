;;;; package.lisp
;;;; Package definition for hemis.router

(defpackage :hemis.router
  (:use :cl)
  (:import-from :uiop)

  (:export
   ;; Command parsing
   #:parse-command
   #:command-intent
   #:command-params
   #:detect-intent

   ;; Workflow engine
   #:workflow
   #:make-workflow
   #:workflow-step
   #:make-step
   #:execute-workflow
   #:workflow-templates

   ;; Context management
   #:command-context
   #:make-context
   #:update-context
   #:get-context-value
   #:gather-llm-context

   ;; Orchestrator
   #:handle-command
   #:route-command
   #:execute-simple-tool
   #:execute-llm-query
   #:execute-workflow-command

   ;; Error conditions
   #:router-error
   #:command-parse-error
   #:workflow-execution-error))
