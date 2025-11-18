;;;; router.asd
;;;; ASDF system definition for Hemis Router

(defsystem "router"
  :description "Command router and workflow engine for Hemis"
  :version "0.1.0"
  :author "Hemis Team"
  :license "MIT"

  :depends-on (:uiop)        ; File and process utilities

  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "package")         ; Package definition
     (:file "parser")          ; Command parsing
     (:file "workflow")        ; Workflow engine
     (:file "context")         ; Context management
     (:file "orchestrator"))   ; Main orchestration
    ))

  :in-order-to ((test-op (test-op "router/tests"))))

(defsystem "router/tests"
  :description "Tests for Hemis Router"
  :depends-on (:router)
  :components
  ((:file "test-router"))
  :perform (test-op (o c)
                    (uiop:symbol-call :router-tests :run-tests)))
