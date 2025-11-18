;;;; hemis.asd
;;;; ASDF system definition for Hemis backend

(defsystem "hemis"
  :description "Hemis - A second brain for your codebase"
  :author "Hemis Project"
  :license "TBD"
  :version "0.1.0"
  :depends-on (:hunchentoot    ; HTTP server
               :jonathan        ; Fast JSON library
               :uiop            ; Utilities (part of ASDF)
               :alexandria)     ; Common utilities
  :serial t
  :components
  (;; Package definitions
   (:module "src"
    :serial t
    :components
    (;; Core utilities
     (:module "core"
      :serial t
      :components
      ((:file "package")
       (:file "types")
       (:file "utils")
       (:file "errors")
       (:file "logging")
       (:file "monitoring")
       (:file "recovery")
       (:file "performance")
       (:file "security")))

     ;; Configuration
     (:module "config"
      :serial t
      :components
      ((:file "package")
       (:file "loader")
       (:file "paths")
       (:file "validation")
       (:file "environment")))

     ;; Indexing
     (:module "index"
      :serial t
      :components
      ((:file "package")
       (:file "scanner")
       (:file "symbol-graph")
       (:file "notes")
       (:file "project")))

     ;; Tools (for MCP and LLM)
     (:module "tools"
      :serial t
      :components
      ((:file "package")
       (:file "registry")
       (:file "code-tools")
       (:file "index-tools")))

     ;; JSON-RPC Server
     (:module "server"
      :serial t
      :components
      ((:file "package")
       (:file "handlers")
       (:file "dispatch")
       (:file "server")))

     ;; Parser module
     (:module "parser"
      :serial t
      :components
      ((:file "package")
       (:file "languages")
       (:file "sexp-parser")
       (:file "python-parser")
       (:file "typescript-parser")
       (:file "go-parser")
       (:file "rust-parser")
       (:file "java-parser")
       (:file "tree-sitter")
       (:file "registry")))

     ;; Git integration
     (:module "git"
      :serial t
      :components
      ((:file "package")
       (:file "git")))

     ;; Statistics and analytics
     (:module "stats"
      :serial t
      :components
      ((:file "package")
       (:file "project-stats")))

     ;; Dependency analysis
     (:module "deps"
      :serial t
      :components
      ((:file "package")
       (:file "dependency-graph")))

     ;; Complexity metrics
     (:module "complexity"
      :serial t
      :components
      ((:file "package")
       (:file "complexity-metrics")))

     ;; Code quality reports
     (:module "quality"
      :serial t
      :components
      ((:file "package")
       (:file "quality-reports")))

     ;; Workspace management
     (:module "workspace"
      :serial t
      :components
      ((:file "package")
       (:file "workspace")))

     ;; Plugin system
     (:module "plugins"
      :serial t
      :components
      ((:file "package")
       (:file "plugin-system")))

     ;; Vector embeddings
     (:module "embeddings"
      :serial t
      :components
      ((:file "package")
       (:file "embeddings")))

     ;; Dashboard API
     (:module "api"
      :serial t
      :components
      ((:file "dashboard-api"))))))

  :in-order-to ((test-op (test-op "hemis/tests"))))

(defsystem "hemis/tests"
  :description "Tests for Hemis backend"
  :author "Hemis Project"
  :license "TBD"
  :depends-on (:hemis
               :fiveam)    ; Test framework
  :components
  ((:module "tests"
    :serial t
    :components
    ((:file "package")
     (:file "core-tests")
     (:file "config-tests")
     (:file "index-tests")
     (:file "server-tests"))))
  :perform (test-op (o c)
             (symbol-call :fiveam '#:run! :hemis-tests)))
