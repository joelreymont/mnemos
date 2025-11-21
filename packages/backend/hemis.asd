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
               :alexandria      ; Common utilities
               :sqlite          ; SQLite database
               :cl-ppcre)       ; Regex for parsing
  ;; Note: cl-tree-sitter is optional and loaded dynamically if available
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

     ;; Storage
     (:module "storage"
      :serial t
      :components
      ((:file "package")
       (:file "notes-db")))

     ;; Indexing
     (:module "index"
      :serial t
      :components
      ((:file "package")
       (:file "scanner")
       (:file "symbol-graph")
       (:file "notes")
       (:file "project")))

     ;; Parser module (loaded before server since server depends on it)
     (:module "parser"
      :serial t
      :components
      ((:file "tree-sitter-config")  ; Load this first to configure CFFI paths
       (:file "package")
       (:file "sexp-parser")
       (:file "python-parser")
       (:file "tree-sitter")
       (:file "registry")))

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
       (:file "notes-handlers")
       (:file "files-handlers")
       (:file "ast-handlers")
       (:file "dispatch")
       (:file "server")))

     ;; Git integration
     (:module "git"
      :serial t
      :components
      ((:file "package")
       (:file "git"))))))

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
