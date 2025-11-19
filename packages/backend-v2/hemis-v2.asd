(defsystem "hemis-v2"
  :description "Hemis v2: Second brain for code with notes linked to AST elements"
  :version "0.1.0"
  :author "Joel Reymont <18791+joelreymont@users.noreply.github.com>"
  :license "TBD"
  :depends-on (#:cl-sqlite
               #:jonathan
               #:local-time
               #:alexandria
               #:trivial-types
               #:cl-ppcre
               #:hunchentoot
               #:cl-who
               #:bordeaux-threads
               #:ironclad)
  :serial t
  :components ((:module "src"
                :serial t
                :components
                ((:module "core"
                  :serial t
                  :components
                  ((:file "errors")
                   (:file "retry")
                   (:file "validation")
                   (:file "rate-limit")))
                 (:module "cache"
                  :serial t
                  :components
                  ((:file "lru")
                   (:file "manager")))
                 (:module "config"
                  :serial t
                  :components
                  ((:file "manager")))
                 (:module "logging"
                  :serial t
                  :components
                  ((:file "logger")))
                 (:module "dev"
                  :serial t
                  :components
                  ((:file "hot-reload")
                   (:file "api-docs")
                   (:file "doc-generator")))
                 (:module "backup"
                  :serial t
                  :components
                  ((:file "manager")
                   (:file "restore" :depends-on ("manager"))))
                 (:module "monitoring"
                  :serial t
                  :components
                  ((:file "telemetry")))
                 (:module "plugins"
                  :serial t
                  :components
                  ((:file "package")
                   (:file "manager")
                   (:file "loader")
                   (:file "api")))
                 (:module "search"
                  :serial t
                  :components
                  ((:file "advanced")))
                 (:module "profiling"
                  :serial t
                  :components
                  ((:file "profiler")))
                 (:module "websocket"
                  :serial t
                  :components
                  ((:file "server")
                   (:file "handler" :depends-on ("server"))
                   (:file "server-impl" :depends-on ("server" "handler"))
                   (:file "events" :depends-on ("server" "handler"))))
                 (:module "notes"
                  :serial t
                  :components
                  ((:file "package")
                   (:file "database")
                   (:file "storage")
                   (:file "linking")
                   (:file "search")))
                 (:module "ast"
                  :serial t
                  :components
                  ((:file "package")
                   (:file "parser")
                   (:file "tree-sitter")
                   (:file "tracking")
                   (:file "attachment")))
                 (:module "tags"
                  :serial t
                  :components
                  ((:file "package")
                   (:file "hierarchy")
                   (:file "queries")))
                 (:module "api"
                  :serial t
                  :components
                  ((:file "package")
                   (:file "notes-api")
                   (:file "ast-api")
                   (:file "tags-api")
                   (:file "search-api")
                   (:file "plugins-api")
                   (:file "backup-api")
                   (:file "server")
                   (:file "http-server"))))))
  :in-order-to ((test-op (test-op "hemis-v2/tests"))))

(defsystem "hemis-v2/tests"
  :description "Test suite for Hemis v2"
  :depends-on (#:hemis-v2
               #:fiveam)
  :serial t
  :components ((:module "tests"
                :serial t
                :components
                ((:file "package")
                 (:file "test-database")
                 (:file "test-notes")
                 (:file "test-linking")
                 (:file "test-tags")
                 (:file "test-search")
                 (:file "test-ast"))))
  :perform (test-op (o c) (symbol-call :hemis-v2/tests :run-all-tests)))

(defsystem "hemis-v2/integration-tests"
  :description "Integration tests for Hemis v2 API"
  :depends-on (#:hemis-v2
               #:fiveam
               #:drakma
               #:flexi-streams)
  :serial t
  :components ((:module "tests/integration"
                :components
                ((:file "api-tests"))))
  :perform (test-op (o c) (symbol-call :hemis-v2/integration-tests :run-all-integration-tests)))

(defsystem "hemis-v2/benchmarks"
  :description "Performance benchmarks for Hemis v2"
  :depends-on (#:hemis-v2)
  :serial t
  :components ((:module "tests/benchmarks"
                :components
                ((:file "benchmarks"))))
  :perform (test-op (o c) (symbol-call :hemis-v2/benchmarks :run-all-benchmarks)))
