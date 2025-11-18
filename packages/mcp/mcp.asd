;;;; mcp.asd
;;;; ASDF system definition for the Hemis MCP server

(defsystem "mcp"
  :description "MCP (Model Context Protocol) server for Hemis - enables AI-driven development"
  :author "Hemis Project"
  :license "TBD"
  :version "0.1.0"
  :depends-on (:jonathan    ; Fast JSON library
               :slynk)      ; REPL server for SLY/SLIME
  :components ((:file "mcp-server"))
  :in-order-to ((test-op (test-op "mcp/tests"))))

(defsystem "mcp/tests"
  :description "Tests for the MCP server"
  :author "Hemis Project"
  :license "TBD"
  :depends-on (:mcp)
  :components ((:file "mcp-test-client"))
  :perform (test-op (o c)
             (format t "~%Running MCP tests...~%")
             (funcall (intern "TEST-ALL-TOOLS" "MCP-TEST-CLIENT"))))
