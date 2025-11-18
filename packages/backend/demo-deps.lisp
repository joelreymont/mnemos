;;;; Quick Demo of Hemis Dependency Analysis Module
;;;;
;;;; This script demonstrates the dependency graph analysis capabilities
;;;; by analyzing the Hemis backend codebase itself.

(require :asdf)

;; Load Quicklisp if available
(let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp"
                                       (user-homedir-pathname))))
  (when (probe-file quicklisp-init)
    (load quicklisp-init)
    (format t "✓ Quicklisp loaded~%")))

(push (truename "packages/backend/") asdf:*central-registry*)

(format t "~%Loading Hemis system...~%")
(handler-case
    (asdf:load-system :hemis :verbose nil)
  (error (e)
    (format t "~%ERROR: Failed to load hemis system: ~A~%" e)
    (format t "~%Please ensure all dependencies are installed.~%")
    (sb-ext:exit :code 1)))

(format t "✓ Hemis system loaded~%~%")

(in-package #:hemis.deps)

(format t "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
(format t "Hemis Dependency Analysis Demo~%")
(format t "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

(format t "~%Analyzing dependencies in Hemis backend...~%~%")

;; Build and analyze dependency graph
(let ((graph (build-dependency-graph "packages/backend")))
  (format t "Dependency graph built successfully!~%")

  ;; Generate full report
  (format-dependency-report graph)

  ;; Export to DOT format
  (format t "~%Exporting to DOT format for Graphviz visualization...~%")
  (with-open-file (stream "hemis-dependencies.dot"
                         :direction :output
                         :if-exists :supersede
                         :if-does-not-exist :create)
    (export-to-dot graph stream))
  (format t "✓ Written to: hemis-dependencies.dot~%")
  (format t "  View with: dot -Tpng hemis-dependencies.dot -o hemis-dependencies.png~%")

  (format t "~%Dependency analysis demonstration completed successfully!~%~%"))

(sb-ext:exit :code 0)
