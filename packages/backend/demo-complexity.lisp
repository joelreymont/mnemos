;;;; Quick Demo of Hemis Complexity Analysis Module
;;;;
;;;; This script demonstrates complexity analysis capabilities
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

(in-package #:hemis.complexity)

(format t "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
(format t "Hemis Complexity Analysis Demo~%")
(format t "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

(format t "~%Analyzing complexity in Hemis backend...~%~%")

;; Analyze project complexity
(let ((complexities (analyze-project-complexity "packages/backend")))
  (format t "Complexity analysis complete!~%")

  ;; Generate full report
  (format-complexity-report complexities)

  (format t "~%Complexity analysis demonstration completed successfully!~%~%"))

(sb-ext:exit :code 0)
