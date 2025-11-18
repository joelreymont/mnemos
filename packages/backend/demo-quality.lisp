;;;; Quick Demo of Hemis Code Quality Reports Module
;;;;
;;;; This script demonstrates quality analysis capabilities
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

(in-package #:hemis.quality)

(format t "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
(format t "Hemis Code Quality Analysis Demo~%")
(format t "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

(format t "~%Analyzing code quality in Hemis backend...~%~%")

;; Perform quality analysis
(let ((report (analyze-code-quality "packages/backend")))
  (format t "Quality analysis complete!~%")

  ;; Generate full report
  (format-quality-report report)

  (format t "~%Code quality analysis demonstration completed successfully!~%~%"))

(sb-ext:exit :code 0)
