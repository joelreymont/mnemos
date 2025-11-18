;;;; Quick Demo of Hemis Statistics Module
;;;;
;;;; This script demonstrates the project statistics capabilities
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
    (format t "You may need to run: sbcl --eval \"(ql:quickload '(:hunchentoot :jonathan :alexandria))\"~%~%")
    (sb-ext:exit :code 1)))

(format t "✓ Hemis system loaded~%~%")

(in-package #:hemis.stats)

(format t "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
(format t "Hemis Project Statistics Demo~%")
(format t "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

(format t "~%Analyzing Hemis backend codebase...~%")

(let ((stats (analyze-project "packages/backend")))
  (format t "~%Analysis complete!~%")
  (format-stats-report stats)

  (format t "~%Statistics module demonstration completed successfully!~%~%"))

(sb-ext:exit :code 0)
