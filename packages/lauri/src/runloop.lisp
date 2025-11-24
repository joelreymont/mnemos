;;;; runloop.lisp
;;;; Helper to keep NSApplication alive in GUI contexts

(in-package :lauri)

(defun keep-alive-loop ()
  "Run a simple keep-alive loop to prevent premature exit."
  (loop (sleep 1)))
