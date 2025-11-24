;;;; runloop.lisp
;;;; Helper to keep NSApplication alive in GUI contexts

(in-package :lauri)

(defun keep-alive-loop ()
  "Run a simple keep-alive loop to prevent premature exit."
  (log-warn "Keep-alive loop active (waiting for GUI run loop)")
  (loop
    (sleep 5)
    (log-info "Keep-alive heartbeat")))
