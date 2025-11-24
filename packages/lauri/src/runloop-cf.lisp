;;;; runloop-cf.lisp
;;;; CFRunLoop fallback to keep the app alive if NSApplication returns immediately

(in-package :lauri)

;; CFRunLoopRun is available via CoreFoundation
(cffi:defcfun ("CFRunLoopRun" cf-run-loop-run) :void)

(defun run-cf-run-loop ()
  "Enter CFRunLoopRun to keep the process alive if NSApplication exits immediately."
  (log-warn "NSApplication run loop ended; entering CFRunLoopRun fallback")
  (cf-run-loop-run))
