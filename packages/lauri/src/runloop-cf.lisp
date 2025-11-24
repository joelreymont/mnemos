;;;; runloop-cf.lisp
;;;; CFRunLoop fallback to keep the app alive if NSApplication returns immediately

(in-package :lauri)

;; Load CoreFoundation framework
(cffi:define-foreign-library corefoundation
  (t (:framework "CoreFoundation")))

(cffi:use-foreign-library corefoundation)

;; CFRunLoop bindings
(cffi:defcfun ("CFRunLoopGetCurrent" cf-run-loop-get-current) :pointer)
(cffi:defcfun ("CFRunLoopRun" cf-run-loop-run) :void)
(cffi:defcfun ("CFRunLoopAddTimer" cf-run-loop-add-timer) :void
  (rl :pointer)
  (timer :pointer)
  (mode :pointer))

;; CFAbsoluteTime functions
(cffi:defcfun ("CFAbsoluteTimeGetCurrent" cf-absolute-time-get-current) :double)

;; CFRunLoopTimer creation
(cffi:defcfun ("CFRunLoopTimerCreate" cf-run-loop-timer-create) :pointer
  (allocator :pointer)
  (fire-date :double)
  (interval :double)
  (flags :unsigned-long)
  (order :long)
  (callback :pointer)
  (context :pointer))

;; Timer callback that processes NSApplication events
(cffi:defcallback cf-timer-callback :void ((timer :pointer) (info :pointer))
  (declare (ignore timer info))
  ;; Process pending events to keep window responsive
  (handler-case
      (when *app*
        (let ((nsapp (app-nsapp *app*)))
          (loop
            (let ((event (ns-application-next-event-matching-mask
                          nsapp
                          #xFFFFFFFF  ; NSEventMaskAny
                          (cffi:null-pointer)  ; don't wait
                          (cffi:null-pointer)  ; default mode
                          t)))  ; dequeue
              (if (cffi:null-pointer-p event)
                  (return)
                  (ns-application-send-event nsapp event))))))
    (error (e)
      (format t "[Lauri] Error in timer callback: ~A~%" e))))

;; kCFRunLoopDefaultMode constant
(cffi:defcfun ("CFStringCreateWithCString" cf-string-create-with-cstring) :pointer
  (allocator :pointer)
  (cstr :string)
  (encoding :uint32))

(defun cf-run-loop-default-mode ()
  "Get the kCFRunLoopDefaultMode constant"
  (cf-string-create-with-cstring (cffi:null-pointer) "kCFRunLoopDefaultMode" 0))

(defun run-cf-run-loop ()
  "Enter CFRunLoopRun with a timer source to keep the process alive if NSApplication exits immediately."
  (log-warn "NSApplication run loop ended; entering CFRunLoopRun fallback")

  ;; Add a timer to the current run loop to keep it alive and process events
  (let* ((current-loop (cf-run-loop-get-current))
         (current-time (cf-absolute-time-get-current))
         (timer (cf-run-loop-timer-create
                 (cffi:null-pointer)   ; allocator
                 (+ current-time 0.1d0) ; fire in 0.1 seconds
                 0.016d0                ; repeat every ~16ms (60fps)
                 0                      ; flags
                 0                      ; order
                 (cffi:callback cf-timer-callback)  ; callback
                 (cffi:null-pointer)))  ; context
         (default-mode (cf-run-loop-default-mode)))

    (log-info "Adding CFRunLoop timer source (16ms interval for event processing)")
    (cf-run-loop-add-timer current-loop timer default-mode)

    ;; Now run the loop - it should stay alive with the timer and process events
    (cf-run-loop-run)))
