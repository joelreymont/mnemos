;;;; cocoa.lisp
;;;; Cocoa (AppKit) framework bindings for NSApplication, NSWindow, etc.

(in-package :lauri)

;;; Load required frameworks
(cffi:define-foreign-library applicationservices
  (t (:framework "ApplicationServices")))

;; Load Foundation first, then AppKit
(cffi:define-foreign-library foundation
  (t (:framework "Foundation")))

(cffi:define-foreign-library appkit
  (t (:framework "AppKit")))

(cffi:use-foreign-library applicationservices)
(cffi:use-foreign-library foundation)
(cffi:use-foreign-library appkit)

(format t "[Lauri] Loaded frameworks: ApplicationServices, Foundation, AppKit~%")

;;; CoreGraphics Session (CGS) private APIs for window server connection
(cffi:defcfun ("CGSMainConnectionID" cgs-main-connection-id) :uint32)

(cffi:defcfun ("CGSSetConnectionProperty" cgs-set-connection-property) :int
  (connection :uint32)
  (key :pointer)
  (value :pointer))

(defun establish-cgs-connection ()
  "Explicitly establish CoreGraphics window server connection"
  (let ((conn-id (cgs-main-connection-id)))
    (format t "[Lauri] CGS Main Connection ID: ~A~%" conn-id)
    (if (zerop conn-id)
        (format t "[Lauri] WARNING: No CGS connection established!~%")
        (format t "[Lauri] CGS connection established successfully~%"))
    conn-id))

;;; Process transformation for CLI-launched apps
(cffi:defcfun ("GetCurrentProcess" get-current-process) :int
  (psn :pointer))

(cffi:defcfun ("TransformProcessType" transform-process-type) :int
  (psn :pointer)
  (type :uint32))

(defun transform-to-foreground-application ()
  "Transform process to foreground application (required for CLI launch)"
  (cffi:with-foreign-objects ((psn :uint64))
    ;; ProcessSerialNumber is a simple 64-bit value on modern macOS
    (let ((result1 (get-current-process psn)))
      (format t "[Lauri] GetCurrentProcess result: ~A~%" result1)
      ;; kProcessTransformToForegroundApplication = 1
      (let ((result2 (transform-process-type psn 1)))
        (format t "[Lauri] TransformProcessType result: ~A~%" result2)
        (if (zerop result2)
            (format t "[Lauri] Successfully transformed process to foreground application~%")
            (format t "[Lauri] WARNING: TransformProcessType failed with code: ~A~%" result2))))))

;;; NSApplication - the main application object
(defun ns-application-shared-application ()
  "Get the shared NSApplication instance"
  ;; Use |...| to preserve case in selector name
  (@ (objc-class "NSApplication") :|sharedApplication|))

(defun ns-application-run (app)
  "Run the application event loop"
  (@ app :run))

(defun ns-application-terminate (app)
  "Terminate the application"
  (@ app "terminate:" (cffi:null-pointer)))

(defun ns-application-set-activation-policy (app policy)
  "Set the application activation policy
   Policies: 0 = Regular, 1 = Accessory, 2 = Prohibited"
  (objc-msg-send-1 app (objc-sel "setActivationPolicy:") :int policy :void))

(defun ns-application-activate-ignoring-other-apps (app ignore)
  "Activate the application"
  (objc-msg-send-1 app (objc-sel "activateIgnoringOtherApps:") :int (lisp-bool-to-objc ignore) :void))

;;; NSWindow - window management
(defparameter +ns-window-style-titled+ (ash 1 0))
(defparameter +ns-window-style-closable+ (ash 1 1))
(defparameter +ns-window-style-miniaturizable+ (ash 1 2))
(defparameter +ns-window-style-resizable+ (ash 1 3))

(defun ns-window-alloc ()
  "Allocate a new NSWindow"
  (let ((class (objc-class "NSWindow")))
    (format t "[Lauri] NSWindow class: ~A~%" class)
    (format t "[Lauri] NSWindow class null?: ~A~%" (cffi:null-pointer-p class))
    (let ((result (@ class :alloc)))
      (format t "[Lauri] NSWindow alloc result: ~A~%" result)
      (format t "[Lauri] NSWindow alloc null?: ~A~%" (cffi:null-pointer-p result))
      result)))

(defun ns-window-init-with-content-rect (window rect style-mask backing defer)
  "Initialize an NSWindow with frame and style - ARM64 compatible via C helper"
  (let* ((origin (cffi:foreign-slot-pointer rect '(:struct ns-rect) 'origin))
         (size (cffi:foreign-slot-pointer rect '(:struct ns-rect) 'size))
         (x (cffi:foreign-slot-value origin '(:struct ns-point) 'x))
         (y (cffi:foreign-slot-value origin '(:struct ns-point) 'y))
         (w (cffi:foreign-slot-value size '(:struct ns-size) 'width))
         (h (cffi:foreign-slot-value size '(:struct ns-size) 'height)))
    ;; Mask FP traps - AppKit may trigger FP exceptions during window rendering
    (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
      (%window-init-content-rect window x y w h style-mask backing (if defer 1 0)))))

(defun ns-window-set-title (window title)
  "Set the window title"
  (@ window "setTitle:" (lisp-string-to-nsstring title)))

(defun ns-window-make-key-and-order-front (window sender)
  "Make the window key and bring to front"
  (@ window :|makeKeyAndOrderFront:| sender))

(defun ns-window-center (window)
  "Center the window on screen"
  (@ window :center))

(defun ns-window-set-content-view (window view)
  "Set the content view of the window"
  (@ window :|setContentView:| view))

(defun ns-window-content-view (window)
  "Get the content view of the window"
  (@ window :|contentView|))

(defun ns-window-close (window)
  "Close the window"
  (@ window :close))

(defun ns-window-is-visible (window)
  "Check if window is visible"
  (not (zerop (objc-msg-send-0 window (objc-sel "isVisible") :int))))

(defun ns-window-order-front-regardless (window)
  "Order window to front regardless of other windows"
  (@ window :|orderFrontRegardless|))

(defun ns-window-set-level (window level)
  "Set window level (0=normal, 3=floating, 5=modal)"
  (objc-msg-send-1 window (objc-sel "setLevel:") :long level :void))

(defun ns-window-set-frame (window rect display)
  "Set window frame - ARM64 compatible via C helper"
  (let* ((origin (cffi:foreign-slot-pointer rect '(:struct ns-rect) 'origin))
         (size (cffi:foreign-slot-pointer rect '(:struct ns-rect) 'size))
         (x (cffi:foreign-slot-value origin '(:struct ns-point) 'x))
         (y (cffi:foreign-slot-value origin '(:struct ns-point) 'y))
         (w (cffi:foreign-slot-value size '(:struct ns-size) 'width))
         (h (cffi:foreign-slot-value size '(:struct ns-size) 'height)))
    (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
      (%window-set-frame window x y w h (if display 1 0)))))

(defun ns-window-set-min-size (window width-val height-val)
  "Set the minimum window size - ARM64 compatible via C helper"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (%window-set-min-size window (coerce width-val 'double-float) (coerce height-val 'double-float))))

(defun ns-window-set-max-size (window width-val height-val)
  "Set the maximum window size - ARM64 compatible via C helper"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (%window-set-max-size window (coerce width-val 'double-float) (coerce height-val 'double-float))))

;;; NSView - base view class
(defun ns-view-alloc ()
  "Allocate a new NSView"
  (@ (objc-class "NSView") :alloc))

(defun ns-view-init-with-frame (view frame)
  "Initialize a view with frame - ARM64 compatible via C helper"
  (let* ((origin (cffi:foreign-slot-pointer frame '(:struct ns-rect) 'origin))
         (size (cffi:foreign-slot-pointer frame '(:struct ns-rect) 'size))
         (x (cffi:foreign-slot-value origin '(:struct ns-point) 'x))
         (y (cffi:foreign-slot-value origin '(:struct ns-point) 'y))
         (w (cffi:foreign-slot-value size '(:struct ns-size) 'width))
         (h (cffi:foreign-slot-value size '(:struct ns-size) 'height)))
    (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
      (%view-init-frame view x y w h))))

(defun ns-view-add-subview (view subview)
  "Add a subview to a view"
  (@ view "addSubview:" subview))

;;; Coordinate system helpers
(defun flip-y-coordinate (y screen-height)
  "Flip Y coordinate from bottom-origin to top-origin
   macOS uses bottom-left origin, but we often think in top-left"
  (- screen-height y))

(defun get-screen-height ()
  "Get the height of the main screen"
  (let* ((screen (@ (objc-class "NSScreen") :|mainScreen|))
         (frame (@ screen :frame)))
    ;; frame is an NSRect, extract height
    ;; This is simplified - in real code we'd properly access the struct
    1080.0)) ; Default for now, should be extracted from frame

;;; NSRunningApplication - for proper app activation
(defun ns-running-application-current-application ()
  "Get the current running application"
  (@ (objc-class "NSRunningApplication") :|currentApplication|))

(defun ns-running-application-activate-with-options (app options)
  "Activate the running application with options
   Options: 1 = NSApplicationActivateIgnoringOtherApps"
  (objc-msg-send-1 app (objc-sel "activateWithOptions:") :unsigned-long options :int))

;;; NSEvent - for processing events
(defun ns-event-other-event-with-type (type location modifiers timestamp window-num context subtype data1 data2)
  "Create an event (simplified signature)"
  (declare (ignore type location modifiers timestamp window-num context subtype data1 data2))
  (cffi:null-pointer))

(defun ns-application-next-event-matching-mask (app mask until-date in-mode dequeue)
  "Get the next event matching mask"
  (objc-msg-send-4 app (objc-sel "nextEventMatchingMask:untilDate:inMode:dequeue:")
                   :unsigned-long mask
                   id until-date
                   id in-mode
                   :int (lisp-bool-to-objc dequeue)
                   id))

(defun ns-application-send-event (app event)
  "Send an event to the application"
  (@ app "sendEvent:" event))

(defun ns-application-update-windows (app)
  "Update all windows"
  (@ app :|updateWindows|))

(defun ns-application-set-presentation-options (app options)
  "Set presentation options (4=autoHideDock, 2=autoHideMenuBar, 0=default)"
  (objc-msg-send-1 app (objc-sel "setPresentationOptions:") :unsigned-long options :void))

(defun ns-application-unhide (app sender)
  "Unhide the application"
  (@ app "unhide:" sender))

;;; NSProcessInfo - for setting process name
(defun ns-process-info-process-info ()
  "Get the shared NSProcessInfo instance"
  (@ (objc-class "NSProcessInfo") :|processInfo|))

(defun ns-process-info-set-process-name (process-info name)
  "Set the process name (affects Activity Monitor, but not always menu bar)"
  (@ process-info "setProcessName:" (lisp-string-to-nsstring name)))

(defun set-app-name (name)
  "Set the application name - affects menu bar display.
   This must be called before NSApplication is created."
  (let ((process-info (ns-process-info-process-info)))
    (ns-process-info-set-process-name process-info name)
    (format t "[Lauri] Set process name to: ~A~%" name)))
