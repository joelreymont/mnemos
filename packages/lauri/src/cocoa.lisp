;;;; cocoa.lisp
;;;; Cocoa (AppKit) framework bindings for NSApplication, NSWindow, etc.

(in-package :lauri)

;;; NSApplication - the main application object
(defun ns-application-shared-application ()
  "Get the shared NSApplication instance"
  (@ (objc-class "NSApplication") :sharedApplication))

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
  (@ (objc-class "NSWindow") :alloc))

(defun ns-window-init-with-content-rect (window rect style-mask backing defer)
  "Initialize an NSWindow with frame and style
   Parameters:
   - rect: NSRect structure (pointer)
   - style-mask: combination of style flags
   - backing: backing store type (2 = buffered)
   - defer: whether to defer window creation"
  ;; Pass struct by pointer
  (objc-msg-send-4 window (objc-sel "initWithContentRect:styleMask:backing:defer:")
                   :pointer rect :unsigned-long style-mask
                   :unsigned-long backing :int (lisp-bool-to-objc defer) id))

(defun ns-window-set-title (window title)
  "Set the window title"
  (@ window "setTitle:" (lisp-string-to-nsstring title)))

(defun ns-window-make-key-and-order-front (window sender)
  "Make the window key and bring to front"
  (@ window "makeKeyAndOrderFront:" sender))

(defun ns-window-center (window)
  "Center the window on screen"
  (@ window :center))

(defun ns-window-set-content-view (window view)
  "Set the content view of the window"
  (@ window "setContentView:" view))

(defun ns-window-content-view (window)
  "Get the content view of the window"
  (@ window :contentView))

(defun ns-window-close (window)
  "Close the window"
  (@ window :close))

(defun ns-window-is-visible (window)
  "Check if window is visible"
  (not (zerop (objc-msg-send-0 window (objc-sel "isVisible") :int))))

(defun ns-window-set-min-size (window width-val height-val)
  "Set the minimum window size"
  (cffi:with-foreign-object (size '(:struct ns-size))
    (cffi:with-foreign-slots ((width height) size (:struct ns-size))
      (setf width (coerce width-val 'double-float)
            height (coerce height-val 'double-float)))
    (objc-msg-send-1 window (objc-sel "setMinSize:") :pointer size :void)))

(defun ns-window-set-max-size (window width-val height-val)
  "Set the maximum window size"
  (cffi:with-foreign-object (size '(:struct ns-size))
    (cffi:with-foreign-slots ((width height) size (:struct ns-size))
      (setf width (coerce width-val 'double-float)
            height (coerce height-val 'double-float)))
    (objc-msg-send-1 window (objc-sel "setMaxSize:") :pointer size :void)))

;;; NSView - base view class
(defun ns-view-alloc ()
  "Allocate a new NSView"
  (@ (objc-class "NSView") :alloc))

(defun ns-view-init-with-frame (view frame)
  "Initialize a view with frame"
  (objc-msg-send-1 view (objc-sel "initWithFrame:") :pointer frame id))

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
  (let* ((screen (@ (objc-class "NSScreen") :mainScreen))
         (frame (@ screen :frame)))
    ;; frame is an NSRect, extract height
    ;; This is simplified - in real code we'd properly access the struct
    1080.0)) ; Default for now, should be extracted from frame
