;;;; foundation.lisp
;;;; Foundation framework bindings (NSString, NSBundle, NSURL, etc.)

(in-package :lauri)

;;; NSBundle - for accessing app resources
(defun ns-bundle-main ()
  "Get the main application bundle"
  (@ (objc-class "NSBundle") :|mainBundle|))

(defun ns-bundle-resource-path (bundle)
  "Get the resource path of a bundle"
  (nsstring-to-lisp-string (@ bundle :|resourcePath|)))

(defun ns-bundle-path (bundle)
  "Get the path of a bundle"
  (nsstring-to-lisp-string (@ bundle :|bundlePath|)))

;;; NSURL - for file and web URLs
(defun ns-url-from-string (url-string)
  "Create NSURL from string"
  (@ (objc-class "NSURL")
     "URLWithString:"
     (lisp-string-to-nsstring url-string)))

(defun ns-url-file-url-with-path (path)
  "Create file:// NSURL from path"
  (@ (objc-class "NSURL")
     "fileURLWithPath:"
     (lisp-string-to-nsstring path)))

;;; NSString utilities
(defun nsstring= (ns1 ns2)
  "Compare two NSStrings for equality"
  (not (cffi:null-pointer-p (@ ns1 "isEqualToString:" ns2))))

;;; NSRect, NSPoint, NSSize structures
(cffi:defcstruct ns-point
  (x :double)
  (y :double))

(cffi:defcstruct ns-size
  (width :double)
  (height :double))

(cffi:defcstruct ns-rect
  (origin (:struct ns-point))
  (size (:struct ns-size)))

(defun make-ns-rect (x-val y-val width-val height-val)
  "Create an NSRect structure"
  (let ((rect (cffi:foreign-alloc '(:struct ns-rect))))
    (let ((origin (cffi:foreign-slot-pointer rect '(:struct ns-rect) 'origin))
          (size (cffi:foreign-slot-pointer rect '(:struct ns-rect) 'size)))
      (cffi:with-foreign-slots ((x y) origin (:struct ns-point))
        (setf x (coerce x-val 'double-float)
              y (coerce y-val 'double-float)))
      (cffi:with-foreign-slots ((width height) size (:struct ns-size))
        (setf width (coerce width-val 'double-float)
              height (coerce height-val 'double-float))))
    rect))

;;; NSNotificationCenter - for observing events
(defun ns-notification-center-default ()
  "Get the default notification center"
  (@ (objc-class "NSNotificationCenter") :|defaultCenter|))

(defun ns-notification-center-add-observer (center observer selector name object)
  "Add an observer for a notification"
  ;; This would require objc-msg-send-4 with proper types
  ;; For now, this is a placeholder - rarely used in basic apps
  (declare (ignore center observer selector name object))
  (error "ns-notification-center-add-observer not yet implemented"))

;;; FileManager - for file operations
(defun ns-file-manager-default ()
  "Get the default file manager"
  (@ (objc-class "NSFileManager") :|defaultManager|))

(defun file-exists-p (path)
  "Check if a file exists"
  (let ((file-manager (ns-file-manager-default))
        (ns-path (lisp-string-to-nsstring path)))
    ;; fileExistsAtPath: returns BOOL (0/1), treat as :int
    (not (zerop (objc-msg-send-1 file-manager (objc-sel "fileExistsAtPath:") id ns-path :int)))))
