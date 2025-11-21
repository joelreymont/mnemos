;;;; foundation.lisp
;;;; Foundation framework bindings (NSString, NSBundle, NSURL, etc.)

(in-package :lauri)

;;; NSBundle - for accessing app resources
(defun ns-bundle-main ()
  "Get the main application bundle"
  (@ (objc-class "NSBundle") :mainBundle))

(defun ns-bundle-resource-path (bundle)
  "Get the resource path of a bundle"
  (nsstring-to-lisp-string (@ bundle :resourcePath)))

(defun ns-bundle-path (bundle)
  "Get the path of a bundle"
  (nsstring-to-lisp-string (@ bundle :bundlePath)))

;;; NSURL - for file and web URLs
(defun ns-url-from-string (url-string)
  "Create NSURL from string"
  (@ (objc-class "NSURL")
     :URLWithString:
     (lisp-string-to-nsstring url-string)))

(defun ns-url-file-url-with-path (path)
  "Create file:// NSURL from path"
  (@ (objc-class "NSURL")
     :fileURLWithPath:
     (lisp-string-to-nsstring path)))

;;; NSString utilities
(defun nsstring= (ns1 ns2)
  "Compare two NSStrings for equality"
  (not (cffi:null-pointer-p (@ ns1 :isEqualToString: ns2))))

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

(defun make-ns-rect (x y width height)
  "Create an NSRect structure"
  (cffi:with-foreign-object (rect '(:struct ns-rect))
    (cffi:with-foreign-slots ((origin size) rect (:struct ns-rect))
      (cffi:with-foreign-slots ((x y) origin (:struct ns-point))
        (setf x (coerce x 'double-float)
              y (coerce y 'double-float)))
      (cffi:with-foreign-slots ((width height) size (:struct ns-size))
        (setf width (coerce width 'double-float)
              height (coerce height 'double-float))))
    rect))

;;; NSNotificationCenter - for observing events
(defun ns-notification-center-default ()
  "Get the default notification center"
  (@ (objc-class "NSNotificationCenter") :defaultCenter))

(defun ns-notification-center-add-observer (center observer selector name object)
  "Add an observer for a notification"
  (@ center
     :addObserver:observer
     :selector:selector
     :name:name
     :object:object))

;;; FileManager - for file operations
(defun ns-file-manager-default ()
  "Get the default file manager"
  (@ (objc-class "NSFileManager") :defaultManager))

(defun file-exists-p (path)
  "Check if a file exists"
  (let ((file-manager (ns-file-manager-default))
        (ns-path (lisp-string-to-nsstring path)))
    (not (zerop (@ file-manager :fileExistsAtPath: ns-path)))))
