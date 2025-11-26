;;;; screenshot.lisp
;;;; macOS screen capture functionality using CoreGraphics APIs
;;;;
;;;; Captures screenshots and saves them as PNG files.
;;;; Used for visual debugging and UI verification.

(in-package :lauri)

;;; Load ImageIO framework for PNG writing
(cffi:define-foreign-library imageio
  (t (:framework "ImageIO")))

(cffi:use-foreign-library imageio)

;;; CoreGraphics types
(cffi:defctype cg-image-ref :pointer)
(cffi:defctype cg-image-destination-ref :pointer)
(cffi:defctype cf-url-ref :pointer)
(cffi:defctype cf-string-ref :pointer)
(cffi:defctype cf-dictionary-ref :pointer)

;;; CGRect structure for screen bounds
(cffi:defcstruct cg-point
  (x :double)
  (y :double))

(cffi:defcstruct cg-size
  (width :double)
  (height :double))

(cffi:defcstruct cg-rect
  (origin (:struct cg-point))
  (size (:struct cg-size)))

;;; CoreGraphics window list constants
(defconstant +kCGWindowListOptionAll+ 0)
(defconstant +kCGWindowListOptionOnScreenOnly+ 1)
(defconstant +kCGWindowListOptionOnScreenAboveWindow+ 2)
(defconstant +kCGWindowListOptionOnScreenBelowWindow+ 4)
(defconstant +kCGWindowListOptionIncludingWindow+ 8)
(defconstant +kCGWindowListExcludeDesktopElements+ 16)

(defconstant +kCGWindowImageDefault+ 0)
(defconstant +kCGWindowImageBoundsIgnoreFraming+ 1)
(defconstant +kCGWindowImageShouldBeOpaque+ 2)
(defconstant +kCGWindowImageOnlyShadows+ 4)
(defconstant +kCGWindowImageBestResolution+ 8)
(defconstant +kCGWindowImageNominalResolution+ 16)

(defconstant +kCGNullWindowID+ 0)

;;; CoreGraphics functions
(cffi:defcfun ("CGMainDisplayID" cg-main-display-id) :uint32)

(cffi:defcfun ("CGDisplayBounds" %cg-display-bounds) :void
  (display :uint32)
  (rect :pointer))

(cffi:defcfun ("CGWindowListCreateImage" %cg-window-list-create-image) cg-image-ref
  (screen-bounds :pointer)  ; CGRect passed by pointer
  (list-option :uint32)
  (window-id :uint32)
  (image-option :uint32))

(cffi:defcfun ("CGImageGetWidth" cg-image-get-width) :unsigned-long
  (image cg-image-ref))

(cffi:defcfun ("CGImageGetHeight" cg-image-get-height) :unsigned-long
  (image cg-image-ref))

(cffi:defcfun ("CGImageRelease" cg-image-release) :void
  (image cg-image-ref))

;;; CoreFoundation URL functions
(cffi:defcfun ("CFURLCreateWithFileSystemPath" cf-url-create-with-file-system-path) cf-url-ref
  (allocator :pointer)
  (file-path cf-string-ref)
  (path-style :int)  ; kCFURLPOSIXPathStyle = 0
  (is-directory :boolean))

(cffi:defcfun ("CFRelease" cf-release) :void
  (cf :pointer))

;;; ImageIO functions for saving PNG
(cffi:defcfun ("CGImageDestinationCreateWithURL" cg-image-destination-create-with-url) cg-image-destination-ref
  (url cf-url-ref)
  (type cf-string-ref)
  (count :unsigned-long)
  (options cf-dictionary-ref))

(cffi:defcfun ("CGImageDestinationAddImage" cg-image-destination-add-image) :void
  (dest cg-image-destination-ref)
  (image cg-image-ref)
  (properties cf-dictionary-ref))

(cffi:defcfun ("CGImageDestinationFinalize" cg-image-destination-finalize) :boolean
  (dest cg-image-destination-ref))

;;; Helper to create CFString
(defun make-cf-string (string)
  "Create a CFString from a Lisp string"
  (cffi:with-foreign-string (c-str string)
    (cffi:foreign-funcall "CFStringCreateWithCString"
                          :pointer (cffi:null-pointer)  ; default allocator
                          :string c-str
                          :uint32 #x08000100  ; kCFStringEncodingUTF8
                          cf-string-ref)))

;;; Screenshot directory management
(defvar *screenshot-base-dir* nil
  "Base directory for screenshots. Set during initialization.")

(defun init-screenshot-dir (base-path)
  "Initialize screenshot directory based on the hemis repo path"
  (let ((dir (merge-pathnames "screenshots/" (pathname base-path))))
    (ensure-directories-exist dir)
    (setf *screenshot-base-dir* dir)
    dir))

(defun get-screenshot-dir ()
  "Get the screenshots directory, creating it if needed"
  (unless *screenshot-base-dir*
    ;; Default to current directory if not initialized
    (setf *screenshot-base-dir*
          (merge-pathnames "screenshots/"
                           (or (uiop:getcwd)
                               (user-homedir-pathname)))))
  (ensure-directories-exist *screenshot-base-dir*)
  *screenshot-base-dir*)

(defun generate-screenshot-filename ()
  "Generate a timestamped screenshot filename"
  (multiple-value-bind (sec min hour day mon year)
      (get-decoded-time)
    (format nil "screenshot-~4,'0D-~2,'0D-~2,'0D-~2,'0D~2,'0D~2,'0D.png"
            year mon day hour min sec)))

(defun default-screenshot-path ()
  "Generate the default path for a new screenshot"
  (merge-pathnames (generate-screenshot-filename) (get-screenshot-dir)))

;;; Main capture functions
(defun capture-screen-image ()
  "Capture the entire screen and return CGImageRef.
   Caller must release the image with cg-image-release."
  (cffi:with-foreign-object (rect '(:struct cg-rect))
    ;; Get main display bounds
    (%cg-display-bounds (cg-main-display-id) rect)
    ;; Capture screen
    (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
      (%cg-window-list-create-image
       rect
       +kCGWindowListOptionOnScreenOnly+
       +kCGNullWindowID+
       +kCGWindowImageDefault+))))

(defun save-cg-image-to-png (image path)
  "Save a CGImageRef to a PNG file at PATH.
   Returns T on success, NIL on failure."
  (let* ((path-str (namestring path))
         (cf-path (make-cf-string path-str))
         (cf-png-type (make-cf-string "public.png"))
         (url (cf-url-create-with-file-system-path
               (cffi:null-pointer) cf-path 0 nil))
         (dest (cg-image-destination-create-with-url
                url cf-png-type 1 (cffi:null-pointer))))
    (unwind-protect
         (progn
           (when (cffi:null-pointer-p dest)
             (return-from save-cg-image-to-png nil))
           (cg-image-destination-add-image dest image (cffi:null-pointer))
           (cg-image-destination-finalize dest))
      ;; Cleanup
      (unless (cffi:null-pointer-p dest)
        (cf-release dest))
      (cf-release url)
      (cf-release cf-png-type)
      (cf-release cf-path))))

(defun capture-screen (&optional output-path)
  "Capture the entire screen and save to PNG.
   OUTPUT-PATH defaults to screenshots/screenshot-TIMESTAMP.png
   Returns plist with :ok, :path, :width, :height on success."
  (let* ((path (or output-path (default-screenshot-path)))
         (image (capture-screen-image)))
    (if (or (null image) (cffi:null-pointer-p image))
        (list :ok nil :error "Failed to capture screen (check Screen Recording permission)")
        (unwind-protect
             (let ((width (cg-image-get-width image))
                   (height (cg-image-get-height image)))
               (ensure-directories-exist path)
               (if (save-cg-image-to-png image path)
                   (list :ok t
                         :path (namestring path)
                         :width width
                         :height height)
                   (list :ok nil :error "Failed to save PNG file")))
          (cg-image-release image)))))

;;; Window-specific capture (for capturing just the Hemis window)
(defun get-window-id (window)
  "Get the CGWindowID for an NSWindow"
  (when window
    (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
      (objc-msg-send-0 (window-nswindow window)
                       (objc-sel "windowNumber")
                       :long))))

(defun capture-window-image (window-id)
  "Capture a specific window by its CGWindowID.
   Returns CGImageRef or NULL. Caller must release."
  (cffi:with-foreign-object (rect '(:struct cg-rect))
    ;; Use null rect to capture just the window bounds
    (setf (cffi:foreign-slot-value
           (cffi:foreign-slot-pointer rect '(:struct cg-rect) 'origin)
           '(:struct cg-point) 'x) 0.0d0)
    (setf (cffi:foreign-slot-value
           (cffi:foreign-slot-pointer rect '(:struct cg-rect) 'origin)
           '(:struct cg-point) 'y) 0.0d0)
    (setf (cffi:foreign-slot-value
           (cffi:foreign-slot-pointer rect '(:struct cg-rect) 'size)
           '(:struct cg-size) 'width) 0.0d0)
    (setf (cffi:foreign-slot-value
           (cffi:foreign-slot-pointer rect '(:struct cg-rect) 'size)
           '(:struct cg-size) 'height) 0.0d0)
    (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
      (%cg-window-list-create-image
       rect  ; null rect = use window bounds
       (logior +kCGWindowListOptionIncludingWindow+
               +kCGWindowListExcludeDesktopElements+)
       window-id
       +kCGWindowImageBoundsIgnoreFraming+))))

;;; NSBitmapImageRep for view capture (doesn't require screen recording permissions)
(cffi:defcfun ("NSBitmapImageRepFromView" %ns-bitmap-image-rep-from-view) :pointer
  (view :pointer))

(cffi:defcfun ("WriteBitmapRepToPNG" %write-bitmap-rep-to-png) :boolean
  (bitmap-rep :pointer)
  (path :string))

(defun capture-view-to-png (view output-path)
  "Capture an NSView to a PNG file using NSBitmapImageRep.
   This method doesn't require screen recording permissions.
   Returns T on success, NIL on failure."
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((bitmap-rep (%ns-bitmap-image-rep-from-view view)))
      (if (or (null bitmap-rep) (cffi:null-pointer-p bitmap-rep))
          nil
          (unwind-protect
               (%write-bitmap-rep-to-png bitmap-rep (namestring output-path))
            (cf-release bitmap-rep))))))

(defun capture-webview (&optional output-path (window nil window-supplied-p))
  "Capture the webview contents directly (doesn't require screen recording).
   OUTPUT-PATH defaults to screenshots/screenshot-TIMESTAMP.png
   WINDOW optionally specifies which window; defaults to (get-main-window).
   Returns plist with :ok, :path on success."
  (let ((window (if window-supplied-p window (get-main-window))))
    (if (null window)
        (list :ok nil :error "No main window available")
        (let* ((path (or output-path (default-screenshot-path)))
               (webview (window-webview window)))
          (if (or (null webview) (cffi:null-pointer-p webview))
              (list :ok nil :error "No webview in window")
              (progn
                (ensure-directories-exist path)
                (if (capture-view-to-png webview path)
                    (list :ok t :path (namestring path) :target "webview")
                    ;; Fall back to window capture
                    (capture-app-window path window))))))))

(defun capture-app-window (&optional output-path (window nil window-supplied-p))
  "Capture the main Hemis application window.
   OUTPUT-PATH defaults to screenshots/screenshot-TIMESTAMP.png
   WINDOW optionally specifies which window to capture; defaults to (get-main-window).
   Returns plist with :ok, :path, :width, :height on success."
  (let ((window (if window-supplied-p window (get-main-window))))
    (if (null window)
        (list :ok nil :error "No main window available")
        (let* ((path (or output-path (default-screenshot-path)))
               (window-id (get-window-id window))
               (image (capture-window-image window-id)))
          (if (or (null image) (cffi:null-pointer-p image))
              ;; Fall back to full screen capture
              (capture-screen path)
              (unwind-protect
                   (let ((width (cg-image-get-width image))
                         (height (cg-image-get-height image)))
                     (ensure-directories-exist path)
                     (if (save-cg-image-to-png image path)
                         (list :ok t
                               :path (namestring path)
                               :width width
                               :height height
                               :target "window")
                         (list :ok nil :error "Failed to save PNG file")))
                (cg-image-release image)))))))
