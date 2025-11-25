;;;; window.lisp
;;;; Window management for Lauri applications

(in-package :lauri)

;;; Window structure
(defstruct window
  nswindow          ; NSWindow object
  webview           ; WKWebView object
  title             ; Window title
  width             ; Window width
  height            ; Window height
  url               ; Current URL
  message-handler   ; Message handler instance
  delegate)         ; Window delegate instance

;;; Window close handling globals
(defvar *window-delegate-class* nil
  "The Objective-C class for window delegates")

(defvar *nswindow-to-window* (make-hash-table :test 'eql)
  "Map from NSWindow pointer address to Lisp window structure")

(defvar *quit-on-last-window-close* t
  "If true, quit the application when the last window is closed")

(defvar *window-close-hooks* nil
  "List of functions called when a window closes. Each receives the window as argument.")

;;; Window delegate callbacks
(cffi:defcallback window-should-close :int
    ((self id) (cmd sel) (sender id))
  "Called when user tries to close the window. Return 1 to allow, 0 to prevent."
  (declare (ignore self cmd sender))
  ;; Always allow close for now - could add confirmation dialogs later
  1)

(cffi:defcallback window-will-close :void
    ((self id) (cmd sel) (notification id))
  "Called when window is about to close - perform cleanup"
  (declare (ignore self cmd))
  (handler-case
      (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
        ;; Get the NSWindow from the notification
        (let* ((nswindow (@ notification :object))
               (window-ptr (cffi:pointer-address nswindow))
               (window (gethash window-ptr *nswindow-to-window*)))
          (when window
            (format t "[Lauri] Window closing: ~A~%" (window-title window))

            ;; Run window close hooks
            (dolist (hook *window-close-hooks*)
              (handler-case
                  (funcall hook window)
                (error (e)
                  (format t "[Lauri] Error in window close hook: ~A~%" e))))

            ;; Remove from app's window list
            (when *app*
              (setf (app-windows *app*)
                    (remove window (app-windows *app*))))

            ;; Remove from hash table
            (remhash window-ptr *nswindow-to-window*)

            ;; Check if we should quit
            (when (and *quit-on-last-window-close*
                       *app*
                       (null (app-windows *app*)))
              (format t "[Lauri] Last window closed, quitting application~%")
              (quit-app)))))
    (error (e)
      (format t "[Lauri] Error in window-will-close: ~A~%" e))))

(defun create-window-delegate ()
  "Create an NSWindowDelegate that handles window close events"
  (unless *window-delegate-class*
    (let ((superclass (objc-class "NSObject"))
          (class-name "LauriWindowDelegate"))
      (let ((new-class (objc-allocate-class-pair superclass class-name 0)))
        (when (cffi:null-pointer-p new-class)
          (error 'lauri-error :message "Failed to allocate LauriWindowDelegate"))

        ;; Add windowShouldClose: method
        (unless (class-add-method new-class
                                  (objc-sel "windowShouldClose:")
                                  (cffi:callback window-should-close)
                                  "B@:@")
          (error 'lauri-error :message "Failed to add windowShouldClose: method"))

        ;; Add windowWillClose: method
        (unless (class-add-method new-class
                                  (objc-sel "windowWillClose:")
                                  (cffi:callback window-will-close)
                                  "v@:@")
          (error 'lauri-error :message "Failed to add windowWillClose: method"))

        (objc-register-class-pair new-class)
        (setf *window-delegate-class* new-class))))

  ;; Create and return delegate instance
  (let ((delegate (@ *window-delegate-class* :alloc)))
    (@ delegate :init)))

;;; Hook registration
(defun on-window-close (function)
  "Register a function to be called when any window closes.
   The function receives the window structure as its argument."
  (push function *window-close-hooks*))

(defun create-window (&key (title "Lauri App")
                          (width 1200)
                          (height 800)
                          (url "about:blank")
                          (min-width 800)
                          (min-height 600)
                          (center t)
                          (enable-dev-tools t)
                          (app-script nil))
  "Create a new window with a webview
   Returns a window structure
   :app-script - optional JavaScript to inject at document start (before page loads)"
  (with-autorelease-pool
    ;; Mask FP traps for ALL Cocoa calls - AppKit triggers FP exceptions during normal operation
    (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
      (format t "[Lauri] Creating window: ~A (~Dx~D)~%" title width height)

      ;; Create the window frame
      (let* ((frame (make-ns-rect 0 0 width height))
             (style-mask (logior +ns-window-style-titled+
                                +ns-window-style-closable+
                                +ns-window-style-miniaturizable+
                                +ns-window-style-resizable+))
             (nswindow (ns-window-alloc)))

        (unwind-protect
            (progn
              (format t "[Lauri] Before init: nswindow=~A frame=~A style-mask=~A~%"
                      nswindow frame style-mask)
              (format t "[Lauri] Frame pointer null?: ~A~%" (cffi:null-pointer-p frame))
              (format t "[Lauri] NSWindow alloc pointer null?: ~A~%" (cffi:null-pointer-p nswindow))
              ;; Initialize the window (returns the initialized window)
              (setf nswindow (ns-window-init-with-content-rect nswindow frame style-mask 2 nil))
              (format t "[Lauri] After init: window pointer: ~A~%" nswindow)
              (format t "[Lauri] After init: window null?: ~A~%" (cffi:null-pointer-p nswindow))
              (ns-window-set-title nswindow title)

              ;; Set minimum size
              (ns-window-set-min-size nswindow min-width min-height)

              ;; Center if requested
              (when center
                (ns-window-center nswindow))

              ;; Create webview with bridge script already configured
              ;; IMPORTANT: Bridge script must be added to configuration BEFORE webview init
              (when app-script
                (format t "[Lauri] Will inject app-specific script with bridge~%"))
              (let* ((webview-frame (make-ns-rect 0 0 width height))
                     (webview (unwind-protect
                                  (create-webview webview-frame
                                                  :enable-dev-tools enable-dev-tools
                                                  :bridge-name "lauri"
                                                  :app-script app-script)
                                (when webview-frame
                                  (cffi:foreign-free webview-frame)))))

                ;; Configure message handler for bridge communication
                (let* ((config (@ webview :configuration))
                       (controller (wk-webview-configuration-user-content-controller config)))

                  ;; Create message handler instance
                  (let ((message-handler (create-message-handler-instance nil)))  ; Window will be set below

                    ;; Register the message handler for 'lauri' messages using C helper
                    ;; This ensures proper NSString handling
                    (%add-script-message-handler controller message-handler "lauri")

                    ;; Add webview to window
                    (ns-window-set-content-view nswindow webview)

                    ;; Create window delegate for close handling
                    (let ((delegate (create-window-delegate)))
                      ;; Set delegate on the NSWindow
                      (@ nswindow "setDelegate:" delegate)

                      ;; Create window structure
                      (let ((window (make-window :nswindow nswindow
                                                :webview webview
                                                :title title
                                                :width width
                                                :height height
                                                :url url
                                                :message-handler message-handler
                                                :delegate delegate)))

                        ;; Register in hash table for callback lookup
                        (setf (gethash (cffi:pointer-address nswindow) *nswindow-to-window*)
                              window)

                        ;; Update message handler's window reference
                        ;; The hash table in bridge.lisp uses message handler address -> window
                        (setf (gethash (cffi:pointer-address message-handler) *message-handler-windows*)
                              window)

                        ;; Load the URL
                        (window-load-url window url)

                        (format t "[Lauri] Window created with delegate~%")
                        window))))))
          (when frame
            (cffi:foreign-free frame)))))))

(defun show-window (window)
  "Show and activate a window"
  ;; Mask FP traps for ALL Cocoa calls
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((nswindow (window-nswindow window)))
      (format t "[Lauri] show-window called for window ~A~%" nswindow)
      (format t "[Lauri] Window is null?: ~A~%" (cffi:null-pointer-p nswindow))

      ;; Try floating level first to force above everything
      (ns-window-set-level nswindow 3)
      (format t "[Lauri] Set window level to floating (3)~%")

      ;; Make key and order front
      (ns-window-make-key-and-order-front nswindow (cffi:null-pointer))
      (format t "[Lauri] Called makeKeyAndOrderFront~%")

      ;; Order front regardless of other windows
      (ns-window-order-front-regardless nswindow)
      (format t "[Lauri] Called orderFrontRegardless~%")

      ;; Force display
      (@ nswindow :display)
      (format t "[Lauri] Called display~%")

      ;; Back to normal level
      (ns-window-set-level nswindow 0)
      (format t "[Lauri] Set window level back to normal (0)~%")

      ;; Check if visible
      (let ((visible (ns-window-is-visible nswindow)))
        (format t "[Lauri] Window is-visible check: ~A~%" visible))

      (format t "[Lauri] Window shown and ordered front~%"))))

(defun close-window (window)
  "Close a window"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (ns-window-close (window-nswindow window)))
  (format t "[Lauri] Window closed~%"))

(defun set-window-title (window title)
  "Set the title of a window"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (ns-window-set-title (window-nswindow window) title))
  (setf (window-title window) title))

(defun set-window-size (window width height)
  "Set the size of a window - ARM64 compatible via C helper"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (%window-set-content-size (window-nswindow window)
                              (coerce width 'double-float)
                              (coerce height 'double-float)))
  (setf (window-width window) width
        (window-height window) height))

(defun window-load-url (window url)
  "Load a URL in the window's webview
   url can be:
   - http:// or https:// URL
   - file:// URL
   - about:blank for empty page"
  (format t "[Lauri] ========================================~%")
  (format t "[Lauri] Loading URL: ~A~%" url)
  (format t "[Lauri] URL length: ~A~%" (length url))
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (let ((webview (window-webview window)))
      (format t "[Lauri] Webview: ~A~%" webview)
      (format t "[Lauri] Webview null?: ~A~%" (cffi:null-pointer-p webview))
      (cond
        ;; HTTP/HTTPS URLs
        ((or (search "http://" url)
             (search "https://" url))
         (format t "[Lauri] Detected HTTP/HTTPS URL~%")
         (let ((nsurl (ns-url-from-string url)))
           (format t "[Lauri] NSURL: ~A~%" nsurl)
           (wk-webview-load-url webview nsurl)))

        ;; File URLs
        ((search "file://" url)
         (format t "[Lauri] Detected file:// URL~%")
         (let* ((path (subseq url 7))  ; Remove "file://"
                ;; Resolve to absolute path if possible
                (abs-path (if (probe-file path)
                              (namestring (truename path))
                              path))
                (dir-path (directory-namestring abs-path))
                (file-url (ns-url-file-url-with-path abs-path))
                (dir-url (ns-url-file-url-with-path dir-path)))
           (format t "[Lauri] File path: ~A~%" path)
           (format t "[Lauri] Absolute path: ~A~%" abs-path)
           (format t "[Lauri] Directory path: ~A~%" dir-path)
           (format t "[Lauri] File URL: ~A~%" file-url)
           (format t "[Lauri] Dir URL: ~A~%" dir-url)
           (format t "[Lauri] File exists: ~A~%" (probe-file abs-path))
           (wk-webview-load-file-url webview file-url dir-url)
           (format t "[Lauri] loadFileURL called~%")))

        ;; About:blank or HTML content
        ((string= url "about:blank")
         (format t "[Lauri] Detected about:blank~%")
         (wk-webview-load-html-string webview "<html><body></body></html>"
                                      (cffi:null-pointer)))

        ;; Default: treat as local file path
        (t
         (format t "[Lauri] Treating as local file path~%")
         (let* ((file-url (ns-url-file-url-with-path url))
                (dir-url (ns-url-file-url-with-path
                          (directory-namestring url))))
           (wk-webview-load-file-url webview file-url dir-url))))))
  (format t "[Lauri] URL loading initiated~%")
  (format t "[Lauri] ========================================~%")
  (setf (window-url window) url))

(defun window-reload (window)
  "Reload the current page in the window"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (wk-webview-reload (window-webview window))))

(defun window-visible-p (window)
  "Check if window is visible"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (ns-window-is-visible (window-nswindow window))))

(defun window-eval-js (window javascript)
  "Evaluate JavaScript in the window's webview"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (eval-js window javascript)))

(defun window-call-js (window function-name &rest args)
  "Call a JavaScript function in the window"
  (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
    (call-js window function-name args)))
