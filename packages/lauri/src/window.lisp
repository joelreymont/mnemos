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
  message-handler)  ; Message handler instance

(defun create-window (&key (title "Lauri App")
                          (width 1200)
                          (height 800)
                          (url "about:blank")
                          (min-width 800)
                          (min-height 600)
                          (center t)
                          (enable-dev-tools t))
  "Create a new window with a webview
   Returns a window structure"
  (with-autorelease-pool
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
             ;; Initialize the window
             (ns-window-init-with-content-rect nswindow frame style-mask 2 nil)
             (ns-window-set-title nswindow title)

             ;; Set minimum size
             (ns-window-set-min-size nswindow min-width min-height)

             ;; Center if requested
             (when center
               (ns-window-center nswindow))

             ;; Create webview
             (let* ((webview-frame (make-ns-rect 0 0 width height))
                    (webview (unwind-protect
                                 (create-webview webview-frame
                                                 :enable-dev-tools enable-dev-tools)
                               (when webview-frame
                                 (cffi:foreign-free webview-frame)))))

               ;; Configure webview for bridge communication
               (let* ((config (@ webview :configuration))
                      (controller (wk-webview-configuration-user-content-controller config)))

                 ;; Create message handler
                 (let ((message-handler (create-message-handler-instance nswindow)))

                   ;; Register the message handler for 'lauri' messages
                   (wk-user-content-controller-add-script-message-handler
                    controller message-handler "lauri")

                   ;; Inject bridge JavaScript
                   (inject-bridge-script webview "lauri")

                   ;; Add webview to window
                   (ns-window-set-content-view nswindow webview)

                   ;; Create window structure
                   (let ((window (make-window :nswindow nswindow
                                             :webview webview
                                             :title title
                                             :width width
                                             :height height
                                             :url url
                                             :message-handler message-handler)))

                     ;; Load the URL
                     (window-load-url window url)

                     (format t "[Lauri] Window created successfully~%")
                     window)))))
        (when frame
          (cffi:foreign-free frame))))))

(defun show-window (window)
  "Show and activate a window"
  (let ((nswindow (window-nswindow window)))
    ;; Make key and order front
    (ns-window-make-key-and-order-front nswindow (cffi:null-pointer))
    ;; Order front regardless of other windows
    (ns-window-order-front-regardless nswindow)
    ;; Set to normal window level
    (ns-window-set-level nswindow 0)
    (format t "[Lauri] Window shown and ordered front~%")))

(defun close-window (window)
  "Close a window"
  (ns-window-close (window-nswindow window))
  (format t "[Lauri] Window closed~%"))

(defun set-window-title (window title)
  "Set the title of a window"
  (ns-window-set-title (window-nswindow window) title)
  (setf (window-title window) title))

(defun set-window-size (window width height)
  "Set the size of a window"
  (let ((frame (make-ns-rect 0 0 width height)))
    (unwind-protect
         (progn
           (objc-msg-send-2 (window-nswindow window) (objc-sel "setFrame:display:")
                            :pointer frame :int 1 :void)
           (setf (window-width window) width
                 (window-height window) height))
      (when frame
        (cffi:foreign-free frame)))))

(defun window-load-url (window url)
  "Load a URL in the window's webview
   url can be:
   - http:// or https:// URL
   - file:// URL
   - about:blank for empty page"
  (format t "[Lauri] Loading URL: ~A~%" url)
  (let ((webview (window-webview window)))
    (cond
      ;; HTTP/HTTPS URLs
      ((or (search "http://" url)
           (search "https://" url))
       (let ((nsurl (ns-url-from-string url)))
         (wk-webview-load-url webview nsurl)))

      ;; File URLs
      ((search "file://" url)
       (let* ((path (subseq url 7))  ; Remove "file://"
              (file-url (ns-url-file-url-with-path path))
              (dir-url (ns-url-file-url-with-path
                        (directory-namestring path))))
         (wk-webview-load-file-url webview file-url dir-url)))

      ;; About:blank or HTML content
      ((string= url "about:blank")
       (wk-webview-load-html-string webview "<html><body></body></html>"
                                    (cffi:null-pointer)))

      ;; Default: treat as local file path
      (t
       (let* ((file-url (ns-url-file-url-with-path url))
              (dir-url (ns-url-file-url-with-path
                        (directory-namestring url))))
         (wk-webview-load-file-url webview file-url dir-url)))))
  (setf (window-url window) url))

(defun window-reload (window)
  "Reload the current page in the window"
  (wk-webview-reload (window-webview window)))

(defun window-visible-p (window)
  "Check if window is visible"
  (ns-window-is-visible (window-nswindow window)))

(defun window-eval-js (window javascript)
  "Evaluate JavaScript in the window's webview"
  (eval-js window javascript))

(defun window-call-js (window function-name &rest args)
  "Call a JavaScript function in the window"
  (call-js window function-name args))
