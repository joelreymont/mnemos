;;;; app.lisp
;;;; Application lifecycle management for Lauri

(in-package :lauri)

;;; Application structure
(defstruct app
  nsapp             ; NSApplication instance
  windows           ; List of windows
  name              ; Application name
  ready             ; Ready flag
  delegate)         ; Application delegate

(defvar *app-delegate-class* nil)

(cffi:defcallback app-should-terminate-after-last-window :int
    ((self id) (cmd sel) (application id))
  "Return 0 (NO) so the app stays alive if the last window closes."
  (declare (ignore self cmd application))
  0)

(cffi:defcallback app-should-terminate :int
    ((self id) (cmd sel) (application id))
  "Return 0 (NSTerminateCancel) to veto termination requests."
  (declare (ignore self cmd application))
  0)

(defun create-app-delegate ()
  "Create an NSApplication delegate that prevents auto-quit."
  (unless *app-delegate-class*
    (let ((superclass (objc-class "NSObject"))
          (class-name "LauriAppDelegate"))
      (let ((new-class (objc-allocate-class-pair superclass class-name 0)))
        (when (cffi:null-pointer-p new-class)
          (error 'lauri-error :message "Failed to allocate LauriAppDelegate"))
        (unless (class-add-method new-class (objc-sel "applicationShouldTerminateAfterLastWindowClosed:")
                                  (cffi:callback app-should-terminate-after-last-window)
                                  "B@:@")
          (error 'lauri-error :message "Failed to add terminate-after-last-window method"))
        (unless (class-add-method new-class (objc-sel "applicationShouldTerminate:")
                                  (cffi:callback app-should-terminate)
                                  "B@:@")
          (error 'lauri-error :message "Failed to add applicationShouldTerminate method"))
        (objc-register-class-pair new-class)
        (setf *app-delegate-class* new-class))))
  (let ((delegate (@ *app-delegate-class* :alloc)))
    (@ delegate :init)))

;;; Application lifecycle hooks
(defun on-ready (function)
  "Register a function to be called when the app is ready"
  (push function *ready-hooks*))

(defun on-close (function)
  "Register a function to be called when the app is closing"
  (push function *close-hooks*))

;;; Create and configure application
(defun create-app (&key (name "Lauri App")
                       window-title
                       (width 1200)
                       (height 800)
                       (url "about:blank")
                       (enable-dev-tools t))
  "Create a Lauri application
   This initializes the NSApplication and creates the main window
   Returns the app structure"
  (log-info "========================================")
  (log-info "Creating Lauri application: ~A" name)
  (log-info "========================================")

  (with-autorelease-pool
    (let* ((nsapp (ns-application-shared-application))
           (delegate (create-app-delegate))
           (app (make-app :nsapp nsapp
                         :windows nil
                         :name name
                         :ready nil
                         :delegate delegate)))

      ;; Set application as *app* global
      (setf *app* app)

      ;; Set activation policy to regular app (shows in dock)
      (ns-application-set-activation-policy nsapp 0)
      ;; Attach delegate to prevent auto-quit
      (@ nsapp "setDelegate:" delegate)

      ;; Create main window
      (let ((window (create-window :title (or window-title name)
                                  :width width
                                  :height height
                                  :url url
                                  :enable-dev-tools enable-dev-tools)))

        ;; Add to app windows list
        (push window (app-windows app))

        ;; Set activation policy FIRST
        (ns-application-set-activation-policy nsapp 0)

        ;; Mark app as launched
        (@ nsapp :finishLaunching)

        ;; Unhide and activate
        (ns-application-unhide nsapp (cffi:null-pointer))
        (ns-application-activate-ignoring-other-apps nsapp t)

        ;; Show the window
        (show-window window)

        ;; Process initial events to make window appear
        (dotimes (i 20)
          (let ((event (ns-application-next-event-matching-mask
                        nsapp
                        #xFFFFFFFF  ; NSEventMaskAny
                        (cffi:null-pointer)  ; no wait
                        (cffi:null-pointer)  ; default mode
                        t)))  ; dequeue
            (unless (cffi:null-pointer-p event)
              (ns-application-send-event nsapp event))))

        ;; Force final activation
        (ns-application-activate-ignoring-other-apps nsapp t)

        (log-info "Application created with window activated and events processed")
        app))))

;;; Run the application event loop
(defun run-app (&optional (app *app*))
  "Run the application event loop
   This blocks until the application quits"
  (unless app
    (error 'lauri-error :message "No application created. Call create-app first."))

  (log-info "Starting application event loop")

  (with-autorelease-pool
    ;; Ensure activation policy is regular and app becomes active
    (ns-application-set-activation-policy (app-nsapp app) 0)
    (ns-application-activate-ignoring-other-apps (app-nsapp app) t)

    ;; Mark as ready and run ready hooks
    (setf (app-ready app) t)
    (dolist (hook *ready-hooks*)
      (handler-case
          (funcall hook)
        (error (e)
          (log-error "Error in ready hook: ~A" e))))

    (log-info "Application ready")
    (log-info "Press Cmd+Q to quit")

    ;; Process pending events to let window appear
    (log-info "Processing pending events to display window")
    (dotimes (i 10)
      (let ((event (ns-application-next-event-matching-mask
                    (app-nsapp app)
                    #xFFFFFFFF  ; NSEventMaskAny
                    (cffi:null-pointer)  ; no wait
                    (cffi:null-pointer)  ; default mode
                    t)))  ; dequeue
        (unless (cffi:null-pointer-p event)
          (ns-application-send-event (app-nsapp app) event))))

    ;; Force window update
    (ns-application-update-windows (app-nsapp app))

    ;; Use NSRunningApplication for stronger activation
    (log-info "Activating application to foreground")
    (let ((running-app (ns-running-application-current-application)))
      (ns-running-application-activate-with-options running-app 1))

    (log-info "Attempting to start NSApplication run loop")
    ;; Run the event loop
    ;; This blocks until user quits or exits immediately (CLI launch)
    (ns-application-run (app-nsapp app))

    (log-warn "Application event loop ended")))

;;; Quit the application
(defun quit-app (&optional (app *app*))
  "Quit the application"
  (when app
    (format t "[Lauri] Quitting application~%")

    ;; Run close hooks
    (dolist (hook *close-hooks*)
      (handler-case
          (funcall hook)
        (error (e)
          (format t "[Lauri] Error in close hook: ~A~%" e))))

    ;; Close all windows
    (dolist (window (app-windows app))
      (close-window window))

    ;; Terminate the application
    (ns-application-terminate (app-nsapp app))))

;;; Utility functions
(defun app-ready-p (&optional (app *app*))
  "Check if application is ready"
  (and app (app-ready app)))

(defun get-window (&optional (index 0) (app *app*))
  "Get a window by index (default: main window)"
  (when (and app (app-windows app))
    (nth index (app-windows app))))

(defun get-main-window (&optional (app *app*))
  "Get the main window (first window)"
  (get-window 0 app))

;;; High-level convenience API
(defmacro with-lauri-app ((app-name &key window-title width height url enable-dev-tools)
                          &body handlers-and-run)
  "Convenience macro for creating and running a Lauri app
   Example:
   (with-lauri-app (\"MyApp\" :window-title \"My Window\" :url \"index.html\")
     (register-handler \"ping\" (lambda (args) \"pong\"))
     (run-app))"
  `(progn
     (create-app :name ,app-name
                ,@(when window-title `(:window-title ,window-title))
                ,@(when width `(:width ,width))
                ,@(when height `(:height ,height))
                ,@(when url `(:url ,url))
                ,@(when enable-dev-tools `(:enable-dev-tools ,enable-dev-tools)))
     ,@handlers-and-run))

;;; Thread-safe operations
(defmacro on-main-thread (&body body)
  "Execute body on the main thread
   macOS UI operations must run on the main thread"
  `(bt:make-thread (lambda () ,@body)
                   :name "lauri-main-thread"))

;;; Initialize Lauri framework
(defun initialize-lauri ()
  "Initialize the Lauri framework
   This should be called once at application start"
  (format t "[Lauri] Initializing Lauri framework~%")
  (format t "[Lauri] Version: 0.1.0~%")
  (format t "[Lauri] Platform: ~A ~A~%"
          (software-type)
          (software-version))

  ;; Clear global state
  (setf *app* nil
        *handlers* (make-hash-table :test 'equal)
        *ready-hooks* nil
        *close-hooks* nil
        *pending-js-calls* (make-hash-table :test 'equal)
        *message-id-counter* 0)

  (format t "[Lauri] Initialization complete~%")
  t)

;;; Auto-initialize when loading
(eval-when (:load-toplevel :execute)
  (initialize-lauri))
