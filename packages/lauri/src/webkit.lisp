;;;; webkit.lisp
;;;; WebKit framework bindings for WKWebView
;;;;
;;;; WKWebView is the modern macOS webview component used by Safari
;;;; It's lightweight, fast, and fully integrated with the system

(in-package :lauri)

;;; WKWebViewConfiguration - configuration for webview
(defun wk-webview-configuration-alloc ()
  "Allocate a new WKWebViewConfiguration"
  (@ (objc-class "WKWebViewConfiguration") :alloc))

(defun wk-webview-configuration-init (config)
  "Initialize a WKWebViewConfiguration"
  (@ config :init))

(defun wk-webview-configuration-user-content-controller (config)
  "Get the user content controller from configuration"
  (@ config :|userContentController|))

(defun wk-webview-configuration-preferences (config)
  "Get the preferences from configuration"
  (@ config :preferences))

;;; WKPreferences - webview preferences
(defun wk-preferences-set-developer-extras-enabled (prefs enable-p)
  "Enable/disable developer tools (Inspect Element in context menu)"
  (declare (ignore prefs enable-p))
  ;; Disabled for now - causes compile issues
  (format t "[Lauri] Developer tools setup skipped~%"))

;;; WKUserContentController - for injecting JavaScript and handling messages
(defun wk-user-content-controller-add-script-message-handler (controller handler name)
  "Add a message handler that JavaScript can call
   JavaScript can call: window.webkit.messageHandlers.<name>.postMessage(data)"
  (objc-msg-send-2 controller (objc-sel "addScriptMessageHandler:name:")
                   id handler id (lisp-string-to-nsstring name) :void))

(defun wk-user-content-controller-add-user-script (controller script)
  "Add a user script to inject into pages"
  (@ controller "addUserScript:" script))

;;; WKUserScript - JavaScript to inject
(defun wk-user-script-alloc ()
  "Allocate a new WKUserScript"
  (@ (objc-class "WKUserScript") :alloc))

(defun wk-user-script-init (script source injection-time for-main-frame-only)
  "Initialize a user script
   Parameters:
   - source: JavaScript code as string
   - injection-time: 0 = start, 1 = end
   - for-main-frame-only: boolean"
  (objc-msg-send-3 script (objc-sel "initWithSource:injectionTime:forMainFrameOnly:")
                   id (lisp-string-to-nsstring source)
                   :int injection-time
                   :int (lisp-bool-to-objc for-main-frame-only) id))

;;; WKWebView - the main webview component
(defun wk-webview-alloc ()
  "Allocate a new WKWebView"
  (@ (objc-class "WKWebView") :alloc))

(defun wk-webview-init-with-frame (webview frame configuration)
  "Initialize a WKWebView with frame and configuration - ARM64 compatible via C helper"
  (let* ((origin (cffi:foreign-slot-pointer frame '(:struct ns-rect) 'origin))
         (size (cffi:foreign-slot-pointer frame '(:struct ns-rect) 'size))
         (x (cffi:foreign-slot-value origin '(:struct ns-point) 'x))
         (y (cffi:foreign-slot-value origin '(:struct ns-point) 'y))
         (w (cffi:foreign-slot-value size '(:struct ns-size) 'width))
         (h (cffi:foreign-slot-value size '(:struct ns-size) 'height)))
    (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
      (%webview-init-frame webview x y w h configuration))))

(defun wk-webview-load-url (webview url)
  "Load a URL in the webview
   url should be an NSURL object"
  (let ((request (objc-msg-send-1 (objc-class "NSURLRequest") (objc-sel "requestWithURL:")
                                   id url id)))
    (@ webview "loadRequest:" request)))

(defun wk-webview-load-html-string (webview html-string base-url)
  "Load HTML string directly
   Parameters:
   - html-string: HTML content as Lisp string
   - base-url: NSURL for resolving relative URLs (or NULL)"
  (objc-msg-send-2 webview (objc-sel "loadHTMLString:baseURL:")
                   id (lisp-string-to-nsstring html-string)
                   id base-url id))

(defun wk-webview-load-file-url (webview url allowed-url)
  "Load a file:// URL with read access to allowed directory
   Parameters:
   - url: NSURL to the HTML file
   - allowed-url: NSURL to directory that can be read"
  (objc-msg-send-2 webview (objc-sel "loadFileURL:allowingReadAccessToURL:")
                   id url id allowed-url id))

(defun wk-webview-evaluate-javascript (webview javascript completion-handler)
  "Execute JavaScript in the webview
   Parameters:
   - javascript: JavaScript code as string
   - completion-handler: callback function (can be NULL)"
  (objc-msg-send-2 webview (objc-sel "evaluateJavaScript:completionHandler:")
                   id (lisp-string-to-nsstring javascript)
                   :pointer completion-handler :void))

(defun wk-webview-reload (webview)
  "Reload the current page"
  (@ webview :reload))

(defun wk-webview-go-back (webview)
  "Navigate back"
  (@ webview :|goBack|))

(defun wk-webview-go-forward (webview)
  "Navigate forward"
  (@ webview :|goForward|))

(defun wk-webview-can-go-back (webview)
  "Check if can navigate back"
  (not (zerop (objc-msg-send-0 webview (objc-sel "canGoBack") :int))))

(defun wk-webview-can-go-forward (webview)
  "Check if can navigate forward"
  (not (zerop (objc-msg-send-0 webview (objc-sel "canGoForward") :int))))

(defun wk-webview-title (webview)
  "Get the page title"
  (let ((title (@ webview :title)))
    (if (cffi:null-pointer-p title)
        nil
        (nsstring-to-lisp-string title))))

(defun wk-webview-url (webview)
  "Get the current URL"
  (let ((url (objc-msg-send-0 webview (objc-sel "URL") id)))
    (if (cffi:null-pointer-p url)
        nil
        (nsstring-to-lisp-string (@ url "absoluteString")))))

;;; Helper to create a configured webview
(defun create-webview (frame &key (enable-dev-tools nil) (bridge-name nil) (app-script nil))
  "Create a fully configured WKWebView
   Returns the webview instance
   :bridge-name - if provided, injects the Lauri bridge script with this handler name
   :app-script - optional additional JavaScript to inject at document start"
  (let* ((config (wk-webview-configuration-alloc))
         (webview (wk-webview-alloc)))
    ;; Initialize configuration
    (wk-webview-configuration-init config)

    ;; Enable developer tools if requested
    (when enable-dev-tools
      (let ((prefs (wk-webview-configuration-preferences config)))
        (wk-preferences-set-developer-extras-enabled prefs t)))

    ;; IMPORTANT: Add user scripts to configuration BEFORE creating webview
    ;; WKWebViewConfiguration's userContentController must be configured before init
    (when bridge-name
      (let ((controller (wk-webview-configuration-user-content-controller config)))
        ;; Add bridge script to content controller
        (add-bridge-script-to-controller controller bridge-name app-script)))

    ;; Initialize webview with configuration
    (wk-webview-init-with-frame webview frame config)

    webview))

;;; JavaScript injection helpers

(defun make-bridge-script-source (bridge-name &optional app-script)
  "Generate the JavaScript source for the Lauri bridge"
  (format nil "
// Lauri Bridge - Injected by Lauri runtime
(function() {
  window.__LAURI__ = {
    invoke: function(command, args) {
      return new Promise((resolve, reject) => {
        const id = Math.random().toString(36).substring(7);

        // Store promise handlers
        if (!window.__LAURI_PENDING__) {
          window.__LAURI_PENDING__ = {};
        }
        window.__LAURI_PENDING__[id] = { resolve, reject };

        // Send to Lisp backend
        try {
          window.webkit.messageHandlers.~A.postMessage({
            id: id,
            command: command,
            args: args || {}
          });
        } catch (error) {
          reject(error);
          delete window.__LAURI_PENDING__[id];
        }
      });
    },

    // Called from Lisp to resolve promises
    _resolvePromise: function(id, result) {
      if (window.__LAURI_PENDING__ && window.__LAURI_PENDING__[id]) {
        window.__LAURI_PENDING__[id].resolve(result);
        delete window.__LAURI_PENDING__[id];
      }
    },

    // Called from Lisp to reject promises
    _rejectPromise: function(id, error) {
      if (window.__LAURI_PENDING__ && window.__LAURI_PENDING__[id]) {
        window.__LAURI_PENDING__[id].reject(error);
        delete window.__LAURI_PENDING__[id];
      }
    },

    // Send JS evaluation result back to Lisp
    _sendResult: function(callId, result, error) {
      try {
        window.webkit.messageHandlers.~A.postMessage({
          id: 'js-result',
          command: '__js_result__',
          args: {
            callId: callId,
            result: result,
            error: error
          }
        });
      } catch (e) {
        console.error('[Lauri] Failed to send result:', e);
      }
    }
  };

  console.log('[Lauri] Bridge initialized');
})();
~A
" bridge-name bridge-name (or app-script "")))

(defun add-bridge-script-to-controller (controller bridge-name &optional app-script)
  "Add the Lauri bridge script to a WKUserContentController.
   Must be called BEFORE the webview is created with this configuration.
   Uses the C helper to ensure proper Objective-C memory management."
  (let ((script-source (make-bridge-script-source bridge-name app-script)))
    ;; Use C helper that handles all ObjC properly - creates script and adds it atomically
    (%add-user-script controller script-source 0 1)))

(defun inject-bridge-script (webview bridge-name &optional app-script)
  "Inject the Lauri bridge JavaScript into the webview.
   NOTE: This function is DEPRECATED - bridge scripts should be added via
   create-webview's :bridge-name parameter instead, which adds them to the
   configuration before the webview is created."
  (let ((script-source (make-bridge-script-source bridge-name app-script)))
    (let* ((config (@ webview :configuration))
           (controller (wk-webview-configuration-user-content-controller config))
           ;; Use C helper for proper WKUserScript creation (avoids ARM64 ABI issues)
           (script (%create-user-script script-source 0 1)))
      ;; Add to content controller
      (wk-user-content-controller-add-user-script controller script))))

