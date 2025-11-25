;;;; bridge.lisp
;;;; JavaScript <-> Lisp communication bridge
;;;;
;;;; Handles bidirectional communication:
;;;; - JavaScript calls Lisp handlers via window.__LAURI__.invoke()
;;;; - Lisp calls JavaScript via call-js and eval-js

(in-package :lauri)

;;; Message handler state
(defstruct bridge-message
  id
  command
  args
  timestamp)

(defvar *pending-js-calls* (make-hash-table :test 'equal)
  "Map of call IDs to callback functions for JS->Lisp calls")

(defvar *message-id-counter* 0
  "Counter for generating unique message IDs")

(defun generate-message-id ()
  "Generate a unique message ID"
  (format nil "msg-~D-~D"
          (get-universal-time)
          (incf *message-id-counter*)))

;;; Handler registration
(defun register-handler (command handler-function)
  "Register a Lisp function to be called from JavaScript
   command: string name (e.g. 'notes.create')
   handler-function: function taking (args) and returning result"
  (setf (gethash command *handlers*) handler-function)
  (format t "[Lauri] Registered handler: ~A~%" command))

(defun unregister-handler (command)
  "Unregister a handler"
  (remhash command *handlers*)
  (format t "[Lauri] Unregistered handler: ~A~%" command))

(defun get-handler (command)
  "Get a registered handler by name"
  (gethash command *handlers*))

;;; Message handling from JavaScript
(defun handle-bridge-message (window message-body)
  "Handle a message received from JavaScript
   message-body is a JSON object with :id, :command, :args"
  (handler-case
      (let* ((message-data (jonathan:parse message-body :as :plist))
             (msg-id (getf message-data :|id|))
             (command (getf message-data :|command|))
             (args (getf message-data :|args|)))

        (format t "[Lauri Bridge] Received: command=~A id=~A~%" command msg-id)

        ;; Handle internal JS result messages
        (if (string= command "__js_result__")
            (let ((call-id (getf args :|callId|))
                  (result (getf args :|result|))
                  (error-msg (getf args :|error|)))
              (handle-js-completion call-id result error-msg))

            ;; Find and call the handler
            (let ((handler (get-handler command)))
              (if handler
                  (bt:make-thread
                   (lambda ()
                     (handler-case
                         (let ((result (funcall handler args)))
                           ;; Send result back to JavaScript
                           (resolve-js-promise window msg-id result))
                       (error (e)
                         (format t "[Lauri Bridge] Handler error: ~A~%" e)
                         (reject-js-promise window msg-id
                                            (format nil "Handler error: ~A" e)))))
                   :name (format nil "handler-~A" command))
                  (progn
                    (format t "[Lauri Bridge] No handler for command: ~A~%" command)
                    (reject-js-promise window msg-id
                                       (format nil "No handler for command: ~A" command)))))))
    (error (e)
      (format t "[Lauri Bridge] Message handling error: ~A~%" e))))

;;; Sending results back to JavaScript
(defun resolve-js-promise (window msg-id result)
  "Resolve a JavaScript promise with a result"
  (let* ((result-json (jonathan:to-json result))
         (js-code (format nil "window.__LAURI__._resolvePromise('~A', ~A);"
                          msg-id result-json)))
    (eval-js window js-code)))

(defun reject-js-promise (window msg-id error-message)
  "Reject a JavaScript promise with an error"
  (let ((js-code (format nil "window.__LAURI__._rejectPromise('~A', '~A');"
                         msg-id
                         (escape-js-string error-message))))
    (eval-js window js-code)))

;;; Async JS completion via bridge callback
(defvar *js-completion-callbacks* (make-hash-table :test 'equal)
  "Map of call IDs to callback functions waiting for JS results")

(defvar *js-call-id-counter* 0
  "Counter for generating unique JS call IDs")

(defun generate-js-call-id ()
  "Generate a unique ID for a JS call"
  (format nil "js-call-~D-~D"
          (get-universal-time)
          (incf *js-call-id-counter*)))

;;; Calling JavaScript from Lisp
(defun call-js (window function-name args &optional callback)
  "Call a JavaScript function from Lisp
   window: window object containing the webview
   function-name: name of JavaScript function
   args: list of arguments (will be JSON-encoded)
   callback: optional callback function for async result"
  (let* ((args-json (jonathan:to-json args))
         (js-code (format nil "~A(~A);" function-name
                          (subseq args-json 1 (1- (length args-json))))))
    (eval-js window js-code callback)))

(defun eval-js (window javascript-code &optional callback)
  "Evaluate arbitrary JavaScript code in the webview
   window: window object containing the webview
   javascript-code: JavaScript code as string
   callback: optional callback for result (receives result or error)"
  (let ((webview (window-webview window)))
    (if callback
        ;; Async evaluation with callback via bridge
        (let ((call-id (generate-js-call-id)))
          ;; Store callback for later
          (setf (gethash call-id *js-completion-callbacks*) callback)
          ;; Wrap the JS code to send result back
          (let ((wrapped-js (format nil "
(function() {
  try {
    var result = ~A;
    window.__LAURI__._sendResult('~A', result, null);
  } catch (e) {
    window.__LAURI__._sendResult('~A', null, e.message || String(e));
  }
})();
" javascript-code call-id call-id)))
            (wk-webview-evaluate-javascript webview wrapped-js (cffi:null-pointer))))
        ;; Fire and forget
        (wk-webview-evaluate-javascript webview javascript-code
                                        (cffi:null-pointer)))))

(defun handle-js-completion (call-id result error)
  "Handle completion of an async JS call"
  (let ((callback (gethash call-id *js-completion-callbacks*)))
    (when callback
      (remhash call-id *js-completion-callbacks*)
      (handler-case
          (if error
              (funcall callback nil error)
              (funcall callback result nil))
        (error (e)
          (format t "[Lauri Bridge] Error in JS completion callback: ~A~%" e))))))

;;; JavaScript string escaping
(defun escape-js-string (string)
  "Escape a string for safe inclusion in JavaScript code"
  (with-output-to-string (out)
    (loop for char across string
          do (case char
               (#\' (write-string "\\'" out))
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (#\Tab (write-string "\\t" out))
               (t (write-char char out))))))

;;; Completion handler creation (simplified)
(defun create-js-completion-handler (callback)
  "Create an Objective-C block for JavaScript evaluation completion
   This is simplified - full implementation would create a proper ObjC block"
  ;; For now, return NULL pointer - we'll implement async later
  ;; The simple case (fire-and-forget) works fine
  (cffi:null-pointer))

;;; WKScriptMessageHandler protocol implementation
;;; This is the Objective-C delegate that receives messages from JavaScript
;;;
;;; We need to create a custom class that implements the protocol:
;;; @protocol WKScriptMessageHandler
;;; - (void)userContentController:(WKUserContentController *)userContentController
;;;                didReceiveScriptMessage:(WKScriptMessage *)message;
;;; @end

(defvar *message-handler-class* nil
  "The Objective-C class for our message handler")

(defvar *message-handler-windows* (make-hash-table :test 'eq)
  "Map message handler instances to their windows")

;;; CFFI callback for the Objective-C method
(cffi:defcallback message-handler-callback :void
    ((self id)
     (cmd sel)
     (user-content-controller id)
     (script-message id))
  "Called when JavaScript sends a message via webkit.messageHandlers"
  (handler-case
      (sb-int:with-float-traps-masked (:invalid :overflow :divide-by-zero)
        (let* ((window (gethash (cffi:pointer-address self) *message-handler-windows*))
               ;; Use C helper to properly convert message body to JSON
               ;; WKScriptMessage.body can be NSDictionary, NSArray, etc., not just NSString
               (json-ptr (%script-message-body-to-json script-message))
               (body-string (if (cffi:null-pointer-p json-ptr)
                               "{}"
                               (prog1 (cffi:foreign-string-to-lisp json-ptr)
                                 (%free-string json-ptr)))))
          (format t "[Lauri] Received message from JavaScript: ~A~%" body-string)
          (when window
            (handle-bridge-message window body-string))))
    (error (e)
      (format t "[Lauri] Error in message handler callback: ~A~%" e))))

;;; Foreign function definitions for class manipulation
(cffi:defcfun ("objc_allocateClassPair" objc-allocate-class-pair) objc-class
  (superclass objc-class)
  (name :string)
  (extra-bytes :unsigned-long))

(cffi:defcfun ("objc_registerClassPair" objc-register-class-pair) :void
  (cls objc-class))

(defun create-message-handler-class ()
  "Create an Objective-C class that implements WKScriptMessageHandler protocol
   This allows us to receive messages from JavaScript"
  (unless *message-handler-class*
    (let ((superclass (objc-class "NSObject"))
          (class-name "LauriScriptMessageHandler"))

      (format t "[Lauri] Creating message handler class: ~A~%" class-name)

      ;; Allocate the class
      (let ((new-class (objc-allocate-class-pair superclass class-name 0)))

        (when (cffi:null-pointer-p new-class)
          (error 'lauri-error
                 :message "Failed to allocate LauriScriptMessageHandler class"))

        ;; Add method: userContentController:didReceiveScriptMessage:
        ;; Method signature: v@:@@  (void return, self, _cmd, controller, message)
        (let ((method-name (objc-sel "userContentController:didReceiveScriptMessage:"))
              (method-types "v@:@@"))

          (unless (class-add-method new-class
                                   method-name
                                   (cffi:callback message-handler-callback)
                                   method-types)
            (error 'lauri-error
                   :message "Failed to add message handler method")))

        ;; Register the class
        (objc-register-class-pair new-class)

        (setf *message-handler-class* new-class)
        (format t "[Lauri] Message handler class created and registered~%")
        new-class))))

(defun create-message-handler-instance (window)
  "Create an instance of our message handler that forwards to the window"
  (create-message-handler-class)
  (let ((instance (@ *message-handler-class* :alloc)))
    (@ instance :init)
    ;; Associate the window with this instance using pointer address as key
    (setf (gethash (cffi:pointer-address instance) *message-handler-windows*) window)
    (format t "[Lauri] Created message handler instance~%")
    instance))
