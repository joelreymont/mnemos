;;;; cocoa-helper.lisp - CFFI bindings for ARM64 Cocoa helper library
;;;;
;;;; This file provides bindings to the native helper library that handles
;;;; NSRect struct passing on ARM64. The helper functions take individual
;;;; double parameters and construct NSRect internally.

(in-package :lauri)

;;; Load the native helper library for ARM64 struct passing
(cffi:define-foreign-library liblauri-cocoa-helper
  (:darwin (:or
            ;; Try the native directory first (relative to lauri package)
            "liblauri-cocoa-helper.dylib"
            ;; Then try with full path construction
            (:framework "liblauri-cocoa-helper"))))

;; Search path for the library
(pushnew (merge-pathnames "src/native/"
                          (asdf:system-source-directory :lauri))
         cffi:*foreign-library-directories*
         :test #'equal)

(cffi:use-foreign-library liblauri-cocoa-helper)

;;; CFFI bindings for helper functions

;; NSWindow initWithContentRect:styleMask:backing:defer:
(cffi:defcfun ("lauri_window_init_content_rect" %window-init-content-rect) :pointer
  (window :pointer)
  (x :double) (y :double) (w :double) (h :double)
  (style-mask :unsigned-long)
  (backing :unsigned-long)
  (defer :int))

;; NSWindow setFrame:display:
(cffi:defcfun ("lauri_window_set_frame" %window-set-frame) :void
  (window :pointer)
  (x :double) (y :double) (w :double) (h :double)
  (display :int))

;; NSView initWithFrame:
(cffi:defcfun ("lauri_view_init_frame" %view-init-frame) :pointer
  (view :pointer)
  (x :double) (y :double) (w :double) (h :double))

;; WKWebView initWithFrame:configuration:
(cffi:defcfun ("lauri_webview_init_frame" %webview-init-frame) :pointer
  (webview :pointer)
  (x :double) (y :double) (w :double) (h :double)
  (config :pointer))

;; NSWindow setMinSize:
(cffi:defcfun ("lauri_window_set_min_size" %window-set-min-size) :void
  (window :pointer)
  (w :double) (h :double))

;; NSWindow setMaxSize:
(cffi:defcfun ("lauri_window_set_max_size" %window-set-max-size) :void
  (window :pointer)
  (w :double) (h :double))

;; NSWindow setContentSize:
(cffi:defcfun ("lauri_window_set_content_size" %window-set-content-size) :void
  (window :pointer)
  (w :double) (h :double))

;; NSWindow frame getter
(cffi:defcfun ("lauri_window_get_frame" %window-get-frame) :void
  (window :pointer)
  (x :pointer) (y :pointer) (w :pointer) (h :pointer))

;; WKUserScript creation helper
;; Takes C string for source and returns properly initialized WKUserScript
(cffi:defcfun ("lauri_create_user_script" %create-user-script) :pointer
  (source :string)
  (injection-time :int)
  (for-main-frame-only :int))

;; Add user script to content controller - handles all ObjC memory management properly
(cffi:defcfun ("lauri_add_user_script" %add-user-script) :void
  (controller :pointer)
  (source :string)
  (injection-time :int)
  (for-main-frame-only :int))

;; Add script message handler to content controller
(cffi:defcfun ("lauri_add_script_message_handler" %add-script-message-handler) :void
  (controller :pointer)
  (handler :pointer)
  (name :string))

;; Convert WKScriptMessage body to JSON string
;; Returns a C string that must be freed with lauri_free_string
(cffi:defcfun ("lauri_script_message_body_to_json" %script-message-body-to-json) :pointer
  (script-message :pointer))

;; Free a string allocated by lauri_script_message_body_to_json
(cffi:defcfun ("lauri_free_string" %free-string) :void
  (str :pointer))
