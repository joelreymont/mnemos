;;;; lauri.asd
;;;; ASDF system definition for Lauri
;;;;
;;;; Lauri - A Tauri-inspired desktop app framework for Common Lisp
;;;; Uses native webviews (WKWebView on macOS) instead of Electron

(defsystem "lauri"
  :description "Tauri-like desktop app framework for Common Lisp"
  :author "Lauri Project"
  :license "MIT"
  :version "0.1.0"
  :depends-on (:cffi           ; Foreign function interface
               :jonathan        ; JSON for bridge communication
               :bordeaux-threads ; Threading support
               :alexandria      ; Utilities
               :usocket)        ; Socket operations (port checking)
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "package")
     (:file "objc")          ; Objective-C runtime bindings
     (:file "foundation")    ; NSString, NSBundle, etc.
     (:file "cocoa")         ; NSApplication, NSWindow
     (:file "cocoa-helper")  ; ARM64 helper library bindings
     (:file "logger")        ; Simple logging helper
     (:file "webkit")        ; WKWebView
     (:file "bridge")        ; JavaScript <-> Lisp bridge
     (:file "window")        ; Window management
     (:file "menu")          ; Menu system
     (:file "dialogs")       ; File dialogs
     (:file "clipboard")     ; Clipboard support
     (:file "app")           ; Application lifecycle
     (:file "runloop-cf")    ; CFRunLoop fallback
     (:file "runloop")       ; Keep-alive helpers
     (:file "screenshot"))))) ; Screen capture
