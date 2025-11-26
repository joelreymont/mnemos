;;;; package.lisp
;;;; Package definition for Lauri

(defpackage :lauri
  (:use :cl)
  (:export
   ;; Application lifecycle
   #:create-app
   #:run-app
   #:quit-app
   #:on-ready
   #:on-close
   #:on-app-activate
   #:on-app-deactivate
   #:on-app-terminate

   ;; Window management
   #:create-window
   #:show-window
   #:close-window
   #:set-window-title
   #:set-window-size
   #:on-window-close
   #:*quit-on-last-window-close*

   ;; JavaScript bridge
   #:register-handler
   #:unregister-handler
   #:call-js
   #:eval-js

   ;; Menu system
   #:create-menu
   #:create-menu-item
   #:create-custom-menu-item
   #:create-separator-item
   #:add-submenu
   #:create-default-menu-bar
   #:ns-menu-add-item

   ;; File dialogs
   #:open-file-dialog
   #:save-file-dialog
   #:choose-directory-dialog

   ;; Clipboard
   #:clipboard-read
   #:clipboard-write
   #:clipboard-has-text-p
   #:clipboard-clear

   ;; Application state
   #:app-ready-p
   #:get-window
   #:get-main-window

   ;; Errors
   #:lauri-error
   #:window-error
   #:bridge-error

   ;; Screenshot
   #:capture-screen
   #:capture-app-window
   #:capture-webview
   #:init-screenshot-dir
   #:get-screenshot-dir))

(in-package :lauri)

;;; Global state
(defvar *app* nil
  "The current application instance")

(defvar *handlers* (make-hash-table :test 'equal)
  "Map of command names to handler functions")

(defvar *ready-hooks* nil
  "Functions to call when app is ready")

(defvar *close-hooks* nil
  "Functions to call when app is closing")

;;; Error conditions
(define-condition lauri-error (error)
  ((message :initarg :message :reader lauri-error-message))
  (:report (lambda (condition stream)
             (format stream "Lauri error: ~A" (lauri-error-message condition)))))

(define-condition window-error (lauri-error) ())
(define-condition bridge-error (lauri-error) ())
