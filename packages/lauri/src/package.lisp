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

   ;; Window management
   #:create-window
   #:show-window
   #:close-window
   #:set-window-title
   #:set-window-size

   ;; JavaScript bridge
   #:register-handler
   #:unregister-handler
   #:call-js
   #:eval-js

   ;; Application state
   #:app-ready-p
   #:get-window

   ;; Errors
   #:lauri-error
   #:window-error
   #:bridge-error))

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
