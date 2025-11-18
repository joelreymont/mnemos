;;;; Plugin system package definition
;;;;
;;;; Provides extensibility through a plugin architecture

(defpackage #:hemis-v2/plugins
  (:use #:cl)
  (:import-from #:alexandria
                #:hash-table-keys
                #:hash-table-values
                #:when-let)
  (:export
   ;; Plugin definition
   #:plugin
   #:plugin-name
   #:plugin-version
   #:plugin-author
   #:plugin-description
   #:plugin-enabled
   #:plugin-hooks
   #:plugin-commands
   #:plugin-config

   ;; Plugin manager
   #:*plugin-manager*
   #:make-plugin-manager
   #:register-plugin
   #:unregister-plugin
   #:enable-plugin
   #:disable-plugin
   #:get-plugin
   #:list-plugins
   #:load-plugin-from-file
   #:reload-plugin

   ;; Hooks
   #:register-hook
   #:unregister-hook
   #:run-hook
   #:run-hook-until-success
   #:list-hooks

   ;; Commands
   #:register-command
   #:unregister-command
   #:execute-command
   #:list-commands

   ;; Extension points
   #:*available-hooks*
   #:define-hook
   #:with-plugin-context

   ;; Errors
   #:plugin-error
   #:plugin-not-found
   #:plugin-load-error
   #:hook-error
   #:command-error))

(in-package #:hemis-v2/plugins)

;;; Error conditions

(define-condition plugin-error (error)
  ((message :initarg :message :reader plugin-error-message))
  (:report (lambda (condition stream)
             (format stream "Plugin error: ~A" (plugin-error-message condition)))))

(define-condition plugin-not-found (plugin-error)
  ((plugin-name :initarg :plugin-name :reader plugin-not-found-name))
  (:report (lambda (condition stream)
             (format stream "Plugin not found: ~A" (plugin-not-found-name condition)))))

(define-condition plugin-load-error (plugin-error)
  ((plugin-file :initarg :plugin-file :reader plugin-load-error-file)
   (reason :initarg :reason :reader plugin-load-error-reason))
  (:report (lambda (condition stream)
             (format stream "Failed to load plugin from ~A: ~A"
                     (plugin-load-error-file condition)
                     (plugin-load-error-reason condition)))))

(define-condition hook-error (error)
  ((hook-name :initarg :hook-name :reader hook-error-name)
   (reason :initarg :reason :reader hook-error-reason))
  (:report (lambda (condition stream)
             (format stream "Hook error in ~A: ~A"
                     (hook-error-name condition)
                     (hook-error-reason condition)))))

(define-condition command-error (error)
  ((command-name :initarg :command-name :reader command-error-name)
   (reason :initarg :reason :reader command-error-reason))
  (:report (lambda (condition stream)
             (format stream "Command error '~A': ~A"
                     (command-error-name condition)
                     (command-error-reason condition)))))
