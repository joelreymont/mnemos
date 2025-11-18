;;;; Plugin manager implementation
;;;;
;;;; Manages plugin lifecycle, hooks, and commands

(in-package #:hemis-v2/plugins)

;;; Plugin structure

(defstruct plugin
  "Represents a plugin"
  name              ; Symbol - unique plugin identifier
  version           ; String - semantic version
  author            ; String - plugin author
  description       ; String - what the plugin does
  enabled           ; Boolean - is plugin active
  hooks             ; Hash table - hook-name -> function
  commands          ; Hash table - command-name -> function
  config            ; Plist - plugin configuration
  init-function     ; Function - called on enable
  cleanup-function) ; Function - called on disable

;;; Plugin manager structure

(defstruct plugin-manager
  "Manages all plugins"
  (plugins (make-hash-table :test 'eq))          ; name -> plugin
  (hooks (make-hash-table :test 'eq))            ; hook-name -> list of (plugin-name . function)
  (commands (make-hash-table :test 'equal))      ; command-name -> (plugin-name . function)
  (lock (bordeaux-threads:make-lock "plugin-manager")))

(defvar *plugin-manager* (make-plugin-manager)
  "Global plugin manager instance")

;;; Available hooks (extension points)

(defvar *available-hooks* '()
  "List of available hooks that plugins can use")

(defmacro define-hook (name documentation)
  "Define a new hook extension point"
  `(progn
     (pushnew ',name *available-hooks*)
     (setf (get ',name 'hook-documentation) ,documentation)))

;; Define core hooks
(define-hook :before-note-create "Called before creating a note. Args: (note-data)")
(define-hook :after-note-create "Called after creating a note. Args: (note-id note-data)")
(define-hook :before-note-update "Called before updating a note. Args: (note-id updates)")
(define-hook :after-note-update "Called after updating a note. Args: (note-id updates)")
(define-hook :before-note-delete "Called before deleting a note. Args: (note-id)")
(define-hook :after-note-delete "Called after deleting a note. Args: (note-id)")
(define-hook :ast-element-attached "Called when AST element is attached. Args: (note-id ast-data)")
(define-hook :note-search "Called to extend search functionality. Args: (query)")
(define-hook :note-render "Called to transform note content for display. Args: (content)")
(define-hook :tag-created "Called after tag creation. Args: (tag-name)")
(define-hook :server-start "Called when server starts. Args: ()")
(define-hook :server-stop "Called when server stops. Args: ()")

;;; Plugin management

(defun register-plugin (plugin &optional (manager *plugin-manager*))
  "Register a plugin with the manager"
  (bordeaux-threads:with-lock-held ((plugin-manager-lock manager))
    (let ((name (plugin-name plugin)))
      (when (gethash name (plugin-manager-plugins manager))
        (warn "Plugin ~A already registered, replacing" name))
      (setf (gethash name (plugin-manager-plugins manager)) plugin)
      ;; Register hooks if enabled
      (when (plugin-enabled plugin)
        (register-plugin-hooks plugin manager)
        (register-plugin-commands plugin manager))
      name)))

(defun unregister-plugin (plugin-name &optional (manager *plugin-manager*))
  "Unregister a plugin from the manager"
  (bordeaux-threads:with-lock-held ((plugin-manager-lock manager))
    (let ((plugin (gethash plugin-name (plugin-manager-plugins manager))))
      (unless plugin
        (error 'plugin-not-found :plugin-name plugin-name))
      ;; Cleanup
      (when (plugin-enabled plugin)
        (disable-plugin plugin-name manager))
      (remhash plugin-name (plugin-manager-plugins manager))
      t)))

(defun enable-plugin (plugin-name &optional (manager *plugin-manager*))
  "Enable a plugin"
  (bordeaux-threads:with-lock-held ((plugin-manager-lock manager))
    (let ((plugin (gethash plugin-name (plugin-manager-plugins manager))))
      (unless plugin
        (error 'plugin-not-found :plugin-name plugin-name))
      (when (plugin-enabled plugin)
        (return-from enable-plugin t))
      ;; Enable plugin
      (setf (plugin-enabled plugin) t)
      (register-plugin-hooks plugin manager)
      (register-plugin-commands plugin manager)
      ;; Call init function if provided
      (when-let ((init-fn (plugin-init-function plugin)))
        (handler-case
            (funcall init-fn)
          (error (e)
            (warn "Plugin ~A initialization failed: ~A" plugin-name e))))
      t)))

(defun disable-plugin (plugin-name &optional (manager *plugin-manager*))
  "Disable a plugin"
  (bordeaux-threads:with-lock-held ((plugin-manager-lock manager))
    (let ((plugin (gethash plugin-name (plugin-manager-plugins manager))))
      (unless plugin
        (error 'plugin-not-found :plugin-name plugin-name))
      (unless (plugin-enabled plugin)
        (return-from disable-plugin t))
      ;; Call cleanup function if provided
      (when-let ((cleanup-fn (plugin-cleanup-function plugin)))
        (handler-case
            (funcall cleanup-fn)
          (error (e)
            (warn "Plugin ~A cleanup failed: ~A" plugin-name e))))
      ;; Disable plugin
      (setf (plugin-enabled plugin) nil)
      (unregister-plugin-hooks plugin manager)
      (unregister-plugin-commands plugin manager)
      t)))

(defun get-plugin (plugin-name &optional (manager *plugin-manager*))
  "Get a plugin by name"
  (gethash plugin-name (plugin-manager-plugins manager)))

(defun list-plugins (&optional (manager *plugin-manager*))
  "List all registered plugins"
  (bordeaux-threads:with-lock-held ((plugin-manager-lock manager))
    (loop for plugin being the hash-values of (plugin-manager-plugins manager)
          collect (list :name (plugin-name plugin)
                       :version (plugin-version plugin)
                       :enabled (plugin-enabled plugin)
                       :description (plugin-description plugin)))))

;;; Hook management

(defun register-plugin-hooks (plugin manager)
  "Register all hooks from a plugin"
  (loop for hook-name being the hash-keys of (plugin-hooks plugin)
        using (hash-value hook-fn)
        do (register-hook hook-name (plugin-name plugin) hook-fn manager)))

(defun unregister-plugin-hooks (plugin manager)
  "Unregister all hooks from a plugin"
  (loop for hook-name being the hash-keys of (plugin-hooks plugin)
        do (unregister-hook hook-name (plugin-name plugin) manager)))

(defun register-hook (hook-name plugin-name hook-fn &optional (manager *plugin-manager*))
  "Register a hook function"
  (unless (member hook-name *available-hooks*)
    (warn "Registering hook ~A which is not in *available-hooks*" hook-name))
  (let ((hooks (gethash hook-name (plugin-manager-hooks manager))))
    (setf (gethash hook-name (plugin-manager-hooks manager))
          (append hooks (list (cons plugin-name hook-fn))))))

(defun unregister-hook (hook-name plugin-name &optional (manager *plugin-manager*))
  "Unregister a hook function"
  (let ((hooks (gethash hook-name (plugin-manager-hooks manager))))
    (setf (gethash hook-name (plugin-manager-hooks manager))
          (remove plugin-name hooks :key #'car))))

(defun run-hook (hook-name &rest args)
  "Run all registered functions for a hook"
  (let ((hooks (gethash hook-name (plugin-manager-hooks *plugin-manager*))))
    (loop for (plugin-name . hook-fn) in hooks
          collect (handler-case
                      (apply hook-fn args)
                    (error (e)
                      (warn "Hook ~A from plugin ~A failed: ~A" hook-name plugin-name e)
                      nil)))))

(defun run-hook-until-success (hook-name &rest args)
  "Run hooks until one returns non-nil"
  (let ((hooks (gethash hook-name (plugin-manager-hooks *plugin-manager*))))
    (loop for (plugin-name . hook-fn) in hooks
          for result = (handler-case
                           (apply hook-fn args)
                         (error (e)
                           (warn "Hook ~A from plugin ~A failed: ~A" hook-name plugin-name e)
                           nil))
          when result
          return result)))

(defun list-hooks (&optional (manager *plugin-manager*))
  "List all registered hooks"
  (bordeaux-threads:with-lock-held ((plugin-manager-lock manager))
    (loop for hook-name being the hash-keys of (plugin-manager-hooks manager)
          using (hash-value hooks)
          collect (list :hook hook-name
                       :handlers (mapcar #'car hooks)))))

;;; Command management

(defun register-plugin-commands (plugin manager)
  "Register all commands from a plugin"
  (loop for command-name being the hash-keys of (plugin-commands plugin)
        using (hash-value command-fn)
        do (register-command command-name (plugin-name plugin) command-fn manager)))

(defun unregister-plugin-commands (plugin manager)
  "Unregister all commands from a plugin"
  (loop for command-name being the hash-keys of (plugin-commands plugin)
        do (unregister-command command-name manager)))

(defun register-command (command-name plugin-name command-fn &optional (manager *plugin-manager*))
  "Register a command"
  (when (gethash command-name (plugin-manager-commands manager))
    (warn "Command ~A already registered, replacing" command-name))
  (setf (gethash command-name (plugin-manager-commands manager))
        (cons plugin-name command-fn)))

(defun unregister-command (command-name &optional (manager *plugin-manager*))
  "Unregister a command"
  (remhash command-name (plugin-manager-commands manager)))

(defun execute-command (command-name &rest args)
  "Execute a registered command"
  (let ((command (gethash command-name (plugin-manager-commands *plugin-manager*))))
    (unless command
      (error 'command-error
             :command-name command-name
             :reason "Command not found"))
    (let ((plugin-name (car command))
          (command-fn (cdr command)))
      (handler-case
          (apply command-fn args)
        (error (e)
          (error 'command-error
                 :command-name command-name
                 :reason (format nil "Execution failed: ~A" e)))))))

(defun list-commands (&optional (manager *plugin-manager*))
  "List all registered commands"
  (bordeaux-threads:with-lock-held ((plugin-manager-lock manager))
    (loop for command-name being the hash-keys of (plugin-manager-commands manager)
          using (hash-value (plugin-name . _))
          collect (list :command command-name
                       :plugin plugin-name))))

;;; Plugin context

(defvar *current-plugin* nil
  "Currently executing plugin")

(defmacro with-plugin-context (plugin-name &body body)
  "Execute body in the context of a plugin"
  `(let ((*current-plugin* ,plugin-name))
     ,@body))
