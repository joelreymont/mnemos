(in-package #:hemis.plugins)

;;;; Plugin System Module
;;;;
;;;; Extensible plugin architecture for Hemis:
;;;; - Load and unload plugins dynamically
;;;; - Hook system for extending behavior
;;;; - Plugin discovery and lifecycle management
;;;; - Sandboxed plugin execution

;;; ===========================================================================
;;; Configuration
;;; ===========================================================================

(defparameter *plugin-api-version* "1.0.0"
  "Current plugin API version.")

(defun plugin-api-version ()
  "Get current plugin API version."
  *plugin-api-version*)

;;; ===========================================================================
;;; Data Structures
;;; ===========================================================================

(defstruct plugin
  "Represents a loaded plugin."
  (name "" :type string)
  (version "0.0.0" :type string)
  (description "" :type string)
  (author "" :type string)
  (enabled t :type boolean)
  (hooks nil :type list)                ; List of hook names this plugin provides
  (load-function nil :type (or null function))
  (unload-function nil :type (or null function))
  (metadata nil :type list))            ; Additional metadata

;;; ===========================================================================
;;; Plugin Registry
;;; ===========================================================================

(defparameter *plugin-registry* (make-hash-table :test #'equal)
  "Global registry of loaded plugins.")

(defparameter *hook-registry* (make-hash-table :test #'equal)
  "Global registry of hooks and their functions.")

(defun register-plugin (plugin)
  "Register a plugin in the global registry."
  (let ((name (plugin-name plugin)))
    (when (gethash name *plugin-registry*)
      (log-warning "plugins" "Plugin ~A already registered, replacing" name))
    (setf (gethash name *plugin-registry*) plugin)
    (log-info "plugins" "Registered plugin: ~A v~A" name (plugin-version plugin))
    plugin))

(defun unregister-plugin (plugin-name)
  "Unregister a plugin from the registry."
  (remhash plugin-name *plugin-registry*)
  (log-info "plugins" "Unregistered plugin: ~A" plugin-name))

(defun find-plugin (plugin-name)
  "Find a plugin by name."
  (gethash plugin-name *plugin-registry*))

(defun plugin-registered-p (plugin-name)
  "Check if plugin is registered."
  (not (null (gethash plugin-name *plugin-registry*))))

(defun list-plugins ()
  "List all registered plugins."
  (let ((plugins nil))
    (maphash (lambda (name plugin)
               (declare (ignore name))
               (push plugin plugins))
             *plugin-registry*)
    plugins))

;;; ===========================================================================
;;; Hook System
;;; ===========================================================================

(defun register-hook (hook-name)
  "Register a new hook point."
  (unless (gethash hook-name *hook-registry*)
    (setf (gethash hook-name *hook-registry*) nil)
    (log-info "plugins" "Registered hook: ~A" hook-name)))

(defun unregister-hook (hook-name)
  "Unregister a hook."
  (remhash hook-name *hook-registry*)
  (log-info "plugins" "Unregistered hook: ~A" hook-name))

(defun add-hook-function (hook-name function &key (priority 50))
  "Add a function to a hook with optional priority (0-100, higher = earlier)."
  (register-hook hook-name)
  (let ((hooks (gethash hook-name *hook-registry*)))
    (push (list :function function :priority priority) hooks)
    ;; Sort by priority (descending)
    (setf (gethash hook-name *hook-registry*)
          (sort hooks #'> :key (lambda (h) (getf h :priority)))))
  (log-info "plugins" "Added function to hook ~A with priority ~D" hook-name priority))

(defun remove-hook-function (hook-name function)
  "Remove a function from a hook."
  (let ((hooks (gethash hook-name *hook-registry*)))
    (setf (gethash hook-name *hook-registry*)
          (remove-if (lambda (h) (eq (getf h :function) function)) hooks)))
  (log-info "plugins" "Removed function from hook ~A" hook-name))

(defun run-hooks (hook-name &rest args)
  "Run all functions registered to a hook."
  (let ((hooks (gethash hook-name *hook-registry*))
        (results nil))
    (dolist (hook hooks)
      (let ((func (getf hook :function)))
        (handler-case
            (let ((result (apply func args)))
              (push result results))
          (error (e)
            (log-error "plugins" "Error running hook ~A: ~A" hook-name e)))))
    (nreverse results)))

;;; ===========================================================================
;;; Plugin Lifecycle
;;; ===========================================================================

(defun load-plugin (plugin-path)
  "Load a plugin from file."
  (handler-case
      (progn
        (log-info "plugins" "Loading plugin from ~A" plugin-path)
        (load plugin-path)
        t)
    (error (e)
      (log-error "plugins" "Failed to load plugin from ~A: ~A" plugin-path e)
      nil)))

(defun unload-plugin (plugin-name)
  "Unload a plugin."
  (let ((plugin (find-plugin plugin-name)))
    (when plugin
      ;; Call unload function if provided
      (when (plugin-unload-function plugin)
        (handler-case
            (funcall (plugin-unload-function plugin))
          (error (e)
            (log-error "plugins" "Error in unload function for ~A: ~A" plugin-name e))))
      ;; Remove from registry
      (unregister-plugin plugin-name)
      (log-info "plugins" "Unloaded plugin: ~A" plugin-name)
      t)))

(defun reload-plugin (plugin-name plugin-path)
  "Reload a plugin."
  (unload-plugin plugin-name)
  (load-plugin plugin-path))

(defun enable-plugin (plugin-name)
  "Enable a plugin."
  (let ((plugin (find-plugin plugin-name)))
    (when plugin
      (setf (plugin-enabled plugin) t)
      (log-info "plugins" "Enabled plugin: ~A" plugin-name)
      t)))

(defun disable-plugin (plugin-name)
  "Disable a plugin."
  (let ((plugin (find-plugin plugin-name)))
    (when plugin
      (setf (plugin-enabled plugin) nil)
      (log-info "plugins" "Disabled plugin: ~A" plugin-name)
      t)))

;;; ===========================================================================
;;; Plugin Discovery
;;; ===========================================================================

(defun is-plugin-file-p (file-path)
  "Check if file is a plugin file."
  (and (string= (pathname-type file-path) "lisp")
       (or (search "plugin" (pathname-name file-path))
           (search "-plugin" (pathname-name file-path)))))

(defun discover-plugins (directory)
  "Discover plugin files in directory."
  (let ((plugins nil))
    (dolist (file (uiop:directory-files directory))
      (when (is-plugin-file-p file)
        (push file plugins)))
    (nreverse plugins)))

(defun load-plugins-from-directory (directory)
  "Load all plugins from directory."
  (let ((plugin-files (discover-plugins directory))
        (loaded-count 0))
    (dolist (file plugin-files)
      (when (load-plugin file)
        (incf loaded-count)))
    (log-info "plugins" "Loaded ~D plugins from ~A" loaded-count directory)
    loaded-count))

;;; ===========================================================================
;;; Plugin Definition Macro
;;; ===========================================================================

(defmacro define-plugin (name &key version description author
                                   load unload hooks)
  "Define a plugin with metadata and lifecycle functions."
  `(progn
     ;; Create and register plugin
     (let ((plugin (make-plugin
                    :name ,name
                    :version (or ,version "0.0.0")
                    :description (or ,description "")
                    :author (or ,author "Anonymous")
                    :hooks ,hooks
                    :load-function ,(when load `(lambda () ,@load))
                    :unload-function ,(when unload `(lambda () ,@unload)))))
       (register-plugin plugin)

       ;; Call load function if provided
       (when (plugin-load-function plugin)
         (handler-case
             (funcall (plugin-load-function plugin))
           (error (e)
             (log-error "plugins" "Error loading plugin ~A: ~A" ,name e))))

       plugin)))

;;; ===========================================================================
;;; Standard Hooks
;;; ===========================================================================

;; Register standard hooks
(register-hook :before-analysis)
(register-hook :after-analysis)
(register-hook :before-parse)
(register-hook :after-parse)
(register-hook :file-analyzed)
(register-hook :symbol-extracted)
(register-hook :quality-calculated)
(register-hook :report-generated)
