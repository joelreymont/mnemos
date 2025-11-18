;;;; Plugin loader
;;;;
;;;; Loads plugins from files and validates them

(in-package #:hemis-v2/plugins)

;;; Plugin manifest format
;;;
;;; Plugins are defined as Lisp files with a manifest:
;;;
;;; (define-plugin my-plugin
;;;   :version "1.0.0"
;;;   :author "Your Name"
;;;   :description "What this plugin does"
;;;   :hooks ((:before-note-create . my-hook-fn)
;;;           (:after-note-create . another-hook-fn))
;;;   :commands (("my-command" . my-command-fn))
;;;   :config (:setting1 "value1" :setting2 42)
;;;   :init init-fn
;;;   :cleanup cleanup-fn)

(defmacro define-plugin (name &key version author description hooks commands config init cleanup)
  "Define a plugin"
  `(let ((plugin (make-plugin
                  :name ',name
                  :version ,version
                  :author ,author
                  :description ,description
                  :enabled nil
                  :hooks (make-hash-table :test 'eq)
                  :commands (make-hash-table :test 'equal)
                  :config ,config
                  :init-function ,init
                  :cleanup-function ,cleanup)))
     ;; Register hooks
     ,@(loop for (hook-name . hook-fn) in hooks
             collect `(setf (gethash ,hook-name (plugin-hooks plugin))
                           ,hook-fn))
     ;; Register commands
     ,@(loop for (command-name . command-fn) in commands
             collect `(setf (gethash ,command-name (plugin-commands plugin))
                           ,command-fn))
     ;; Register plugin
     (register-plugin plugin)
     ',name))

(defun load-plugin-from-file (filepath &optional (manager *plugin-manager*))
  "Load a plugin from a Lisp file"
  (handler-case
      (let ((*plugin-manager* manager))
        (load filepath :verbose nil :print nil)
        ;; Return the name of the last registered plugin
        ;; (assuming it's the one we just loaded)
        (let ((plugins (list-plugins manager)))
          (when plugins
            (getf (first plugins) :name))))
    (error (e)
      (error 'plugin-load-error
             :plugin-file filepath
             :reason (format nil "~A" e)))))

(defun reload-plugin (plugin-name filepath &optional (manager *plugin-manager*))
  "Reload a plugin from file"
  ;; Disable and unregister if already loaded
  (when (get-plugin plugin-name manager)
    (when (plugin-enabled (get-plugin plugin-name manager))
      (disable-plugin plugin-name manager))
    (unregister-plugin plugin-name manager))
  ;; Load plugin
  (load-plugin-from-file filepath manager))

(defun load-plugins-from-directory (directory &optional (manager *plugin-manager*))
  "Load all .lisp files from a directory as plugins"
  (let ((loaded '())
        (failed '()))
    (dolist (file (directory (merge-pathnames "*.lisp" directory)))
      (handler-case
          (progn
            (load-plugin-from-file file manager)
            (push (file-namestring file) loaded))
        (error (e)
          (warn "Failed to load plugin from ~A: ~A" file e)
          (push (cons (file-namestring file) e) failed))))
    (values (nreverse loaded) (nreverse failed))))

;;; Plugin validation

(defun validate-plugin (plugin)
  "Validate plugin structure and configuration"
  (let ((errors '()))
    ;; Check required fields
    (unless (plugin-name plugin)
      (push "Plugin name is required" errors))
    (unless (plugin-version plugin)
      (push "Plugin version is required" errors))
    (unless (stringp (plugin-version plugin))
      (push "Plugin version must be a string" errors))
    ;; Validate version format (semantic versioning)
    (when (and (plugin-version plugin)
               (stringp (plugin-version plugin)))
      (unless (cl-ppcre:scan "^\\d+\\.\\d+\\.\\d+$" (plugin-version plugin))
        (push "Plugin version must follow semantic versioning (X.Y.Z)" errors)))
    ;; Validate hooks
    (loop for hook-name being the hash-keys of (plugin-hooks plugin)
          using (hash-value hook-fn)
          do (unless (functionp hook-fn)
               (push (format nil "Hook ~A must be a function" hook-name) errors)))
    ;; Validate commands
    (loop for command-name being the hash-keys of (plugin-commands plugin)
          using (hash-value command-fn)
          do (unless (functionp command-fn)
               (push (format nil "Command ~A must be a function" command-name) errors)))
    ;; Return validation result
    (if errors
        (values nil (nreverse errors))
        (values t nil))))

;;; Plugin discovery

(defun find-plugins-directory ()
  "Find the plugins directory"
  (let ((candidates (list
                     (merge-pathnames "plugins/" (user-homedir-pathname))
                     (merge-pathnames ".hemis/plugins/" (user-homedir-pathname))
                     (merge-pathnames "plugins/" *default-pathname-defaults*))))
    (find-if #'probe-file candidates)))

(defun discover-plugins ()
  "Discover and list available plugins"
  (when-let ((plugins-dir (find-plugins-directory)))
    (directory (merge-pathnames "*.lisp" plugins-dir))))

;;; Plugin helpers

(defun get-plugin-config (plugin-name key &optional default)
  "Get a configuration value from a plugin"
  (when-let ((plugin (get-plugin plugin-name)))
    (getf (plugin-config plugin) key default)))

(defun set-plugin-config (plugin-name key value)
  "Set a configuration value for a plugin"
  (when-let ((plugin (get-plugin plugin-name)))
    (setf (getf (plugin-config plugin) key) value)))

(defun plugin-info (plugin-name)
  "Get detailed information about a plugin"
  (let ((plugin (get-plugin plugin-name)))
    (unless plugin
      (error 'plugin-not-found :plugin-name plugin-name))
    (list :name (plugin-name plugin)
          :version (plugin-version plugin)
          :author (plugin-author plugin)
          :description (plugin-description plugin)
          :enabled (plugin-enabled plugin)
          :hooks (hash-table-keys (plugin-hooks plugin))
          :commands (hash-table-keys (plugin-commands plugin))
          :config (plugin-config plugin))))
