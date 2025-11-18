;;;; Plugin API
;;;;
;;;; Convenience functions and utilities for plugin developers

(in-package #:hemis-v2/plugins)

;;; Logging helpers

(defun plugin-log (level message &rest args)
  "Log a message from the current plugin"
  (let ((plugin-name (or *current-plugin* "unknown")))
    (format t "[~A] [~A] ~A~%"
            level
            plugin-name
            (apply #'format nil message args))))

(defun plugin-info-log (message &rest args)
  "Log an info message"
  (apply #'plugin-log "INFO" message args))

(defun plugin-warn-log (message &rest args)
  "Log a warning message"
  (apply #'plugin-log "WARN" message args))

(defun plugin-error-log (message &rest args)
  "Log an error message"
  (apply #'plugin-log "ERROR" message args))

;;; API access helpers

(defun get-note (note-id)
  "Get a note by ID (plugin API)"
  ;; This would call the actual notes API
  ;; For now, this is a placeholder
  (declare (ignore note-id))
  (error "Not implemented - integrate with hemis-v2/notes"))

(defun create-note (title content &key tags ast-element)
  "Create a new note (plugin API)"
  (declare (ignore title content tags ast-element))
  (error "Not implemented - integrate with hemis-v2/notes"))

(defun update-note (note-id &key title content tags)
  "Update a note (plugin API)"
  (declare (ignore note-id title content tags))
  (error "Not implemented - integrate with hemis-v2/notes"))

(defun delete-note (note-id)
  "Delete a note (plugin API)"
  (declare (ignore note-id))
  (error "Not implemented - integrate with hemis-v2/notes"))

(defun search-notes (query &key limit offset)
  "Search notes (plugin API)"
  (declare (ignore query limit offset))
  (error "Not implemented - integrate with hemis-v2/notes"))

;;; Storage helpers

(defvar *plugin-data-dir* nil
  "Directory for plugin data storage")

(defun get-plugin-data-dir (plugin-name)
  "Get the data directory for a plugin"
  (let ((base-dir (or *plugin-data-dir*
                     (merge-pathnames ".hemis/plugin-data/"
                                     (user-homedir-pathname)))))
    (ensure-directories-exist
     (merge-pathnames (format nil "~A/" plugin-name) base-dir))))

(defun save-plugin-data (plugin-name key data)
  "Save plugin-specific data to disk"
  (let ((file (merge-pathnames (format nil "~A.lisp" key)
                               (get-plugin-data-dir plugin-name))))
    (with-open-file (out file :direction :output
                         :if-exists :supersede
                         :if-does-not-exist :create)
      (prin1 data out))
    file))

(defun load-plugin-data (plugin-name key &optional default)
  "Load plugin-specific data from disk"
  (let ((file (merge-pathnames (format nil "~A.lisp" key)
                               (get-plugin-data-dir plugin-name))))
    (if (probe-file file)
        (with-open-file (in file :direction :input)
          (read in))
        default)))

;;; Event helpers

(defmacro on-hook (hook-name args &body body)
  "Define a hook handler"
  `(lambda ,args
     (with-plugin-context *current-plugin*
       ,@body)))

(defmacro define-command (name args documentation &body body)
  "Define a command handler"
  `(lambda ,args
     ,documentation
     (with-plugin-context *current-plugin*
       ,@body)))

;;; Utility functions

(defun parse-args (args &rest keys)
  "Parse keyword arguments from a list"
  (loop for key in keys
        for value = (getf args key)
        collect key
        collect value))

(defun merge-configs (base override)
  "Merge two configuration plists"
  (let ((result (copy-list base)))
    (loop for (key value) on override by #'cddr
          do (setf (getf result key) value))
    result))

;;; Plugin development helpers

(defun create-plugin-template (name directory)
  "Create a plugin template file"
  (let ((filepath (merge-pathnames (format nil "~A.lisp" name) directory)))
    (with-open-file (out filepath :direction :output
                         :if-exists :error
                         :if-does-not-exist :create)
      (format out ";;;; ~A plugin~%~%" name)
      (format out "(in-package #:hemis-v2/plugins)~%~%")
      (format out "(define-plugin ~A~%" name)
      (format out "  :version \"1.0.0\"~%")
      (format out "  :author \"Your Name\"~%")
      (format out "  :description \"Description of what this plugin does\"~%")
      (format out "~%")
      (format out "  ;; Hooks~%")
      (format out "  :hooks ((:after-note-create .~%")
      (format out "           (on-hook :after-note-create (note-id note-data)~%")
      (format out "             (plugin-info-log \"Note created: ~~A\" note-id))))~%")
      (format out "~%")
      (format out "  ;; Commands~%")
      (format out "  :commands ((\"~A-hello\" .~%" name)
      (format out "              (define-command hello-command ()~%")
      (format out "                \"Say hello from the plugin\"~%")
      (format out "                (plugin-info-log \"Hello from ~A!\"))))~%" name)
      (format out "~%")
      (format out "  ;; Configuration~%")
      (format out "  :config (:enabled t :setting1 \"value1\")~%")
      (format out "~%")
      (format out "  ;; Initialization~%")
      (format out "  :init (lambda ()~%")
      (format out "          (plugin-info-log \"~A plugin initialized\"))~%" name)
      (format out "~%")
      (format out "  ;; Cleanup~%")
      (format out "  :cleanup (lambda ()~%")
      (format out "             (plugin-info-log \"~A plugin cleanup\")))~%" name))
    filepath))

;;; Plugin testing helpers

(defun test-plugin-hooks (plugin-name)
  "Test all hooks from a plugin"
  (let ((plugin (get-plugin plugin-name)))
    (unless plugin
      (error 'plugin-not-found :plugin-name plugin-name))
    (loop for hook-name being the hash-keys of (plugin-hooks plugin)
          collect (list :hook hook-name
                       :test-result (handler-case
                                        (progn
                                          (run-hook hook-name)
                                          :success)
                                      (error (e)
                                        (list :error (format nil "~A" e))))))))

(defun test-plugin-commands (plugin-name)
  "Test all commands from a plugin"
  (let ((plugin (get-plugin plugin-name)))
    (unless plugin
      (error 'plugin-not-found :plugin-name plugin-name))
    (loop for command-name being the hash-keys of (plugin-commands plugin)
          collect (list :command command-name
                       :test-result (handler-case
                                        (progn
                                          (execute-command command-name)
                                          :success)
                                      (error (e)
                                        (list :error (format nil "~A" e))))))))
