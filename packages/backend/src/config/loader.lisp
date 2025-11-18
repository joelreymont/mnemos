;;;; loader.lisp
;;;; Configuration loading for Hemis

(in-package :hemis.config)

;;; ----------------------------------------------------------------------------
;;; Configuration Storage
;;; ----------------------------------------------------------------------------

(defparameter *global-config* nil
  "Global configuration hash table.")

(defparameter *project-configs* (make-string-hash-table)
  "Hash table of project configurations, keyed by project root path.")

;;; ----------------------------------------------------------------------------
;;; Simple Configuration Loader
;;; (TODO: Replace with proper TOML parser later)
;;; ----------------------------------------------------------------------------

(defun parse-simple-config (stream)
  "Parse a simple key=value configuration file.
   This is a placeholder until we integrate a proper TOML parser."
  (let ((config (make-string-hash-table)))
    (loop for line = (read-line stream nil nil)
          while line
          do (let ((line (string-trim '(#\Space #\Tab) line)))
               (unless (or (zerop (length line))
                           (char= (char line 0) #\#))  ; Skip comments
                 (let ((pos (cl:position #\= line)))
                   (when pos
                     (let ((key (string-trim '(#\Space #\Tab)
                                             (subseq line 0 pos)))
                           (value (string-trim '(#\Space #\Tab)
                                               (subseq line (1+ pos)))))
                       (setf (gethash key config) value)))))))
    config))

(defun load-config-from-file (path)
  "Load configuration from a file."
  (if (probe-file path)
      (handler-case
          (with-open-file (stream path :direction :input)
            (parse-simple-config stream))
        (error (e)
          (log-error "Failed to load config from ~A: ~A" path e)
          (make-string-hash-table)))
      (progn
        (log-info "Config file not found: ~A (using defaults)" path)
        (make-string-hash-table))))

;;; ----------------------------------------------------------------------------
;;; Global Configuration
;;; ----------------------------------------------------------------------------

(defun load-config (&key (force nil))
  "Load the global Hemis configuration.
   If FORCE is true, reload even if already loaded."
  (when (or force (null *global-config*))
    (ensure-hemis-home)
    (let ((config-path (hemis-config-file)))
      (setf *global-config* (load-config-from-file config-path))
      (log-info "Loaded global configuration from ~A" config-path)))
  *global-config*)

(defun get-config-value (key &optional default)
  "Get a value from the global configuration."
  (unless *global-config*
    (load-config))
  (gethash key *global-config* default))

(defun set-config-value (key value)
  "Set a value in the global configuration."
  (unless *global-config*
    (load-config))
  (setf (gethash key *global-config*) value))

(defun config-exists-p (key)
  "Check if a configuration key exists."
  (unless *global-config*
    (load-config))
  (nth-value 1 (gethash key *global-config*)))

;;; ----------------------------------------------------------------------------
;;; Project Configuration
;;; ----------------------------------------------------------------------------

(defun load-project-config (project-root &key (force nil))
  "Load configuration for a specific project."
  (let ((cached (gethash project-root *project-configs*)))
    (when (or force (null cached))
      (let* ((config-path (project-config-file project-root))
             (config (load-config-from-file config-path)))
        (setf (gethash project-root *project-configs*) config)
        (log-info "Loaded project configuration for ~A" project-root)))
    (gethash project-root *project-configs*)))

(defun get-project-config-value (project-root key &optional default)
  "Get a configuration value for a specific project."
  (let ((config (load-project-config project-root)))
    (gethash key config default)))

(defun set-project-config-value (project-root key value)
  "Set a configuration value for a specific project."
  (let ((config (load-project-config project-root)))
    (setf (gethash key config) value)))

;;; ----------------------------------------------------------------------------
;;; Default Configuration
;;; ----------------------------------------------------------------------------

(defun default-config ()
  "Return the default configuration."
  (let ((config (make-string-hash-table)))
    ;; LLM settings
    (setf (gethash "llm.engine" config) "ollama")
    (setf (gethash "llm.model" config) "qwen2.5-coder:7b")
    (setf (gethash "llm.host" config) "127.0.0.1")
    (setf (gethash "llm.port" config) "11434")

    ;; Server settings
    (setf (gethash "server.port" config) "7777")
    (setf (gethash "server.host" config) "127.0.0.1")

    ;; Index settings
    (setf (gethash "index.languages" config) "lisp,python,javascript,typescript")
    (setf (gethash "index.exclude" config) "node_modules,.git,dist,build")

    config))

(defun ensure-default-config ()
  "Ensure a default configuration exists if none is loaded."
  (when (null *global-config*)
    (setf *global-config* (default-config))))
