(defpackage #:hemis-v2.config
  (:use #:cl)
  (:export
   ;; Configuration access
   #:get-config
   #:set-config
   #:config-value

   ;; Configuration loading
   #:load-configuration
   #:reload-configuration
   #:save-configuration

   ;; Configuration paths
   #:*config-paths*
   #:user-config-path
   #:system-config-path

   ;; Default values
   #:*default-config*
   #:get-default

   ;; Configuration sections
   #:server-config
   #:database-config
   #:logging-config
   #:ui-config
   #:performance-config))

(in-package #:hemis-v2.config)

;;; Configuration Storage

(defparameter *config* nil
  "Current configuration (merged from all sources)")

(defparameter *config-paths*
  (list
   (merge-pathnames ".config/hemis/config.json" (user-homedir-pathname))
   (pathname "/etc/hemis/config.json"))
  "List of configuration file paths to check (in priority order)")

(defparameter *default-config*
  '((:server . ((:port . 7777)
                (:host . "localhost")
                (:max-connections . 100)
                (:request-timeout . 30)))
    (:database . ((:path . "~/.hemis/hemis.db")
                  (:backup-interval . 3600)
                  (:backup-count . 7)
                  (:wal-mode . t)))
    (:logging . ((:level . "info")
                 (:file . "~/.hemis/logs/hemis.log")
                 (:max-size . 10485760)  ; 10 MB
                 (:max-files . 5)
                 (:format . "text")))
    (:ui . ((:theme . "dark")
            (:monaco-theme . "vs-dark")
            (:font-size . 14)
            (:auto-save . t)
            (:auto-save-interval . 5)))
    (:performance . ((:cache-size . 1000)
                     (:parse-timeout . 5000)
                     (:max-note-size . 1048576)  ; 1 MB
                     (:enable-caching . t))))
  "Default configuration values")

;;; Path Helpers

(defun expand-path (path)
  "Expand ~/ in paths to home directory"
  (if (and (stringp path) (> (length path) 0) (char= (char path 0) #\~))
      (namestring (merge-pathnames (subseq path 2) (user-homedir-pathname)))
      path))

(defun user-config-path ()
  "Get the user configuration file path"
  (first *config-paths*))

(defun system-config-path ()
  "Get the system configuration file path"
  (second *config-paths*))

;;; Configuration Loading

(defun load-json-file (path)
  "Load and parse a JSON configuration file"
  (when (probe-file path)
    (handler-case
        (with-open-file (stream path :direction :input)
          (let ((json-string (make-string (file-length stream))))
            (read-sequence json-string stream)
            (jonathan:parse json-string :as :alist)))
      (error (e)
        (format *error-output* "Warning: Failed to load config from ~A: ~A~%" path e)
        nil))))

(defun merge-configs (base override)
  "Merge two configuration alists, with override taking precedence"
  (let ((result (copy-alist base)))
    (dolist (item override)
      (let ((existing (assoc (car item) result)))
        (if existing
            ;; If both values are alists, merge recursively
            (if (and (consp (cdr existing)) (consp (cdr item)))
                (setf (cdr existing) (merge-configs (cdr existing) (cdr item)))
                (setf (cdr existing) (cdr item)))
            ;; Otherwise, add the new item
            (push item result))))
    result))

(defun load-environment-overrides ()
  "Load configuration overrides from environment variables"
  (let ((overrides nil))

    ;; Server configuration
    (when (uiop:getenv "HEMIS_PORT")
      (let ((port (parse-integer (uiop:getenv "HEMIS_PORT") :junk-allowed t)))
        (when port
          (push (cons :server (list (cons :port port))) overrides))))

    (when (uiop:getenv "HEMIS_HOST")
      (push (cons :server (list (cons :host (uiop:getenv "HEMIS_HOST")))) overrides))

    ;; Database configuration
    (when (uiop:getenv "HEMIS_DB")
      (push (cons :database (list (cons :path (uiop:getenv "HEMIS_DB")))) overrides))

    ;; Logging configuration
    (when (uiop:getenv "HEMIS_LOG_LEVEL")
      (push (cons :logging (list (cons :level (uiop:getenv "HEMIS_LOG_LEVEL")))) overrides))

    (when (uiop:getenv "HEMIS_LOG_FILE")
      (push (cons :logging (list (cons :file (uiop:getenv "HEMIS_LOG_FILE")))) overrides))

    ;; Static directory
    (when (uiop:getenv "HEMIS_STATIC")
      (push (cons :server (list (cons :static-dir (uiop:getenv "HEMIS_STATIC")))) overrides))

    overrides))

(defun load-configuration (&key force)
  "Load configuration from all sources (defaults → system → user → environment).
   If force is true, reload even if already loaded."
  (when (or force (null *config*))
    ;; Start with defaults
    (setf *config* (copy-tree *default-config*))

    ;; Load system config
    (let ((system-config (load-json-file (system-config-path))))
      (when system-config
        (setf *config* (merge-configs *config* system-config))
        (format t "Loaded system config from ~A~%" (system-config-path))))

    ;; Load user config
    (let ((user-config (load-json-file (user-config-path))))
      (when user-config
        (setf *config* (merge-configs *config* user-config))
        (format t "Loaded user config from ~A~%" (user-config-path))))

    ;; Apply environment overrides
    (let ((env-overrides (load-environment-overrides)))
      (dolist (override env-overrides)
        (setf *config* (merge-configs *config* (list override)))))

    (format t "Configuration loaded~%")
    *config*))

(defun reload-configuration ()
  "Reload configuration from all sources"
  (load-configuration :force t))

(defun save-configuration (&optional (path (user-config-path)))
  "Save current configuration to a file"
  (ensure-directories-exist path)
  (with-open-file (stream path
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (write-string (jonathan:to-json *config* :from :alist) stream))
  (format t "Configuration saved to ~A~%" path))

;;; Configuration Access

(defun get-config (section &optional key)
  "Get a configuration value. If key is nil, returns the entire section."
  (unless *config*
    (load-configuration))

  (let ((section-config (cdr (assoc section *config*))))
    (if key
        (cdr (assoc key section-config))
        section-config)))

(defun set-config (section key value)
  "Set a configuration value"
  (unless *config*
    (load-configuration))

  (let ((section-alist (assoc section *config*)))
    (if section-alist
        (let ((key-pair (assoc key (cdr section-alist))))
          (if key-pair
              (setf (cdr key-pair) value)
              (push (cons key value) (cdr section-alist))))
        (push (cons section (list (cons key value))) *config*)))
  value)

(defun config-value (section key &optional default)
  "Get a configuration value with optional default"
  (or (get-config section key) default))

(defun get-default (section key)
  "Get the default value for a configuration key"
  (let ((section-config (cdr (assoc section *default-config*))))
    (cdr (assoc key section-config))))

;;; Convenience Functions for Common Config Sections

(defun server-config (&optional key)
  "Get server configuration"
  (if key
      (get-config :server key)
      (get-config :server)))

(defun database-config (&optional key)
  "Get database configuration"
  (if key
      (get-config :database key)
      (get-config :database)))

(defun logging-config (&optional key)
  "Get logging configuration"
  (if key
      (get-config :logging key)
      (get-config :logging)))

(defun ui-config (&optional key)
  "Get UI configuration"
  (if key
      (get-config :ui key)
      (get-config :ui)))

(defun performance-config (&optional key)
  "Get performance configuration"
  (if key
      (get-config :performance key)
      (get-config :performance)))

;;; Example Configuration File (~/.config/hemis/config.json)
;;;
;;; {
;;;   "server": {
;;;     "port": 8080,
;;;     "host": "0.0.0.0",
;;;     "maxConnections": 200
;;;   },
;;;   "database": {
;;;     "path": "/var/lib/hemis/hemis.db",
;;;     "backupInterval": 7200,
;;;     "backupCount": 10
;;;   },
;;;   "logging": {
;;;     "level": "debug",
;;;     "file": "/var/log/hemis/hemis.log",
;;;     "format": "json"
;;;   },
;;;   "ui": {
;;;     "theme": "light",
;;;     "fontSize": 16
;;;   },
;;;   "performance": {
;;;     "cacheSize": 5000,
;;;     "enableCaching": true
;;;   }
;;; }
;;;
;;; Example usage:
;;;
;;; ;; Load configuration
;;; (load-configuration)
;;;
;;; ;; Get values
;;; (server-config :port)          ; => 7777
;;; (database-config :path)         ; => "~/.hemis/hemis.db"
;;; (logging-config :level)         ; => "info"
;;;
;;; ;; Set values
;;; (set-config :server :port 8080)
;;; (save-configuration)
;;;
;;; ;; Reload after manual edit
;;; (reload-configuration)
