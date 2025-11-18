;;;; environment.lisp
;;;; Environment variable and secrets management for Hemis

(in-package :hemis.config)

;;; ----------------------------------------------------------------------------
;;; Environment Variables
;;; ----------------------------------------------------------------------------

(defun getenv (name &optional default)
  "Get environment variable NAME, or DEFAULT if not set."
  (or (uiop:getenv name) default))

(defun setenv (name value)
  "Set environment variable NAME to VALUE.
   Note: Changes only affect current process."
  (setf (uiop:getenv name) value))

(defun env-or-config (env-name config-key &optional default)
  "Get value from environment variable ENV-NAME, or fall back to config key CONFIG-KEY, or DEFAULT.

   Example:
   (env-or-config \"HEMIS_PORT\" \"server.port\" \"7777\")"
  (or (getenv env-name)
      (get-config-value config-key)
      default))

(defun parse-env-bool (value &optional (default nil))
  "Parse a boolean value from an environment variable.
   Recognizes: true/false, yes/no, 1/0, t/nil (case insensitive)"
  (if (null value)
      default
      (let ((lower (string-downcase (string-trim '(#\Space #\Tab) value))))
        (cond
          ((member lower '("true" "yes" "1" "t") :test #'string=) t)
          ((member lower '("false" "no" "0" "nil") :test #'string=) nil)
          (t default)))))

(defun parse-env-int (value &optional (default 0))
  "Parse an integer value from an environment variable."
  (if (null value)
      default
      (handler-case
          (parse-integer (string-trim '(#\Space #\Tab) value))
        (error () default))))

(defun parse-env-list (value &optional (separator ",") (default nil))
  "Parse a list value from an environment variable.
   Splits by SEPARATOR (default comma)."
  (if (null value)
      default
      (mapcar (lambda (s) (string-trim '(#\Space #\Tab) s))
              (split-string value separator))))

;;; ----------------------------------------------------------------------------
;;; Environment-Based Configuration
;;; ----------------------------------------------------------------------------

(defun load-config-from-env ()
  "Load configuration from environment variables.
   Environment variables should be prefixed with HEMIS_
   Example: HEMIS_SERVER_PORT=8080"
  (let ((config (make-string-hash-table)))
    ;; LLM settings
    (let ((engine (getenv "HEMIS_LLM_ENGINE")))
      (when engine (setf (gethash "llm.engine" config) engine)))
    (let ((model (getenv "HEMIS_LLM_MODEL")))
      (when model (setf (gethash "llm.model" config) model)))
    (let ((host (getenv "HEMIS_LLM_HOST")))
      (when host (setf (gethash "llm.host" config) host)))
    (let ((port (getenv "HEMIS_LLM_PORT")))
      (when port (setf (gethash "llm.port" config) port)))

    ;; Server settings
    (let ((port (getenv "HEMIS_SERVER_PORT")))
      (when port (setf (gethash "server.port" config) port)))
    (let ((host (getenv "HEMIS_SERVER_HOST")))
      (when host (setf (gethash "server.host" config) host)))

    ;; Index settings
    (let ((languages (getenv "HEMIS_INDEX_LANGUAGES")))
      (when languages (setf (gethash "index.languages" config) languages)))
    (let ((exclude (getenv "HEMIS_INDEX_EXCLUDE")))
      (when exclude (setf (gethash "index.exclude" config) exclude)))

    ;; Log settings
    (let ((level (getenv "HEMIS_LOG_LEVEL")))
      (when level (setf (gethash "log.level" config) level)))
    (let ((file (getenv "HEMIS_LOG_FILE")))
      (when file (setf (gethash "log.file" config) file)))

    config))

(defun merge-configs (base overlay)
  "Merge OVERLAY config into BASE config.
   Values in OVERLAY take precedence."
  (let ((result (make-string-hash-table)))
    ;; Copy base
    (maphash (lambda (k v)
               (setf (gethash k result) v))
             base)
    ;; Overlay
    (maphash (lambda (k v)
               (setf (gethash k result) v))
             overlay)
    result))

(defun load-config-with-env (&key (force nil))
  "Load configuration from file and environment variables.
   Environment variables take precedence over file config."
  (when (or force (null *global-config*))
    ;; Load from file first
    (load-config :force force)
    ;; Then merge environment variables
    (let ((env-config (load-config-from-env)))
      (setf *global-config* (merge-configs *global-config* env-config))
      (log-info "Configuration loaded from file and environment")))
  *global-config*)

;;; ----------------------------------------------------------------------------
;;; Secrets Management
;;; ----------------------------------------------------------------------------

(defstruct secret-store
  "Simple secret store using environment variables"
  (secrets (make-string-hash-table) :type hash-table))

(defparameter *secret-store* (make-secret-store)
  "Global secret store")

(defun load-secret (name &key (required nil) (env-var nil))
  "Load a secret from environment variable or secret store.

   Options:
   - required: If true, error if secret not found
   - env-var: Environment variable name (defaults to HEMIS_SECRET_<NAME>)

   Example:
   (load-secret \"api-key\" :required t :env-var \"OPENAI_API_KEY\")"
  (let* ((env-name (or env-var (format nil "HEMIS_SECRET_~A" (string-upcase name))))
         (value (getenv env-name)))
    (cond
      (value
       ;; Store in secret store for caching
       (setf (gethash name (secret-store-secrets *secret-store*)) value)
       value)
      ((gethash name (secret-store-secrets *secret-store*))
       ;; Return cached value
       (gethash name (secret-store-secrets *secret-store*)))
      (required
       (error "Required secret not found: ~A (env: ~A)" name env-name))
      (t
       nil))))

(defun set-secret (name value)
  "Set a secret in the secret store.
   This does NOT set the environment variable, only the in-memory store."
  (setf (gethash name (secret-store-secrets *secret-store*)) value))

(defun get-secret (name &optional default)
  "Get a secret from the secret store."
  (gethash name (secret-store-secrets *secret-store*) default))

(defun clear-secrets ()
  "Clear all secrets from the secret store.
   Use this before shutdown to minimize memory exposure."
  (clrhash (secret-store-secrets *secret-store*))
  (log-info "Secrets cleared from memory"))

(defun secret-exists-p (name)
  "Check if a secret exists in the store."
  (nth-value 1 (gethash name (secret-store-secrets *secret-store*))))

;;; ----------------------------------------------------------------------------
;;; Configuration Validation
;;; ----------------------------------------------------------------------------

(defun validate-config-value (key value spec)
  "Validate a configuration value against a spec.

   Example:
   (validate-config-value \"server.port\" \"8080\" '(:integer :min 1 :max 65535))"
  (multiple-value-bind (valid-p error-msg)
      (validate-input spec value)
    (unless valid-p
      (error "Invalid configuration value for ~A: ~A" key error-msg))
    value))

(defun validate-required-config (keys)
  "Validate that required configuration keys are present.

   Example:
   (validate-required-config '(\"server.port\" \"server.host\"))"
  (dolist (key keys)
    (unless (config-exists-p key)
      (error "Required configuration key missing: ~A" key))))

;;; ----------------------------------------------------------------------------
;;; Configuration Profiles
;;; ----------------------------------------------------------------------------

(defparameter *config-profile* :development
  "Current configuration profile (:development, :staging, :production)")

(defun set-config-profile (profile)
  "Set the configuration profile.
   Profiles: :development, :staging, :production"
  (unless (member profile '(:development :staging :production))
    (error "Invalid config profile: ~A (must be :development, :staging, or :production)" profile))
  (setf *config-profile* profile)
  (log-info "Configuration profile set to ~A" profile))

(defun get-config-profile ()
  "Get the current configuration profile."
  *config-profile*)

(defun load-config-for-profile (profile)
  "Load configuration for a specific profile.
   Loads base config, then profile-specific overrides."
  (set-config-profile profile)
  ;; Load base config
  (load-config-with-env :force t)
  ;; Load profile-specific config if exists
  (let ((profile-config-path (format nil "~A/config.~(~A~).toml"
                                    (hemis-config-dir)
                                    profile)))
    (when (probe-file profile-config-path)
      (let ((profile-config (load-config-from-file profile-config-path)))
        (setf *global-config* (merge-configs *global-config* profile-config))
        (log-info "Loaded profile-specific configuration from ~A" profile-config-path))))
  *global-config*)

;;; ----------------------------------------------------------------------------
;;; Initialization
;;; ----------------------------------------------------------------------------

(defun initialize-config ()
  "Initialize configuration system.
   Detects profile from HEMIS_ENV and loads config accordingly."
  (let ((env (getenv "HEMIS_ENV" "development")))
    (let ((profile (cond
                     ((string-equal env "production") :production)
                     ((string-equal env "staging") :staging)
                     (t :development))))
      (load-config-for-profile profile)))
  (log-info "Configuration system initialized"))
