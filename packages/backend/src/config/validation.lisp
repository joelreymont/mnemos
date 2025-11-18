;;;; validation.lisp
;;;; Configuration validation for Hemis

(in-package :hemis.config)

;;; ----------------------------------------------------------------------------
;;; Validation Rules
;;; ----------------------------------------------------------------------------

(defparameter *required-keys*
  '("llm.engine" "llm.model" "server.port")
  "List of required configuration keys.")

(defparameter *valid-llm-engines*
  '("ollama" "llama-cpp" "mlx")
  "List of valid LLM engine types.")

;;; ----------------------------------------------------------------------------
;;; Validation Functions
;;; ----------------------------------------------------------------------------

(defun validate-required-keys (config)
  "Check that all required keys are present in the configuration."
  (loop for key in *required-keys*
        unless (gethash key config)
          collect key into missing
        finally (return (if missing
                            (values nil (format nil "Missing required keys: ~{~A~^, ~}" missing))
                            (values t nil)))))

(defun validate-llm-engine (config)
  "Validate the LLM engine configuration."
  (let ((engine (gethash "llm.engine" config)))
    (if (member engine *valid-llm-engines* :test #'string=)
        (values t nil)
        (values nil (format nil "Invalid LLM engine: ~A (must be one of: ~{~A~^, ~})"
                            engine *valid-llm-engines*)))))

(defun validate-port (config key)
  "Validate that a port number is valid."
  (let ((port-str (gethash key config)))
    (when port-str
      (handler-case
          (let ((port (parse-integer port-str)))
            (if (and (>= port 1) (<= port 65535))
                (values t nil)
                (values nil (format nil "Port ~A out of range (1-65535)" port))))
        (error ()
          (values nil (format nil "Invalid port number: ~A" port-str)))))))

(defun validate-paths (config)
  "Validate that required paths exist and are accessible."
  ;; For now, just check that model directory is writable if specified
  (let ((models-dir (or (gethash "paths.models" config)
                        (namestring (hemis-models-dir)))))
    (handler-case
        (progn
          (ensure-directories-exist (uiop:ensure-directory-pathname models-dir))
          (values t nil))
      (error (e)
        (values nil (format nil "Cannot access models directory ~A: ~A" models-dir e))))))

;;; ----------------------------------------------------------------------------
;;; Main Validation
;;; ----------------------------------------------------------------------------

(defun validate-config (&optional (config *global-config*))
  "Validate a configuration. Returns (values valid-p error-message)."
  (unless config
    (return-from validate-config (values nil "No configuration loaded")))

  (multiple-value-bind (valid err)
      (validate-required-keys config)
    (unless valid
      (return-from validate-config (values nil err))))

  (multiple-value-bind (valid err)
      (validate-llm-engine config)
    (unless valid
      (return-from validate-config (values nil err))))

  (multiple-value-bind (valid err)
      (validate-port config "server.port")
    (unless valid
      (return-from validate-config (values nil err))))

  (when (gethash "llm.port" config)
    (multiple-value-bind (valid err)
        (validate-port config "llm.port")
      (unless valid
        (return-from validate-config (values nil err)))))

  (multiple-value-bind (valid err)
      (validate-paths config)
    (unless valid
      (return-from validate-config (values nil err))))

  (values t nil))

(defun config-valid-p (&optional (config *global-config*))
  "Check if a configuration is valid (returns boolean)."
  (multiple-value-bind (valid _err)
      (validate-config config)
    (declare (ignore _err))
    valid))

;;; ----------------------------------------------------------------------------
;;; Validation Error Reporting
;;; ----------------------------------------------------------------------------

(defun validate-and-report (config &optional (stream *error-output*))
  "Validate a configuration and report errors to STREAM."
  (multiple-value-bind (valid err)
      (validate-config config)
    (if valid
        (format stream "Configuration is valid.~%")
        (format stream "Configuration error: ~A~%" err))
    valid))
