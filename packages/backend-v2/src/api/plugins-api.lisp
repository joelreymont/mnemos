;;;; Plugins API
;;;;
;;;; HTTP API for plugin management

(in-package #:hemis-v2/api)

(defun handle-plugins-list ()
  "List all registered plugins"
  (hemis-v2/plugins:list-plugins))

(defun handle-plugins-info (params)
  "Get detailed information about a plugin"
  (let ((plugin-name (intern (cdr (assoc :name params)) :keyword)))
    (handler-case
        (hemis-v2/plugins:plugin-info plugin-name)
      (hemis-v2/plugins:plugin-not-found (e)
        (error 'hemis-v2/core:validation-error
               :message (format nil "~A" e))))))

(defun handle-plugins-enable (params)
  "Enable a plugin"
  (let ((plugin-name (intern (cdr (assoc :name params)) :keyword)))
    (handler-case
        (progn
          (hemis-v2/plugins:enable-plugin plugin-name)
          (list :success t :plugin plugin-name))
      (hemis-v2/plugins:plugin-not-found (e)
        (error 'hemis-v2/core:validation-error
               :message (format nil "~A" e))))))

(defun handle-plugins-disable (params)
  "Disable a plugin"
  (let ((plugin-name (intern (cdr (assoc :name params)) :keyword)))
    (handler-case
        (progn
          (hemis-v2/plugins:disable-plugin plugin-name)
          (list :success t :plugin plugin-name))
      (hemis-v2/plugins:plugin-not-found (e)
        (error 'hemis-v2/core:validation-error
               :message (format nil "~A" e))))))

(defun handle-plugins-load (params)
  "Load a plugin from file"
  (let ((filepath (cdr (assoc :filepath params))))
    (handler-case
        (let ((plugin-name (hemis-v2/plugins:load-plugin-from-file filepath)))
          (list :success t :plugin plugin-name :filepath filepath))
      (hemis-v2/plugins:plugin-load-error (e)
        (error 'hemis-v2/core:validation-error
               :message (format nil "~A" e))))))

(defun handle-plugins-reload (params)
  "Reload a plugin from file"
  (let ((plugin-name (intern (cdr (assoc :name params)) :keyword))
        (filepath (cdr (assoc :filepath params))))
    (handler-case
        (progn
          (hemis-v2/plugins:reload-plugin plugin-name filepath)
          (list :success t :plugin plugin-name))
      (hemis-v2/plugins:plugin-load-error (e)
        (error 'hemis-v2/core:validation-error
               :message (format nil "~A" e))))))

(defun handle-plugins-hooks ()
  "List all registered hooks"
  (hemis-v2/plugins:list-hooks))

(defun handle-plugins-commands ()
  "List all registered commands"
  (hemis-v2/plugins:list-commands))

(defun handle-plugins-execute-command (params)
  "Execute a plugin command"
  (let ((command-name (cdr (assoc :command params)))
        (args (cdr (assoc :args params))))
    (handler-case
        (let ((result (apply #'hemis-v2/plugins:execute-command
                           command-name
                           (or args '()))))
          (list :success t :result result))
      (hemis-v2/plugins:command-error (e)
        (error 'hemis-v2/core:validation-error
               :message (format nil "~A" e))))))

(defun handle-plugins-discover ()
  "Discover available plugins"
  (let ((plugins (hemis-v2/plugins:discover-plugins)))
    (mapcar #'namestring plugins)))

(defun handle-plugins-config-get (params)
  "Get plugin configuration"
  (let ((plugin-name (intern (cdr (assoc :name params)) :keyword))
        (key (intern (cdr (assoc :key params)) :keyword)))
    (list :value (hemis-v2/plugins:get-plugin-config plugin-name key))))

(defun handle-plugins-config-set (params)
  "Set plugin configuration"
  (let ((plugin-name (intern (cdr (assoc :name params)) :keyword))
        (key (intern (cdr (assoc :key params)) :keyword))
        (value (cdr (assoc :value params))))
    (hemis-v2/plugins:set-plugin-config plugin-name key value)
    (list :success t)))

;;; Plugin endpoints are registered in server.lisp via handle-rpc-request
