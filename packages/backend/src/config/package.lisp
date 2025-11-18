;;;; package.lisp
;;;; Package definition for hemis.config

(defpackage :hemis.config
  (:use :cl)
  (:import-from :hemis.core
                #:hemis-config-error
                #:signal-config-error
                #:log-info
                #:log-error
                #:make-string-hash-table
                #:validate-input
                #:split-string)
  (:export
   ;; Configuration loading
   #:load-config
   #:load-project-config
   #:get-config-value
   #:config-exists-p

   ;; Environment variables
   #:getenv
   #:setenv
   #:env-or-config
   #:parse-env-bool
   #:parse-env-int
   #:parse-env-list
   #:load-config-from-env
   #:load-config-with-env

   ;; Secrets management
   #:load-secret
   #:set-secret
   #:get-secret
   #:clear-secrets
   #:secret-exists-p

   ;; Configuration validation
   #:validate-config-value
   #:validate-required-config

   ;; Configuration profiles
   #:set-config-profile
   #:get-config-profile
   #:load-config-for-profile
   #:initialize-config

   ;; Paths
   #:hemis-home-dir
   #:hemis-config-file
   #:hemis-config-dir
   #:hemis-models-dir
   #:hemis-logs-dir
   #:hemis-cache-dir
   #:project-config-file
   #:project-hemis-dir

   ;; Validation
   #:validate-config
   #:config-valid-p))
