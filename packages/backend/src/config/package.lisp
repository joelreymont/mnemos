;;;; package.lisp
;;;; Package definition for hemis.config

(defpackage :hemis.config
  (:use :cl)
  (:import-from :hemis.core
                #:hemis-config-error
                #:signal-config-error
                #:log-info
                #:log-error
                #:make-string-hash-table)
  (:export
   ;; Configuration loading
   #:load-config
   #:load-project-config
   #:get-config-value
   #:config-exists-p

   ;; Paths
   #:hemis-home-dir
   #:hemis-config-file
   #:hemis-models-dir
   #:hemis-logs-dir
   #:hemis-cache-dir
   #:project-config-file
   #:project-hemis-dir

   ;; Validation
   #:validate-config
   #:config-valid-p))
