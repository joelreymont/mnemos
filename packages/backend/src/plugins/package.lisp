(defpackage #:hemis.plugins
  (:use #:cl #:hemis.core)
  (:export
   ;; Plugin registry
   #:register-plugin
   #:unregister-plugin
   #:list-plugins
   #:find-plugin
   #:plugin-registered-p

   ;; Plugin lifecycle
   #:load-plugin
   #:unload-plugin
   #:reload-plugin
   #:enable-plugin
   #:disable-plugin

   ;; Data structures
   #:plugin
   #:make-plugin
   #:plugin-name
   #:plugin-version
   #:plugin-description
   #:plugin-author
   #:plugin-enabled
   #:plugin-hooks
   #:plugin-load-function
   #:plugin-unload-function

   ;; Hook system
   #:register-hook
   #:unregister-hook
   #:run-hooks
   #:add-hook-function
   #:remove-hook-function

   ;; Plugin discovery
   #:discover-plugins
   #:load-plugins-from-directory

   ;; API for plugins
   #:define-plugin
   #:plugin-api-version))
