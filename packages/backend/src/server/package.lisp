;;;; package.lisp
;;;; Package definition for hemis.server

(defpackage :hemis.server
  (:use :cl)
  (:import-from :hemis.core
                #:log-info
                #:log-error)
  (:import-from :hemis.tools
                #:call-tool
                #:list-tools)
  (:export
   ;; Server control
   #:start-server
   #:stop-server
   #:server-running-p

   ;; Request handling
   #:handle-request
   #:make-response))
