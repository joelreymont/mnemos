;;;; package.lisp
;;;; Package definition for hemis.tools

(defpackage :hemis.tools
  (:use :cl)
  (:import-from :hemis.core
                #:log-info
                #:log-error)
  (:import-from :hemis.index
                #:lookup-symbol
                #:find-usages
                #:find-definition
                #:current-project
                #:all-symbols)
  (:export
   ;; Tool registry
   #:register-tool
   #:get-tool
   #:list-tools
   #:call-tool

   ;; Code tools
   #:tool-find-definition
   #:tool-find-usages
   #:tool-list-symbols

   ;; Index tools
   #:tool-index-project
   #:tool-search-code))
