;;;; package.lisp
;;;; Package definition for hemis.index

(defpackage :hemis.index
  (:use :cl)
  (:import-from :hemis.core
                #:project
                #:file-info
                #:symbol-info
                #:reference
                #:note
                #:make-project
                #:make-file-info
                #:make-symbol-info
                #:make-reference
                #:make-note
                #:hemis-index-error
                #:signal-index-error
                #:log-info
                #:log-error
                #:make-string-hash-table)
  (:export
   ;; Project management
   #:create-project
   #:load-project
   #:save-project
   #:project-exists-p
   #:index-project
   #:reindex-project
   #:current-project

   ;; File scanning
   #:scan-directory
   #:scan-file
   #:should-index-file-p
   #:extract-symbols-from-file

   ;; Symbol graph
   #:add-symbol
   #:lookup-symbol
   #:find-usages
   #:find-definition
   #:symbols-by-kind
   #:all-symbols

   ;; Notes
   #:add-note
   #:find-note
   #:find-notes-for-location
   #:update-note))
