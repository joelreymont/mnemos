;;;; package.lisp
;;;; Package definition for hemis.storage

(defpackage :hemis.storage
  (:use :cl)
  (:import-from :hemis.core
                #:log-info
                #:log-error
                #:log-warn)
  (:export
   ;; Database connection
   #:*db-path*
   #:with-db
   #:initialize-db

   ;; Notes operations
   #:create-note
   #:update-note
   #:delete-note
   #:get-note
   #:list-notes
   #:search-notes
   #:get-backlinks
   #:update-note-title

   ;; Tag operations
   #:parse-tags
   #:get-or-create-tag

   ;; Link operations
   #:extract-note-links
   #:update-note-links))
