(defpackage #:hemis-v2.notes
  (:use #:cl)
  (:import-from #:cl-sqlite)
  (:import-from #:jonathan)
  (:import-from #:local-time)
  (:import-from #:alexandria)
  (:export
   #:init-database
   #:close-database
   #:with-database

   #:create-note
   #:get-note
   #:update-note
   #:delete-note
   #:list-notes
   #:get-backlinks

   #:create-link
   #:delete-link
   #:get-links
   #:update-note-links

   #:search-notes
   #:rebuild-fts-index

   #:note
   #:note-id
   #:note-title
   #:note-content
   #:note-created-at
   #:note-updated-at
   #:note-file-path
   #:note-ast-node-id
   #:note-ast-node-type
   #:note-ast-node-range
   #:note-color))

(in-package #:hemis-v2.notes)
