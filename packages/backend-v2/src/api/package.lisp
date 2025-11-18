(defpackage #:hemis-v2.api
  (:use #:cl)
  (:import-from #:hemis-v2.notes)
  (:import-from #:hemis-v2.tags)
  (:import-from #:hemis-v2.ast)
  (:import-from #:jonathan)
  (:export
   #:handle-rpc-request
   #:handle-request
   #:start-server
   #:stop-server

   #:notes-create
   #:notes-get
   #:notes-update
   #:notes-delete
   #:notes-list
   #:notes-backlinks

   #:ast-parse
   #:ast-node-info

   #:tags-create
   #:tags-tree
   #:tags-notes

   #:search-notes))

(in-package #:hemis-v2.api)
