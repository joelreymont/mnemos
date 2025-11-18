(defpackage #:hemis-v2.tags
  (:use #:cl)
  (:import-from #:hemis-v2.notes
                #:*db*
                #:execute-query
                #:execute-single
                #:execute-non-query
                #:last-insert-rowid)
  (:export
   #:create-tag
   #:get-tag
   #:get-tag-by-path
   #:delete-tag
   #:get-tag-tree
   #:parse-tag-path
   #:ensure-tag-hierarchy
   #:add-tag-to-note
   #:remove-tag-from-note
   #:get-note-tags
   #:get-notes-by-tag))

(in-package #:hemis-v2.tags)
