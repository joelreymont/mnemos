(defpackage #:hemis-v2.ast
  (:use #:cl)
  (:import-from #:hemis-v2.notes
                #:get-notes-by-ast-node
                #:reattach-notes-to-file)
  (:export
   #:parse-file
   #:parse-string
   #:get-node-at-position
   #:get-node-range
   #:get-node-type
   #:get-node-children
   #:track-node
   #:untrack-node
   #:get-tracked-nodes
   #:attach-note-to-node
   #:detach-note-from-node
   #:handle-node-deletion
   #:ast-node
   #:ast-node-id
   #:ast-node-type
   #:ast-node-range
   #:ast-node-text
   #:ast-node-children))

(in-package #:hemis-v2.ast)
