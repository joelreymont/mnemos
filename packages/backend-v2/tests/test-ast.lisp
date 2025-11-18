(in-package #:hemis-v2/tests)

(in-suite note-tests)

(test note-ast-attachment
  (hemis-v2.notes:init-database ":memory:")
  (let ((note (hemis-v2.notes:create-note
               :title "Function Note"
               :content "Describes calculateTotal function"
               :file-path "/src/utils.js"
               :ast-node-id "func-calc-total"
               :ast-node-type "function_declaration"
               :ast-node-range '(:start (:line 10 :column 0)
                                 :end (:line 25 :column 1)))))
    (is (string= "func-calc-total" (hemis-v2.notes:note-ast-node-id note)))
    (is (string= "function_declaration" (hemis-v2.notes:note-ast-node-type note)))
    (is (hemis-v2.notes:note-ast-node-range note)))
  (hemis-v2.notes:close-database))

(test get-notes-by-ast-node
  (hemis-v2.notes:init-database ":memory:")
  (hemis-v2.notes:create-note
   :title "Note 1"
   :content "First note"
   :ast-node-id "node-123")
  (hemis-v2.notes:create-note
   :title "Note 2"
   :content "Second note"
   :ast-node-id "node-123")
  (let ((notes (hemis-v2.notes:get-notes-by-ast-node "node-123")))
    (is (= 2 (length notes))))
  (hemis-v2.notes:close-database))
