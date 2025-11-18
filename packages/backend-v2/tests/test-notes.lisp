(in-package #:hemis-v2/tests)

(in-suite note-tests)

(test create-note
  (hemis-v2.notes:init-database ":memory:")
  (let ((note (hemis-v2.notes:create-note
               :title "Test Note"
               :content "This is a test note")))
    (is (typep note 'hemis-v2.notes:note))
    (is (= 1 (hemis-v2.notes:note-id note)))
    (is (string= "Test Note" (hemis-v2.notes:note-title note)))
    (is (string= "This is a test note" (hemis-v2.notes:note-content note))))
  (hemis-v2.notes:close-database))

(test get-note
  (hemis-v2.notes:init-database ":memory:")
  (let* ((created (hemis-v2.notes:create-note
                   :title "Get Test"
                   :content "Testing get"))
         (retrieved (hemis-v2.notes:get-note (hemis-v2.notes:note-id created))))
    (is (= (hemis-v2.notes:note-id created) (hemis-v2.notes:note-id retrieved)))
    (is (string= (hemis-v2.notes:note-title created) (hemis-v2.notes:note-title retrieved))))
  (hemis-v2.notes:close-database))

(test update-note
  (hemis-v2.notes:init-database ":memory:")
  (let* ((note (hemis-v2.notes:create-note
                :title "Original"
                :content "Original content"))
         (updated (hemis-v2.notes:update-note
                   (hemis-v2.notes:note-id note)
                   :title "Updated"
                   :content "Updated content")))
    (is (string= "Updated" (hemis-v2.notes:note-title updated)))
    (is (string= "Updated content" (hemis-v2.notes:note-content updated))))
  (hemis-v2.notes:close-database))

(test delete-note
  (hemis-v2.notes:init-database ":memory:")
  (let ((note (hemis-v2.notes:create-note
               :title "To Delete"
               :content "Will be deleted")))
    (hemis-v2.notes:delete-note (hemis-v2.notes:note-id note))
    (is-false (hemis-v2.notes:get-note (hemis-v2.notes:note-id note))))
  (hemis-v2.notes:close-database))

(test list-notes
  (hemis-v2.notes:init-database ":memory:")
  (hemis-v2.notes:create-note :title "Note 1" :content "Content 1")
  (hemis-v2.notes:create-note :title "Note 2" :content "Content 2")
  (hemis-v2.notes:create-note :title "Note 3" :content "Content 3")
  (let ((notes (hemis-v2.notes:list-notes)))
    (is (= 3 (length notes))))
  (hemis-v2.notes:close-database))

(test note-with-ast
  (hemis-v2.notes:init-database ":memory:")
  (let ((note (hemis-v2.notes:create-note
               :title "AST Note"
               :content "Note with AST"
               :file-path "/test/file.js"
               :ast-node-id "node-123"
               :ast-node-type "function"
               :ast-node-range '(:start (:line 1 :column 0)
                                 :end (:line 10 :column 0)))))
    (is (string= "/test/file.js" (hemis-v2.notes:note-file-path note)))
    (is (string= "node-123" (hemis-v2.notes:note-ast-node-id note)))
    (is (string= "function" (hemis-v2.notes:note-ast-node-type note))))
  (hemis-v2.notes:close-database))

(test reattach-notes-to-file
  (hemis-v2.notes:init-database ":memory:")
  (let ((note (hemis-v2.notes:create-note
               :title "Reattach Test"
               :content "Test reattachment"
               :file-path "/test/file.js"
               :ast-node-id "node-456")))
    (hemis-v2.notes:reattach-notes-to-file "node-456" "/test/file.js")
    (let ((updated (hemis-v2.notes:get-note (hemis-v2.notes:note-id note))))
      (is (string= "/test/file.js" (hemis-v2.notes:note-file-path updated)))
      (is-false (hemis-v2.notes:note-ast-node-id updated))))
  (hemis-v2.notes:close-database))
