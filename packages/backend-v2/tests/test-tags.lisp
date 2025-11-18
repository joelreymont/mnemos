(in-package #:hemis-v2/tests)

(in-suite tag-tests)

(test parse-tag-path
  (let ((segments (hemis-v2.tags:parse-tag-path "architecture/frontend/components")))
    (is (= 3 (length segments)))
    (is (string= "architecture" (first segments)))
    (is (string= "frontend" (second segments)))
    (is (string= "components" (third segments)))))

(test create-tag
  (hemis-v2.notes:init-database ":memory:")
  (let ((tag (hemis-v2.tags:create-tag "test")))
    (is (getf tag :|id|))
    (is (string= "test" (getf tag :|path|)))
    (is (= 1 (getf tag :|level|))))
  (hemis-v2.notes:close-database))

(test create-hierarchical-tag
  (hemis-v2.notes:init-database ":memory:")
  (let ((tag (hemis-v2.tags:ensure-tag-hierarchy "parent/child/grandchild")))
    (is (string= "parent/child/grandchild" (getf tag :|path|)))
    (is (= 3 (getf tag :|level|))))
  (let ((parent (hemis-v2.tags:get-tag-by-path "parent")))
    (is (getf parent :|id|))
    (is (= 1 (getf parent :|level|))))
  (hemis-v2.notes:close-database))

(test add-tag-to-note
  (hemis-v2.notes:init-database ":memory:")
  (let ((note (hemis-v2.notes:create-note :title "Tagged" :content "Content")))
    (hemis-v2.tags:add-tag-to-note (hemis-v2.notes:note-id note) "test/tag")
    (let ((tags (hemis-v2.tags:get-note-tags (hemis-v2.notes:note-id note))))
      (is (>= (length tags) 1))
      (is (string= "test/tag" (getf (first tags) :|path|)))))
  (hemis-v2.notes:close-database))

(test get-notes-by-tag
  (hemis-v2.notes:init-database ":memory:")
  (let* ((note1 (hemis-v2.notes:create-note :title "Note 1" :content "Content 1"))
         (note2 (hemis-v2.notes:create-note :title "Note 2" :content "Content 2"))
         (tag (hemis-v2.tags:create-tag "common")))
    (hemis-v2.tags:add-tag-to-note (hemis-v2.notes:note-id note1) "common")
    (hemis-v2.tags:add-tag-to-note (hemis-v2.notes:note-id note2) "common")
    (let ((notes (hemis-v2.tags:get-notes-by-tag (getf tag :|id|))))
      (is (= 2 (length notes)))))
  (hemis-v2.notes:close-database))

(test get-tag-tree
  (hemis-v2.notes:init-database ":memory:")
  (hemis-v2.tags:ensure-tag-hierarchy "root/child1/grandchild")
  (hemis-v2.tags:ensure-tag-hierarchy "root/child2")
  (let ((tree (hemis-v2.tags:get-tag-tree)))
    (is (>= (length tree) 1)))
  (hemis-v2.notes:close-database))
