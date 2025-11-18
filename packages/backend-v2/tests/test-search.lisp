(in-package #:hemis-v2/tests)

(in-suite search-tests)

(test search-notes-basic
  (hemis-v2.notes:init-database ":memory:")
  (hemis-v2.notes:create-note :title "JavaScript Guide" :content "Learn JavaScript basics")
  (hemis-v2.notes:create-note :title "Python Tutorial" :content "Python programming guide")
  (hemis-v2.notes:create-note :title "Lisp Notes" :content "Common Lisp examples")
  (let ((results (hemis-v2.notes:search-notes "JavaScript")))
    (is (>= (length results) 1))
    (is (search "JavaScript" (hemis-v2.notes:note-title (first results)))))
  (hemis-v2.notes:close-database))

(test search-with-limit
  (hemis-v2.notes:init-database ":memory:")
  (dotimes (i 10)
    (hemis-v2.notes:create-note
     :title (format nil "Test ~A" i)
     :content "Test content"))
  (let ((results (hemis-v2.notes:search-notes "Test" :limit 5)))
    (is (<= (length results) 5)))
  (hemis-v2.notes:close-database))

(test get-search-suggestions
  (hemis-v2.notes:init-database ":memory:")
  (hemis-v2.notes:create-note :title "Architecture Overview" :content "System architecture")
  (hemis-v2.notes:create-note :title "Architecture Patterns" :content "Design patterns")
  (let ((suggestions (hemis-v2.notes:get-search-suggestions "Arch" :limit 10)))
    (is (>= (length suggestions) 2)))
  (hemis-v2.notes:close-database))

(test rebuild-fts-index
  (hemis-v2.notes:init-database ":memory:")
  (hemis-v2.notes:create-note :title "Test" :content "Test content")
  (hemis-v2.notes:rebuild-fts-index)
  (let ((results (hemis-v2.notes:search-notes "Test")))
    (is (>= (length results) 1)))
  (hemis-v2.notes:close-database))
