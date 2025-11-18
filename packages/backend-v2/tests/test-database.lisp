(in-package #:hemis-v2/tests)

(in-suite database-tests)

(test database-initialization
  (let ((db-path ":memory:"))
    (hemis-v2.notes:init-database db-path)
    (is-true hemis-v2.notes:*db*)
    (hemis-v2.notes:close-database)
    (is-false hemis-v2.notes:*db*)))

(test table-creation
  (hemis-v2.notes:init-database ":memory:")
  (let ((tables (hemis-v2.notes:execute-query
                 "SELECT name FROM sqlite_master WHERE type='table'")))
    (is (member '(:|name| "notes") tables :test #'equal))
    (is (member '(:|name| "note_links") tables :test #'equal))
    (is (member '(:|name| "tags") tables :test #'equal))
    (is (member '(:|name| "note_tags") tables :test #'equal)))
  (hemis-v2.notes:close-database))

(test fts-table-creation
  (hemis-v2.notes:init-database ":memory:")
  (let ((tables (hemis-v2.notes:execute-query
                 "SELECT name FROM sqlite_master WHERE type='table'")))
    (is (member '(:|name| "notes_fts") tables :test #'equal)))
  (hemis-v2.notes:close-database))
