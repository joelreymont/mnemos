(in-package #:hemis-v2/tests)

(def-suite api-tests
  :description "API endpoint tests"
  :in hemis-v2-tests)

(in-suite api-tests)

(test notes-create-api
  (hemis-v2.notes:init-database ":memory:")
  (let ((params (make-hash-table :test 'equal)))
    (setf (gethash "title" params) "Test Note")
    (setf (gethash "content" params) "Test content")
    (setf (gethash "color" params) "#FF0000")
    (let ((result (hemis-v2.api:notes-create params)))
      (is (getf result :success))
      (is (getf (getf result :note) :id))
      (is (string= "Test Note" (getf (getf result :note) :title)))))
  (hemis-v2.notes:close-database))

(test notes-list-api
  (hemis-v2.notes:init-database ":memory:")
  (let ((params (make-hash-table :test 'equal)))
    (setf (gethash "title" params) "Note 1")
    (setf (gethash "content" params) "Content 1")
    (hemis-v2.api:notes-create params)
    (setf (gethash "title" params) "Note 2")
    (setf (gethash "content" params) "Content 2")
    (hemis-v2.api:notes-create params)
    (let ((params2 (make-hash-table :test 'equal)))
      (let ((result (hemis-v2.api:notes-list params2)))
        (is (getf result :success))
        (is (= 2 (getf result :total))))))
  (hemis-v2.notes:close-database))

(test search-notes-api
  (hemis-v2.notes:init-database ":memory:")
  (let ((params (make-hash-table :test 'equal)))
    (setf (gethash "title" params) "JavaScript Guide")
    (setf (gethash "content" params) "Learn JavaScript")
    (hemis-v2.api:notes-create params)
    (setf (gethash "title" params) "Python Tutorial")
    (setf (gethash "content" params) "Learn Python")
    (hemis-v2.api:notes-create params)
    (let ((search-params (make-hash-table :test 'equal)))
      (setf (gethash "q" search-params) "JavaScript")
      (let ((result (hemis-v2.api:search-notes search-params)))
        (is (getf result :success))
        (is (>= (getf result :total) 1)))))
  (hemis-v2.notes:close-database))

(test ast-parse-api
  (let ((params (make-hash-table :test 'equal))
        (test-file "/tmp/hemis-test.js"))
    (with-open-file (stream test-file
                            :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
      (write-line "function test() { return 42; }" stream))
    (setf (gethash "file_path" params) test-file)
    (setf (gethash "language" params) "javascript")
    (let ((result (hemis-v2.api:ast-parse params)))
      (is (getf result :success))
      (is (getf result :ast))
      (is (string= "program" (getf (getf result :ast) :type))))
    (delete-file test-file)))

(test tags-create-api
  (hemis-v2.notes:init-database ":memory:")
  (let ((params (make-hash-table :test 'equal)))
    (setf (gethash "path" params) "architecture/frontend")
    (let ((result (hemis-v2.api:tags-create params)))
      (is (getf result :success))
      (is (getf result :tag))))
  (hemis-v2.notes:close-database))

(test tags-tree-api
  (hemis-v2.notes:init-database ":memory:")
  (let ((params (make-hash-table :test 'equal)))
    (setf (gethash "path" params) "parent/child")
    (hemis-v2.api:tags-create params)
    (let ((params2 (make-hash-table :test 'equal)))
      (let ((result (hemis-v2.api:tags-tree params2)))
        (is (getf result :success))
        (is (getf result :tree)))))
  (hemis-v2.notes:close-database))
