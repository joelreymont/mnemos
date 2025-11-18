(in-package #:hemis-v2.tags)

(defun get-notes-by-tag (tag-id &key include-children)
  "Get all notes with a specific tag"
  (if include-children
      (let ((tag-ids (cons tag-id (get-descendant-tag-ids tag-id))))
        (execute-query
         (format nil "SELECT DISTINCT n.*
                      FROM notes n
                      JOIN note_tags nt ON n.id = nt.note_id
                      WHERE nt.tag_id IN (~{?~^,~})
                      ORDER BY n.updated_at DESC"
                 (make-list (length tag-ids) :initial-element "?"))
         tag-ids))
      (execute-query
       "SELECT n.*
        FROM notes n
        JOIN note_tags nt ON n.id = nt.note_id
        WHERE nt.tag_id = ?
        ORDER BY n.updated_at DESC"
       tag-id)))

(defun get-descendant-tag-ids (tag-id)
  "Get all descendant tag IDs recursively"
  (let ((direct-children (execute-query
                          "SELECT id FROM tags WHERE parent_id = ?"
                          tag-id))
        (all-descendants '()))
    (dolist (child direct-children)
      (let ((child-id (getf child :|id|)))
        (push child-id all-descendants)
        (setf all-descendants
              (append all-descendants
                      (get-descendant-tag-ids child-id)))))
    all-descendants))

(defun get-top-level-tags ()
  "Get all top-level tags (no parent)"
  (execute-query "SELECT * FROM tags WHERE parent_id IS NULL ORDER BY path"))

(defun search-tags (prefix)
  "Search for tags by prefix"
  (execute-query
   "SELECT * FROM tags WHERE path LIKE ? ORDER BY path"
   (format nil "~A%" prefix)))
