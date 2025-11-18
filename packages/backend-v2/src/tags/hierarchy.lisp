(in-package #:hemis-v2.tags)

(defun parse-tag-path (path)
  "Parse a tag path into segments"
  (remove-if #'(lambda (s) (zerop (length s)))
             (cl-ppcre:split "/" path)))

(defun build-tag-path (segments)
  "Build a tag path from segments"
  (format nil "~{~A~^/~}" segments))

(defun create-tag (path &optional parent-id)
  "Create a tag with the given path"
  (let ((level (length (parse-tag-path path))))
    (handler-case
        (progn
          (execute-non-query
           "INSERT INTO tags (path, level, parent_id) VALUES (?, ?, ?)"
           path level parent-id)
          (get-tag (last-insert-rowid)))
      (error (e)
        (format t "Tag already exists or error: ~A~%" e)
        (get-tag-by-path path)))))

(defun get-tag (id)
  "Get a tag by ID"
  (execute-single "SELECT * FROM tags WHERE id = ?" id))

(defun get-tag-by-path (path)
  "Get a tag by its path"
  (execute-single "SELECT * FROM tags WHERE path = ?" path))

(defun delete-tag (id)
  "Delete a tag and all its children"
  (execute-non-query "DELETE FROM tags WHERE id = ?" id))

(defun ensure-tag-hierarchy (path)
  "Ensure all tags in a hierarchical path exist"
  (let ((segments (parse-tag-path path))
        (parent-id nil))
    (loop for i from 1 to (length segments)
          for current-segments = (subseq segments 0 i)
          for current-path = (build-tag-path current-segments)
          do (let ((existing-tag (get-tag-by-path current-path)))
               (if existing-tag
                   (setf parent-id (getf existing-tag :|id|))
                   (let ((new-tag (create-tag current-path parent-id)))
                     (setf parent-id (getf new-tag :|id|))))))
    (get-tag-by-path path)))

(defun get-tag-tree (&optional parent-id)
  "Get the tag tree starting from parent-id (or root if nil)"
  (let ((tags (if parent-id
                  (execute-query
                   "SELECT * FROM tags WHERE parent_id = ? ORDER BY path"
                   parent-id)
                  (execute-query
                   "SELECT * FROM tags WHERE parent_id IS NULL ORDER BY path"))))
    (mapcar (lambda (tag)
              (let ((tag-id (getf tag :|id|)))
                (append tag
                        (list :children (get-tag-tree tag-id)))))
            tags)))

(defun add-tag-to-note (note-id tag-path)
  "Add a tag to a note, creating the tag hierarchy if needed"
  (let ((tag (ensure-tag-hierarchy tag-path)))
    (handler-case
        (execute-non-query
         "INSERT INTO note_tags (note_id, tag_id) VALUES (?, ?)"
         note-id (getf tag :|id|))
      (error (e)
        (format t "Tag already added to note or error: ~A~%" e)))))

(defun remove-tag-from-note (note-id tag-id)
  "Remove a tag from a note"
  (execute-non-query
   "DELETE FROM note_tags WHERE note_id = ? AND tag_id = ?"
   note-id tag-id))

(defun get-note-tags (note-id)
  "Get all tags for a note"
  (execute-query
   "SELECT t.* FROM tags t
    JOIN note_tags nt ON t.id = nt.tag_id
    WHERE nt.note_id = ?
    ORDER BY t.path"
   note-id))
