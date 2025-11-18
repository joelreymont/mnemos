(in-package #:hemis-v2.notes)

(defun search-notes (query &key file-path tags limit offset)
  "Full-text search across notes"
  (let ((sql "SELECT DISTINCT n.*,
                     bm25(notes_fts) as rank
              FROM notes n
              JOIN notes_fts fts ON n.id = fts.rowid")
        (conditions (list "notes_fts MATCH ?"))
        (params (list query)))

    (when tags
      (setf sql (concatenate 'string sql
                             " JOIN note_tags nt ON n.id = nt.note_id
                               JOIN tags t ON nt.tag_id = t.id"))
      (push (format nil "t.path IN (~{?~^,~})" (make-list (length tags) :initial-element ""))
            conditions)
      (setf params (append params tags)))

    (when file-path
      (push "n.file_path = ?" conditions)
      (push file-path params))

    (setf sql (concatenate 'string sql
                           " WHERE " (format nil "~{~A~^ AND ~}" conditions)
                           " ORDER BY rank"))

    (when limit
      (setf sql (concatenate 'string sql (format nil " LIMIT ~A" limit))))

    (when offset
      (setf sql (concatenate 'string sql (format nil " OFFSET ~A" offset))))

    (mapcar #'row-to-note
            (apply #'execute-query sql params))))

(defun rebuild-fts-index ()
  "Rebuild the full-text search index"
  (execute-non-query "DELETE FROM notes_fts")
  (execute-non-query
   "INSERT INTO notes_fts(rowid, title, content)
    SELECT id, title, content FROM notes"))

(defun get-search-suggestions (prefix &key limit)
  "Get note title suggestions for autocomplete"
  (let ((pattern (format nil "~A*" prefix))
        (sql "SELECT DISTINCT n.*
              FROM notes n
              JOIN notes_fts fts ON n.id = fts.rowid
              WHERE notes_fts MATCH ?
              ORDER BY n.updated_at DESC")
        (params (list pattern)))

    (when limit
      (setf sql (concatenate 'string sql (format nil " LIMIT ~A" limit))))

    (mapcar #'row-to-note
            (apply #'execute-query sql params))))

(defun search-by-tag-prefix (tag-prefix &key limit)
  "Search notes by tag prefix (for hierarchical tag search)"
  (let ((pattern (format nil "~A%" tag-prefix)))
    (mapcar #'row-to-note
            (execute-query
             "SELECT DISTINCT n.*
              FROM notes n
              JOIN note_tags nt ON n.id = nt.note_id
              JOIN tags t ON nt.tag_id = t.id
              WHERE t.path LIKE ?
              ORDER BY n.updated_at DESC
              ~@[LIMIT ~A~]"
             pattern limit))))
