(in-package #:hemis-v2.notes)

(defclass note ()
  ((id :initarg :id :accessor note-id :type integer)
   (title :initarg :title :accessor note-title :type string)
   (content :initarg :content :accessor note-content :type string)
   (created-at :initarg :created-at :accessor note-created-at :type string)
   (updated-at :initarg :updated-at :accessor note-updated-at :type string)
   (file-path :initarg :file-path :accessor note-file-path :type (or null string) :initform nil)
   (ast-node-id :initarg :ast-node-id :accessor note-ast-node-id :type (or null string) :initform nil)
   (ast-node-type :initarg :ast-node-type :accessor note-ast-node-type :type (or null string) :initform nil)
   (ast-node-range :initarg :ast-node-range :accessor note-ast-node-range :type (or null string) :initform nil)
   (color :initarg :color :accessor note-color :type (or null string) :initform nil)))

(defun row-to-note (row)
  "Convert a database row to a note object"
  (make-instance 'note
                 :id (getf row :|id|)
                 :title (getf row :|title|)
                 :content (getf row :|content|)
                 :created-at (getf row :|created_at|)
                 :updated-at (getf row :|updated_at|)
                 :file-path (getf row :|file_path|)
                 :ast-node-id (getf row :|ast_node_id|)
                 :ast-node-type (getf row :|ast_node_type|)
                 :ast-node-range (getf row :|ast_node_range|)
                 :color (getf row :|color|)))

(defun note-to-plist (note)
  "Convert a note object to a plist for JSON serialization"
  (list :id (note-id note)
        :title (note-title note)
        :content (note-content note)
        :created-at (note-created-at note)
        :updated-at (note-updated-at note)
        :file-path (note-file-path note)
        :ast-node-id (note-ast-node-id note)
        :ast-node-type (note-ast-node-type note)
        :ast-node-range (when (note-ast-node-range note)
                          (jonathan:parse (note-ast-node-range note)))
        :color (note-color note)))

(defun create-note (&key title content file-path ast-node-id ast-node-type ast-node-range color)
  "Create a new note in the database"
  (let ((range-json (when ast-node-range
                      (jonathan:to-json ast-node-range))))
    (execute-non-query
     "INSERT INTO notes (title, content, file_path, ast_node_id, ast_node_type, ast_node_range, color)
      VALUES (?, ?, ?, ?, ?, ?, ?)"
     title content file-path ast-node-id ast-node-type range-json color)
    (get-note (last-insert-rowid))))

(defun get-note (id)
  "Get a note by ID"
  (let ((row (execute-single
              "SELECT * FROM notes WHERE id = ?"
              id)))
    (when row
      (row-to-note row))))

(defun update-note (id &key title content color)
  "Update a note's fields"
  (let ((updates '())
        (params '()))
    (when title
      (push "title = ?" updates)
      (push title params))
    (when content
      (push "content = ?" updates)
      (push content params))
    (when color
      (push "color = ?" updates)
      (push color params))
    (when updates
      (push "updated_at = CURRENT_TIMESTAMP" updates)
      (push id params)
      (apply #'execute-non-query
             (format nil "UPDATE notes SET ~{~A~^, ~} WHERE id = ?"
                     (reverse updates))
             (reverse params)))
    (get-note id)))

(defun delete-note (id)
  "Delete a note by ID"
  (execute-non-query "DELETE FROM notes WHERE id = ?" id))

(defun list-notes (&key file-path tag search limit offset)
  "List notes with optional filters"
  (let ((sql "SELECT DISTINCT n.* FROM notes n")
        (conditions '())
        (params '()))

    (when tag
      (setf sql (concatenate 'string sql
                             " JOIN note_tags nt ON n.id = nt.note_id
                               JOIN tags t ON nt.tag_id = t.id"))
      (push "t.path = ?" conditions)
      (push tag params))

    (when file-path
      (push "n.file_path = ?" conditions)
      (push file-path params))

    (when search
      (setf sql (concatenate 'string sql
                             " JOIN notes_fts fts ON n.id = fts.rowid"))
      (push "notes_fts MATCH ?" conditions)
      (push search params))

    (when conditions
      (setf sql (concatenate 'string sql
                             " WHERE " (format nil "~{~A~^ AND ~}" conditions))))

    (setf sql (concatenate 'string sql " ORDER BY n.updated_at DESC"))

    (when limit
      (setf sql (concatenate 'string sql (format nil " LIMIT ~A" limit))))

    (when offset
      (setf sql (concatenate 'string sql (format nil " OFFSET ~A" offset))))

    (mapcar #'row-to-note
            (apply #'execute-query sql params))))

(defun get-notes-by-file (file-path)
  "Get all notes for a specific file"
  (list-notes :file-path file-path))

(defun get-notes-by-ast-node (ast-node-id)
  "Get all notes for a specific AST node"
  (mapcar #'row-to-note
          (execute-query
           "SELECT * FROM notes WHERE ast_node_id = ? ORDER BY updated_at DESC"
           ast-node-id)))

(defun reattach-notes-to-file (ast-node-id file-path)
  "When an AST node is deleted, reattach its notes to the file"
  (execute-non-query
   "UPDATE notes
    SET ast_node_id = NULL,
        ast_node_type = NULL,
        ast_node_range = NULL,
        updated_at = CURRENT_TIMESTAMP
    WHERE ast_node_id = ? AND file_path = ?"
   ast-node-id file-path))
