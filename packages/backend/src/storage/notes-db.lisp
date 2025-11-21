;;;; notes-db.lisp
;;;; SQLite database for notes storage

(in-package :hemis.storage)

;;; Database path
(defparameter *db-path*
  (merge-pathnames ".hemis/notes.db" (user-homedir-pathname))
  "Path to the SQLite database file")

;;; Database initialization schema
(defparameter *schema*
  "
-- Notes table
CREATE TABLE IF NOT EXISTS notes (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  title TEXT NOT NULL,
  content TEXT NOT NULL,
  color TEXT DEFAULT 'yellow',
  file_path TEXT NOT NULL,
  ast_node_id TEXT,
  line_start INTEGER,
  line_end INTEGER,
  column_start INTEGER,
  column_end INTEGER,
  created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
  updated_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);

-- Tags table (hierarchical)
CREATE TABLE IF NOT EXISTS tags (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  name TEXT NOT NULL UNIQUE,
  parent_id INTEGER,
  FOREIGN KEY (parent_id) REFERENCES tags(id)
);

-- Note-Tag junction table
CREATE TABLE IF NOT EXISTS note_tags (
  note_id INTEGER,
  tag_id INTEGER,
  PRIMARY KEY (note_id, tag_id),
  FOREIGN KEY (note_id) REFERENCES notes(id) ON DELETE CASCADE,
  FOREIGN KEY (tag_id) REFERENCES tags(id) ON DELETE CASCADE
);

-- Note links (two-way linking)
CREATE TABLE IF NOT EXISTS note_links (
  source_note_id INTEGER,
  target_note_id INTEGER,
  PRIMARY KEY (source_note_id, target_note_id),
  FOREIGN KEY (source_note_id) REFERENCES notes(id) ON DELETE CASCADE,
  FOREIGN KEY (target_note_id) REFERENCES notes(id) ON DELETE CASCADE
);

-- Indexes for performance
CREATE INDEX IF NOT EXISTS idx_notes_file_path ON notes(file_path);
CREATE INDEX IF NOT EXISTS idx_notes_ast_node ON notes(ast_node_id);
CREATE INDEX IF NOT EXISTS idx_tags_name ON tags(name);
CREATE INDEX IF NOT EXISTS idx_tags_parent ON tags(parent_id);
")

;;; Database connection macro
(defmacro with-db ((db) &body body)
  "Execute body with database connection"
  `(let ((,db (sqlite:connect *db-path*)))
     (unwind-protect
          (progn ,@body)
       (sqlite:disconnect ,db))))

;;; Initialize database
(defun initialize-db ()
  "Initialize the SQLite database with schema"
  (log-info "Initializing notes database at ~A" *db-path*)

  ;; Ensure directory exists
  (ensure-directories-exist *db-path*)

  ;; Create tables - execute each statement separately
  (with-db (db)
    ;; Split schema into individual statements and execute each
    (dolist (statement (cl-ppcre:split ";" *schema*))
      (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) statement)))
        (unless (zerop (length trimmed))
          (handler-case
              (sqlite:execute-non-query db trimmed)
            (error (e)
              (log-warn "Error executing schema statement: ~A" e)))))))

  (log-info "Notes database initialized successfully"))

;;; Extract note links from content
(defun extract-note-links (content)
  "Extract [[Note Title]id://123] links from content. Returns list of note IDs."
  (let ((links '()))
    (cl-ppcre:do-scans
        (match-start match-end reg-starts reg-ends "\\[\\[.*?\\]id://([0-9]+)\\]" content)
      (let ((id-str (subseq content (aref reg-starts 0) (aref reg-ends 0))))
        (handler-case
            (push (parse-integer id-str) links)
          (error (e)
            (log-warn "Failed to parse note link: ~A" e)))))
    (nreverse links)))

;;; Parse hierarchical tags
(defun parse-tags (tags-list)
  "Parse tag list and return structured hierarchy.
   Input: (#tag #tag/subtag)
   Output: ((tag nil) (tag/subtag tag))"
  (mapcar (lambda (tag)
            (let* ((tag-clean (string-trim "#" tag))
                   (parts (cl-ppcre:split "/" tag-clean)))
              (if (= (length parts) 1)
                  (list tag-clean nil)
                  (list tag-clean (first parts)))))
          tags-list))

;;; Get or create tag
(defun get-or-create-tag (db tag-name parent-name)
  "Get existing tag ID or create new tag. Returns tag ID."
  (let* ((parent-id (when parent-name
                      (sqlite:execute-single db "SELECT id FROM tags WHERE name = ?" parent-name)))
         (existing-id (sqlite:execute-single db "SELECT id FROM tags WHERE name = ?" tag-name)))
    (if existing-id
        existing-id
        (progn
          (sqlite:execute-non-query db
            "INSERT INTO tags (name, parent_id) VALUES (?, ?)"
            tag-name parent-id)
          (sqlite:last-insert-rowid db)))))

;;; Create note
(defun create-note (params)
  "Create a new note. Returns note ID."
  (let ((title (getf params :|title|))
        (content (getf params :|content|))
        (color (or (getf params :|color|) "yellow"))
        (file-path (getf params :|filePath|))
        (ast-node-id (getf params :|astNodeId|))
        (position (getf params :|position|))
        (tags (or (getf params :|tags|) '())))

    (with-db (db)
      (sqlite:execute-non-query db "BEGIN TRANSACTION")

      (handler-case
          (progn
            ;; Insert note
            (sqlite:execute-non-query db
              "INSERT INTO notes (title, content, color, file_path, ast_node_id, line_start, column_start)
               VALUES (?, ?, ?, ?, ?, ?, ?)"
              title content color file-path ast-node-id
              (when position (getf position :|line|))
              (when position (getf position :|column|)))

            (let ((note-id (sqlite:last-insert-rowid db)))

              ;; Insert tags
              (dolist (tag tags)
                (let* ((parsed (parse-tags (list tag)))
                       (tag-info (first parsed))
                       (tag-name (first tag-info))
                       (parent-name (second tag-info))
                       (tag-id (get-or-create-tag db tag-name parent-name)))
                  (sqlite:execute-non-query db
                    "INSERT OR IGNORE INTO note_tags (note_id, tag_id) VALUES (?, ?)"
                    note-id tag-id)))

              ;; Extract and insert links
              (let ((linked-ids (extract-note-links content)))
                (dolist (target-id linked-ids)
                  (sqlite:execute-non-query db
                    "INSERT OR IGNORE INTO note_links (source_note_id, target_note_id) VALUES (?, ?)"
                    note-id target-id)))

              (sqlite:execute-non-query db "COMMIT")
              (log-info "Created note ~A: ~A" note-id title)
              note-id))

        (error (e)
          (sqlite:execute-non-query db "ROLLBACK")
          (log-error "Failed to create note: ~A" e)
          (error e))))))

;;; Update note
(defun update-note (params)
  "Update an existing note. Returns success boolean."
  (let ((id (getf params :|id|))
        (title (getf params :|title|))
        (content (getf params :|content|))
        (color (getf params :|color|))
        (tags (getf params :|tags|)))

    (with-db (db)
      (sqlite:execute-non-query db "BEGIN TRANSACTION")

      (handler-case
          (progn
            ;; Build UPDATE query dynamically
            (let ((updates '())
                  (values '()))
              (when title
                (push "title = ?" updates)
                (push title values))
              (when content
                (push "content = ?" updates)
                (push content values))
              (when color
                (push "color = ?" updates)
                (push color values))
              (push "updated_at = CURRENT_TIMESTAMP" updates)

              (when updates
                (let ((query (format nil "UPDATE notes SET ~{~A~^, ~} WHERE id = ?" (nreverse updates))))
                  (apply #'sqlite:execute-non-query db query (append (nreverse values) (list id))))))

            ;; Update tags if provided
            (when tags
              ;; Delete existing tags
              (sqlite:execute-non-query db "DELETE FROM note_tags WHERE note_id = ?" id)

              ;; Insert new tags
              (dolist (tag tags)
                (let* ((parsed (parse-tags (list tag)))
                       (tag-info (first parsed))
                       (tag-name (first tag-info))
                       (parent-name (second tag-info))
                       (tag-id (get-or-create-tag db tag-name parent-name)))
                  (sqlite:execute-non-query db
                    "INSERT OR IGNORE INTO note_tags (note_id, tag_id) VALUES (?, ?)"
                    id tag-id))))

            ;; Update links if content changed
            (when content
              ;; Delete existing links
              (sqlite:execute-non-query db "DELETE FROM note_links WHERE source_note_id = ?" id)

              ;; Extract and insert new links
              (let ((linked-ids (extract-note-links content)))
                (dolist (target-id linked-ids)
                  (sqlite:execute-non-query db
                    "INSERT OR IGNORE INTO note_links (source_note_id, target_note_id) VALUES (?, ?)"
                    id target-id))))

            (sqlite:execute-non-query db "COMMIT")
            (log-info "Updated note ~A" id)
            t)

        (error (e)
          (sqlite:execute-non-query db "ROLLBACK")
          (log-error "Failed to update note: ~A" e)
          nil)))))

;;; Delete note
(defun delete-note (id)
  "Delete a note by ID. Returns success boolean."
  (with-db (db)
    (handler-case
        (progn
          (sqlite:execute-non-query db "DELETE FROM notes WHERE id = ?" id)
          (log-info "Deleted note ~A" id)
          t)
      (error (e)
        (log-error "Failed to delete note ~A: ~A" id e)
        nil))))

;;; Get note with full details
(defun get-note (id)
  "Get a note by ID with all details (tags, links, backlinks)"
  (with-db (db)
    (let* ((note (sqlite:execute-to-list db
                   "SELECT id, title, content, color, file_path, ast_node_id,
                           line_start, column_start, created_at, updated_at
                    FROM notes WHERE id = ?"
                   id))
           (tags (sqlite:execute-to-list db
                   "SELECT t.name FROM tags t
                    JOIN note_tags nt ON t.id = nt.tag_id
                    WHERE nt.note_id = ?"
                   id))
           (links (sqlite:execute-to-list db
                    "SELECT n.id, n.title FROM notes n
                     JOIN note_links nl ON n.id = nl.target_note_id
                     WHERE nl.source_note_id = ?"
                    id))
           (backlinks (sqlite:execute-to-list db
                        "SELECT n.id, n.title FROM notes n
                         JOIN note_links nl ON n.id = nl.source_note_id
                         WHERE nl.target_note_id = ?"
                        id)))

      (when note
        (let ((row (first note)))
          (list :|id| (nth 0 row)
                :|title| (nth 1 row)
                :|content| (nth 2 row)
                :|color| (nth 3 row)
                :|filePath| (nth 4 row)
                :|astNodeId| (nth 5 row)
                :|position| (when (nth 6 row)
                             (list :|line| (nth 6 row)
                                   :|column| (nth 7 row)))
                :|createdAt| (nth 8 row)
                :|updatedAt| (nth 9 row)
                :|tags| (mapcar #'first tags)
                :|linkedNotes| (mapcar (lambda (l)
                                        (list :|id| (first l) :|title| (second l)))
                                      links)
                :|backlinks| (mapcar (lambda (l)
                                      (list :|id| (first l) :|title| (second l)))
                                    backlinks)))))))

;;; List notes
(defun list-notes (params)
  "List notes with optional filters"
  (let ((file-path (getf params :|filePath|))
        (ast-node-id (getf params :|astNodeId|))
        (tag (getf params :|tag|))
        (limit (or (getf params :|limit|) 100))
        (offset (or (getf params :|offset|) 0)))

    (with-db (db)
      (let* ((where-clauses '())
             (query-params '()))

        (when file-path
          (push "n.file_path = ?" where-clauses)
          (push file-path query-params))

        (when ast-node-id
          (push "n.ast_node_id = ?" where-clauses)
          (push ast-node-id query-params))

        (when tag
          (push "EXISTS (SELECT 1 FROM note_tags nt
                         JOIN tags t ON nt.tag_id = t.id
                         WHERE nt.note_id = n.id AND t.name = ?)" where-clauses)
          (push tag query-params))

        (let* ((where-clause (if where-clauses
                                 (format nil "WHERE ~{~A~^ AND ~}" (nreverse where-clauses))
                                 ""))
               (query (format nil
                        "SELECT n.id, n.title, n.content, n.color, n.file_path, n.ast_node_id,
                                n.line_start, n.column_start, n.created_at, n.updated_at
                         FROM notes n
                         ~A
                         ORDER BY n.updated_at DESC
                         LIMIT ? OFFSET ?"
                        where-clause)))

          (let ((results (apply #'sqlite:execute-to-list db query
                               (append (nreverse query-params) (list limit offset)))))
            (mapcar (lambda (row)
                      (list :|id| (nth 0 row)
                            :|title| (nth 1 row)
                            :|content| (nth 2 row)
                            :|color| (nth 3 row)
                            :|filePath| (nth 4 row)
                            :|astNodeId| (nth 5 row)
                            :|position| (when (nth 6 row)
                                         (list :|line| (nth 6 row)
                                               :|column| (nth 7 row)))
                            :|createdAt| (nth 8 row)
                            :|updatedAt| (nth 9 row)))
                    results)))))))

;;; Search notes
(defun search-notes (query)
  "Search notes by title and content. Returns list of matching notes."
  (with-db (db)
    (let* ((search-pattern (format nil "%~A%" query))
           (results (sqlite:execute-to-list db
                      "SELECT id, title, content, color, file_path
                       FROM notes
                       WHERE title LIKE ? OR content LIKE ?
                       ORDER BY updated_at DESC
                       LIMIT 50"
                      search-pattern search-pattern)))
      (mapcar (lambda (row)
                (list :|id| (nth 0 row)
                      :|title| (nth 1 row)
                      :|content| (nth 2 row)
                      :|color| (nth 3 row)
                      :|filePath| (nth 4 row)))
              results))))

;;; Get backlinks
(defun get-backlinks (note-id)
  "Get all notes that link to the given note"
  (with-db (db)
    (let ((results (sqlite:execute-to-list db
                     "SELECT n.id, n.title, n.content, n.file_path
                      FROM notes n
                      JOIN note_links nl ON n.id = nl.source_note_id
                      WHERE nl.target_note_id = ?"
                     note-id)))
      (mapcar (lambda (row)
                (list :|id| (nth 0 row)
                      :|title| (nth 1 row)
                      :|content| (nth 2 row)
                      :|filePath| (nth 3 row)))
              results))))

;;; Update note title
(defun update-note-title (id new-title)
  "Update note title and return count of notes with links to this note"
  (with-db (db)
    (handler-case
        (progn
          (sqlite:execute-non-query db
            "UPDATE notes SET title = ?, updated_at = CURRENT_TIMESTAMP WHERE id = ?"
            new-title id)

          (let ((backlink-count (sqlite:execute-single db
                                  "SELECT COUNT(*) FROM note_links WHERE target_note_id = ?"
                                  id)))
            (log-info "Updated note ~A title, ~A backlinks affected" id backlink-count)
            (list :|success| t
                  :|affectedNotes| (or backlink-count 0))))
      (error (e)
        (log-error "Failed to update note title: ~A" e)
        (list :|success| :false
              :|error| (format nil "~A" e))))))

;;; Update note links (for when content changes)
(defun update-note-links (note-id content)
  "Update note links based on content"
  (with-db (db)
    (sqlite:execute-non-query db "BEGIN TRANSACTION")

    (handler-case
        (progn
          ;; Delete existing links
          (sqlite:execute-non-query db
            "DELETE FROM note_links WHERE source_note_id = ?"
            note-id)

          ;; Extract and insert new links
          (let ((linked-ids (extract-note-links content)))
            (dolist (target-id linked-ids)
              (sqlite:execute-non-query db
                "INSERT OR IGNORE INTO note_links (source_note_id, target_note_id) VALUES (?, ?)"
                note-id target-id)))

          (sqlite:execute-non-query db "COMMIT")
          t)

      (error (e)
        (sqlite:execute-non-query db "ROLLBACK")
        (log-error "Failed to update note links: ~A" e)
        nil))))
