(in-package #:hemis-v2.notes)

(defvar *db* nil
  "Global database connection")

(defvar *db-path* nil
  "Path to the SQLite database file")

(defun init-database (&optional (path "hemis-v2.db"))
  "Initialize the SQLite database and create tables if they don't exist"
  (setf *db-path* path)
  (setf *db* (sqlite:connect path))
  (create-tables)
  (format t "Database initialized at ~A~%" path)
  *db*)

(defun close-database ()
  "Close the database connection"
  (when *db*
    (sqlite:disconnect *db*)
    (setf *db* nil)
    (format t "Database closed~%")))

(defmacro with-database ((db-var &optional (path "hemis-v2.db")) &body body)
  "Execute body with a database connection"
  `(let ((,db-var (or *db* (init-database ,path))))
     (unwind-protect
          (progn ,@body)
       (unless *db*
         (sqlite:disconnect ,db-var)))))

(defun create-tables ()
  "Create all database tables"
  (create-notes-table)
  (create-note-links-table)
  (create-tags-table)
  (create-note-tags-table)
  (create-fts-table))

(defun create-notes-table ()
  "Create the notes table"
  (sqlite:execute-non-query
   *db*
   "CREATE TABLE IF NOT EXISTS notes (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      title TEXT NOT NULL,
      content TEXT NOT NULL,
      created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      updated_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      file_path TEXT,
      ast_node_id TEXT,
      ast_node_type TEXT,
      ast_node_range TEXT,
      color TEXT
    )")
  ;; Add indices for common query patterns
  (sqlite:execute-non-query
   *db*
   "CREATE INDEX IF NOT EXISTS idx_notes_file_path
    ON notes(file_path)")
  (sqlite:execute-non-query
   *db*
   "CREATE INDEX IF NOT EXISTS idx_notes_ast_node_id
    ON notes(ast_node_id)"))

(defun create-note-links-table ()
  "Create the note_links table for two-way linking"
  (sqlite:execute-non-query
   *db*
   "CREATE TABLE IF NOT EXISTS note_links (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      source_note_id INTEGER NOT NULL,
      target_note_id INTEGER NOT NULL,
      created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      FOREIGN KEY (source_note_id) REFERENCES notes(id) ON DELETE CASCADE,
      FOREIGN KEY (target_note_id) REFERENCES notes(id) ON DELETE CASCADE,
      UNIQUE(source_note_id, target_note_id)
    )")
  (sqlite:execute-non-query
   *db*
   "CREATE INDEX IF NOT EXISTS idx_note_links_source
    ON note_links(source_note_id)")
  (sqlite:execute-non-query
   *db*
   "CREATE INDEX IF NOT EXISTS idx_note_links_target
    ON note_links(target_note_id)"))

(defun create-tags-table ()
  "Create the tags table for hierarchical tags"
  (sqlite:execute-non-query
   *db*
   "CREATE TABLE IF NOT EXISTS tags (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      path TEXT NOT NULL UNIQUE,
      level INTEGER NOT NULL,
      parent_id INTEGER,
      FOREIGN KEY (parent_id) REFERENCES tags(id) ON DELETE CASCADE
    )")
  (sqlite:execute-non-query
   *db*
   "CREATE INDEX IF NOT EXISTS idx_tags_path ON tags(path)")
  (sqlite:execute-non-query
   *db*
   "CREATE INDEX IF NOT EXISTS idx_tags_parent ON tags(parent_id)"))

(defun create-note-tags-table ()
  "Create the note_tags junction table"
  (sqlite:execute-non-query
   *db*
   "CREATE TABLE IF NOT EXISTS note_tags (
      note_id INTEGER NOT NULL,
      tag_id INTEGER NOT NULL,
      FOREIGN KEY (note_id) REFERENCES notes(id) ON DELETE CASCADE,
      FOREIGN KEY (tag_id) REFERENCES tags(id) ON DELETE CASCADE,
      PRIMARY KEY (note_id, tag_id)
    )"))

(defun create-fts-table ()
  "Create the full-text search virtual table"
  (sqlite:execute-non-query
   *db*
   "CREATE VIRTUAL TABLE IF NOT EXISTS notes_fts
    USING fts5(title, content, content=notes, content_rowid=id)")
  (sqlite:execute-non-query
   *db*
   "CREATE TRIGGER IF NOT EXISTS notes_ai AFTER INSERT ON notes BEGIN
      INSERT INTO notes_fts(rowid, title, content)
      VALUES (new.id, new.title, new.content);
    END")
  (sqlite:execute-non-query
   *db*
   "CREATE TRIGGER IF NOT EXISTS notes_ad AFTER DELETE ON notes BEGIN
      DELETE FROM notes_fts WHERE rowid = old.id;
    END")
  (sqlite:execute-non-query
   *db*
   "CREATE TRIGGER IF NOT EXISTS notes_au AFTER UPDATE ON notes BEGIN
      UPDATE notes_fts
      SET title = new.title, content = new.content
      WHERE rowid = old.id;
    END"))

(defun drop-all-tables ()
  "Drop all tables (for testing)"
  (sqlite:execute-non-query *db* "DROP TABLE IF EXISTS note_tags")
  (sqlite:execute-non-query *db* "DROP TABLE IF EXISTS tags")
  (sqlite:execute-non-query *db* "DROP TABLE IF EXISTS note_links")
  (sqlite:execute-non-query *db* "DROP TABLE IF EXISTS notes_fts")
  (sqlite:execute-non-query *db* "DROP TABLE IF EXISTS notes"))

(defun execute-query (sql &rest params)
  "Execute a SQL query and return results as a list of plists"
  (sqlite:execute-to-list *db* sql params))

(defun execute-single (sql &rest params)
  "Execute a SQL query and return a single result as a plist"
  (first (apply #'execute-query sql params)))

(defun execute-non-query (sql &rest params)
  "Execute a SQL statement that doesn't return results"
  (sqlite:execute-non-query *db* sql params))

(defun last-insert-rowid ()
  "Get the last inserted row ID"
  (sqlite:last-insert-rowid *db*))
