;;;; Migration: Create notes table
;;;; Created: 2025-11-19

(in-package #:hemis-v2/db/migrator)

(defmigration create-notes-table
  :up
  (progn
    (execute-sql "
      CREATE TABLE IF NOT EXISTS notes (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        title TEXT NOT NULL,
        content TEXT,
        created_at INTEGER NOT NULL,
        updated_at INTEGER NOT NULL
      )
    ")
    (execute-sql "
      CREATE INDEX IF NOT EXISTS idx_notes_title ON notes(title)
    ")
    (execute-sql "
      CREATE INDEX IF NOT EXISTS idx_notes_created_at ON notes(created_at)
    "))

  :down
  (execute-sql "DROP TABLE IF EXISTS notes"))
