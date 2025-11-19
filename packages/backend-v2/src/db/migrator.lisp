;;;; Database Migration System for Hemis v2
;;;;
;;;; Provides version control for database schema changes
;;;;
;;;; Migration files are named: YYYYMMDDHHMMSS_description.lisp
;;;; Each migration must define: (defmigration <name> :up ... :down ...)

(defpackage #:hemis-v2/db/migrator
  (:use #:cl)
  (:import-from #:hemis-v2/notes/database
                #:*db*
                #:with-db
                #:execute-sql)
  (:export #:run-migrations
           #:rollback-migration
           #:migration-status
           #:create-migration
           #:defmigration))

(in-package #:hemis-v2/db/migrator)

;;;

 Schema for migrations table

(defparameter *migrations-table-sql*
  "CREATE TABLE IF NOT EXISTS schema_migrations (
     version TEXT PRIMARY KEY,
     name TEXT NOT NULL,
     applied_at INTEGER NOT NULL
   )")

;;; Migration structure

(defstruct migration
  version      ; YYYYMMDDHHMMSS timestamp
  name         ; descriptive name
  up-fn        ; function to apply migration
  down-fn)     ; function to rollback migration

(defvar *migrations* (make-hash-table :test 'equal)
  "Registry of all defined migrations")

;;; Migration DSL

(defmacro defmigration (name &key up down)
  "Define a database migration"
  `(let ((version (extract-version-from-filename *load-pathname*))
         (migration-name ,(string-downcase (symbol-name name))))
     (setf (gethash version *migrations*)
           (make-migration :version version
                          :name migration-name
                          :up-fn (lambda () ,up)
                          :down-fn (lambda () ,down)))
     ',name))

(defun extract-version-from-filename (pathname)
  "Extract timestamp version from migration filename"
  (let ((filename (pathname-name pathname)))
    (subseq filename 0 14))) ; YYYYMMDDHHMMSS

;;; Database operations

(defun ensure-migrations-table ()
  "Create migrations table if it doesn't exist"
  (with-db (*db*)
    (execute-sql *migrations-table-sql*)))

(defun get-applied-migrations ()
  "Get list of applied migration versions"
  (with-db (*db*)
    (mapcar #'car
            (execute-sql "SELECT version FROM schema_migrations ORDER BY version"))))

(defun mark-migration-applied (version name)
  "Mark a migration as applied"
  (with-db (*db*)
    (execute-sql "INSERT INTO schema_migrations (version, name, applied_at) VALUES (?, ?, ?)"
                 version
                 name
                 (get-universal-time))))

(defun mark-migration-reverted (version)
  "Mark a migration as reverted (remove from applied)"
  (with-db (*db*)
    (execute-sql "DELETE FROM schema_migrations WHERE version = ?" version)))

;;; Migration execution

(defun load-migration-files (directory)
  "Load all migration files from directory"
  (let ((files (directory (merge-pathnames "*.lisp" directory))))
    (dolist (file (sort files #'string< :key #'pathname-name))
      (load file :verbose nil :print nil))
    (hash-table-count *migrations*)))

(defun get-pending-migrations ()
  "Get migrations that haven't been applied yet"
  (let ((applied (get-applied-migrations))
        (pending '()))
    (maphash (lambda (version migration)
               (unless (member version applied :test #'equal)
                 (push migration pending)))
             *migrations*)
    (sort pending #'string< :key #'migration-version)))

(defun run-migrations (&optional (directory "src/db/migrations/"))
  "Run all pending migrations"
  (ensure-migrations-table)
  (load-migration-files directory)

  (let ((pending (get-pending-migrations)))
    (if pending
        (progn
          (format t "~&Running ~D pending migration(s)...~%" (length pending))
          (dolist (migration pending)
            (format t "~&  Applying: ~A (~A)~%"
                    (migration-version migration)
                    (migration-name migration))
            (handler-case
                (progn
                  (funcall (migration-up-fn migration))
                  (mark-migration-applied (migration-version migration)
                                         (migration-name migration))
                  (format t "~&    ✓ Applied~%"))
              (error (e)
                (format t "~&    ✗ Failed: ~A~%" e)
                (error "Migration failed: ~A" e))))
          (format t "~&✓ All migrations applied~%"))
        (format t "~&No pending migrations~%"))))

(defun rollback-migration (&optional (directory "src/db/migrations/"))
  "Rollback the most recent migration"
  (ensure-migrations-table)
  (load-migration-files directory)

  (let ((applied (get-applied-migrations)))
    (if applied
        (let* ((last-version (car (last applied)))
               (migration (gethash last-version *migrations*)))
          (if migration
              (progn
                (format t "~&Rolling back: ~A (~A)~%"
                        last-version
                        (migration-name migration))
                (handler-case
                    (progn
                      (funcall (migration-down-fn migration))
                      (mark-migration-reverted last-version)
                      (format t "~&✓ Rolled back~%"))
                  (error (e)
                    (format t "~&✗ Rollback failed: ~A~%" e)
                    (error "Rollback failed: ~A" e))))
              (error "Migration ~A not found in registry" last-version)))
        (format t "~&No migrations to rollback~%"))))

(defun migration-status (&optional (directory "src/db/migrations/"))
  "Show status of all migrations"
  (ensure-migrations-table)
  (load-migration-files directory)

  (let ((applied (get-applied-migrations))
        (all-versions (sort (hash-table-keys *migrations*) #'string<)))

    (format t "~&~%Migration Status:~%")
    (format t "~&================~%~%")

    (if all-versions
        (dolist (version all-versions)
          (let ((migration (gethash version *migrations*))
                (is-applied (member version applied :test #'equal)))
            (format t "~&~A ~A ~A~%"
                    (if is-applied "✓" "○")
                    version
                    (migration-name migration))))
        (format t "~&No migrations found~%"))

    (format t "~%~D total, ~D applied, ~D pending~%"
            (length all-versions)
            (length applied)
            (- (length all-versions) (length applied)))))

;;; Migration file creation

(defun create-migration (name &optional (directory "src/db/migrations/"))
  "Create a new migration file"
  (let* ((timestamp (format-timestamp (get-universal-time)))
         (filename (format nil "~A_~A.lisp" timestamp (sanitize-name name)))
         (filepath (merge-pathnames filename directory)))

    (ensure-directories-exist directory)

    (with-open-file (out filepath
                         :direction :output
                         :if-exists :error
                         :if-does-not-exist :create)
      (format out ";;;; Migration: ~A~%" name)
      (format out ";;;; Created: ~A~%~%" (format-timestamp (get-universal-time) t))
      (format out "(in-package #:hemis-v2/db/migrator)~%~%")
      (format out "(defmigration ~A~%" (intern (string-upcase (sanitize-name name))))
      (format out "  :up~%")
      (format out "  (progn~%")
      (format out "    ;; Migration code here~%")
      (format out "    (execute-sql \"~%")
      (format out "      -- Your SQL here~%")
      (format out "    \"))~%~%")
      (format out "  :down~%")
      (format out "  (progn~%")
      (format out "    ;; Rollback code here~%")
      (format out "    (execute-sql \"~%")
      (format out "      -- Rollback SQL here~%")
      (format out "    \")))~%"))

    (format t "~&Created migration: ~A~%" filepath)
    filepath))

;;; Utility functions

(defun format-timestamp (universal-time &optional readable)
  "Format universal time as YYYYMMDDHHMMSS or readable string"
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time universal-time)
    (if readable
        (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D"
                year month day hour min sec)
        (format nil "~4,'0D~2,'0D~2,'0D~2,'0D~2,'0D~2,'0D"
                year month day hour min sec))))

(defun sanitize-name (name)
  "Sanitize migration name for use in filename"
  (substitute #\_ #\Space
              (substitute #\- #\/ (string-downcase name))))

(defun hash-table-keys (hash-table)
  "Get all keys from a hash table"
  (loop for key being the hash-keys of hash-table
        collect key))
