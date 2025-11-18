(defpackage #:hemis-v2.backup
  (:use #:cl)
  (:export
   ;; Backup configuration
   #:*backup-enabled*
   #:*backup-directory*
   #:*backup-interval*
   #:*backup-retention*

   ;; Backup operations
   #:create-backup
   #:restore-backup
   #:list-backups
   #:cleanup-old-backups

   ;; Auto-backup
   #:start-auto-backup
   #:stop-auto-backup
   #:auto-backup-status

   ;; Export/Import
   #:export-notes-json
   #:export-notes-markdown
   #:import-notes-json
   #:import-notes-markdown

   ;; Git integration
   #:init-git-repo
   #:commit-notes
   #:sync-with-remote
   #:get-git-history))

(in-package #:hemis-v2.backup)

;;; Configuration

(defparameter *backup-enabled* t
  "Whether automatic backups are enabled")

(defparameter *backup-directory*
  (merge-pathnames ".hemis/backups/" (user-homedir-pathname))
  "Directory for storing backups")

(defparameter *backup-interval* 3600
  "Backup interval in seconds (default: 1 hour)")

(defparameter *backup-retention* 7
  "Number of backups to retain (default: 7)")

(defparameter *backup-thread* nil
  "Thread running auto-backup")

(defparameter *last-backup-time* 0
  "Timestamp of last backup")

;;; Backup Operations

(defun ensure-backup-directory ()
  "Ensure backup directory exists"
  (ensure-directories-exist *backup-directory*))

(defun backup-filename (&optional (timestamp (get-universal-time)))
  "Generate backup filename with timestamp"
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time timestamp)
    (format nil "hemis-~4,'0D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D.db"
            year month day hour min sec)))

(defun create-backup (&optional (db-path "hemis.db"))
  "Create a backup of the database"
  (ensure-backup-directory)

  (let* ((backup-file (merge-pathnames (backup-filename) *backup-directory*))
         (source-path (if (pathname-directory db-path)
                          db-path
                          (merge-pathnames db-path
                                         (asdf:system-relative-pathname :hemis-v2 "packages/backend-v2/")))))

    (handler-case
        (progn
          ;; Use SQLite's backup API for safe backup
          (let ((db (sqlite:connect source-path)))
            (unwind-protect
                (sqlite:execute-non-query db
                  (format nil "VACUUM INTO '~A'" (namestring backup-file)))
              (sqlite:disconnect db)))

          (let ((size (with-open-file (s backup-file :element-type '(unsigned-byte 8))
                       (file-length s))))
            (hemis-v2.logging:log-info
             (format nil "Backup created: ~A (~,2F MB)"
                     (file-namestring backup-file)
                     (/ size 1048576.0))))

          (setf *last-backup-time* (get-universal-time))
          backup-file)

      (error (e)
        (hemis-v2.logging:log-error
         (format nil "Backup failed: ~A" e))
        nil))))

(defun list-backups ()
  "List all backup files sorted by date (newest first)"
  (let ((backups (directory (merge-pathnames "hemis-*.db" *backup-directory*))))
    (sort backups #'> :key #'file-write-date)))

(defun restore-backup (backup-file &optional (target-path "hemis.db"))
  "Restore database from backup"
  (let ((target-full-path
          (if (pathname-directory target-path)
              target-path
              (merge-pathnames target-path
                             (asdf:system-relative-pathname :hemis-v2 "packages/backend-v2/")))))

    (handler-case
        (progn
          ;; Create backup of current database before restore
          (when (probe-file target-full-path)
            (let ((safety-backup
                    (merge-pathnames
                     (format nil "hemis-before-restore-~A.db"
                             (get-universal-time))
                     *backup-directory*)))
              (uiop:copy-file target-full-path safety-backup)
              (hemis-v2.logging:log-info
               (format nil "Created safety backup: ~A" safety-backup))))

          ;; Restore from backup
          (uiop:copy-file backup-file target-full-path)

          (hemis-v2.logging:log-info
           (format nil "Database restored from: ~A" backup-file))

          t)

      (error (e)
        (hemis-v2.logging:log-error
         (format nil "Restore failed: ~A" e))
        nil))))

(defun cleanup-old-backups ()
  "Remove old backups beyond retention limit"
  (let ((backups (list-backups)))
    (when (> (length backups) *backup-retention*)
      (let ((to-delete (nthcdr *backup-retention* backups)))
        (dolist (backup to-delete)
          (handler-case
              (progn
                (delete-file backup)
                (hemis-v2.logging:log-info
                 (format nil "Deleted old backup: ~A" (file-namestring backup))))
            (error (e)
              (hemis-v2.logging:log-warn
               (format nil "Failed to delete backup ~A: ~A" backup e)))))))))

;;; Auto-Backup

(defun auto-backup-loop ()
  "Main loop for automatic backups"
  (loop while *backup-enabled*
        do
        (handler-case
            (let ((now (get-universal-time)))
              (when (>= (- now *last-backup-time*) *backup-interval*)
                (create-backup)
                (cleanup-old-backups))

              ;; Sleep for 60 seconds between checks
              (sleep 60))

          (error (e)
            (hemis-v2.logging:log-error
             (format nil "Auto-backup error: ~A" e))
            (sleep 60)))))

(defun start-auto-backup (&key (interval *backup-interval*)
                               (retention *backup-retention*))
  "Start automatic backup thread"
  (when *backup-thread*
    (hemis-v2.logging:log-warn "Auto-backup already running")
    (return-from start-auto-backup nil))

  (setf *backup-interval* interval
        *backup-retention* retention
        *backup-enabled* t)

  (ensure-backup-directory)

  ;; Create initial backup
  (create-backup)

  ;; Start background thread
  (setf *backup-thread*
        (bt:make-thread #'auto-backup-loop :name "auto-backup"))

  (hemis-v2.logging:log-info
   (format nil "Auto-backup started (interval: ~D seconds, retention: ~D backups)"
           interval retention))

  t)

(defun stop-auto-backup ()
  "Stop automatic backup thread"
  (unless *backup-thread*
    (hemis-v2.logging:log-warn "Auto-backup not running")
    (return-from stop-auto-backup nil))

  (setf *backup-enabled* nil)

  ;; Wait for thread to finish
  (when (bt:thread-alive-p *backup-thread*)
    (bt:join-thread *backup-thread* :timeout 10))

  (setf *backup-thread* nil)

  (hemis-v2.logging:log-info "Auto-backup stopped")
  t)

(defun auto-backup-status ()
  "Get auto-backup status"
  (list :enabled *backup-enabled*
        :interval *backup-interval*
        :retention *backup-retention*
        :last-backup *last-backup-time*
        :backup-count (length (list-backups))
        :next-backup (if (zerop *last-backup-time*)
                        "N/A"
                        (+ *last-backup-time* *backup-interval*))))

;;; Export/Import

(defun export-notes-json (&optional (output-file "hemis-export.json"))
  "Export all notes to JSON format"
  (let* ((db (hemis-v2.notes:get-database))
         (notes nil))

    ;; Fetch all notes
    (sqlite:execute-to-list db
      "SELECT id, title, content, file_path, ast_node_id, created_at, updated_at FROM notes"
      :row-fn (lambda (row)
                (push (list :id (nth 0 row)
                           :title (nth 1 row)
                           :content (nth 2 row)
                           :file-path (nth 3 row)
                           :ast-node-id (nth 4 row)
                           :created-at (nth 5 row)
                           :updated-at (nth 6 row))
                      notes)))

    ;; Write to JSON file
    (with-open-file (stream output-file
                           :direction :output
                           :if-exists :supersede
                           :if-does-not-exist :create)
      (write-string
       (jonathan:to-json (list :version "2.0"
                              :exported-at (get-universal-time)
                              :notes (nreverse notes))
                        :from :alist)
       stream))

    (hemis-v2.logging:log-info
     (format nil "Exported ~D notes to ~A" (length notes) output-file))

    output-file))

(defun export-notes-markdown (&optional (output-dir "hemis-export-md"))
  "Export all notes to Markdown files"
  (ensure-directories-exist (pathname output-dir))

  (let* ((db (hemis-v2.notes:get-database))
         (count 0))

    (sqlite:execute-to-list db
      "SELECT id, title, content, file_path, created_at FROM notes"
      :row-fn (lambda (row)
                (let* ((id (nth 0 row))
                       (title (nth 1 row))
                       (content (nth 2 row))
                       (file-path (nth 3 row))
                       (created-at (nth 4 row))
                       (filename (format nil "~A-~A.md" id
                                       (cl-ppcre:regex-replace-all "[^a-zA-Z0-9-]" title "-"))))

                  (with-open-file (stream (merge-pathnames filename output-dir)
                                         :direction :output
                                         :if-exists :supersede
                                         :if-does-not-exist :create)
                    (format stream "# ~A~%~%" title)
                    (when file-path
                      (format stream "**File:** `~A`~%~%" file-path))
                    (format stream "**Created:** ~A~%~%" created-at)
                    (format stream "---~%~%")
                    (format stream "~A~%" content))

                  (incf count))))

    (hemis-v2.logging:log-info
     (format nil "Exported ~D notes to ~A" count output-dir))

    output-dir))

(defun import-notes-json (input-file)
  "Import notes from JSON file"
  (let* ((json-string (alexandria:read-file-into-string input-file))
         (data (jonathan:parse json-string :as :alist))
         (notes (cdr (assoc :notes data)))
         (db (hemis-v2.notes:get-database))
         (imported 0)
         (skipped 0))

    (dolist (note notes)
      (let ((title (cdr (assoc :title note)))
            (content (cdr (assoc :content note)))
            (file-path (cdr (assoc :file-path note)))
            (ast-node-id (cdr (assoc :ast-node-id note))))

        (handler-case
            (progn
              (hemis-v2.notes:create-note
               :title title
               :content content
               :file-path file-path
               :ast-node-id ast-node-id)
              (incf imported))

          (error (e)
            (hemis-v2.logging:log-warn
             (format nil "Failed to import note '~A': ~A" title e))
            (incf skipped)))))

    (hemis-v2.logging:log-info
     (format nil "Import complete: ~D imported, ~D skipped" imported skipped))

    (list :imported imported :skipped skipped)))

;;; Git Integration

(defun init-git-repo (&optional (directory *backup-directory*))
  "Initialize Git repository for notes backup"
  (ensure-directories-exist directory)

  (handler-case
      (progn
        (uiop:run-program (list "git" "init")
                         :directory directory
                         :output *standard-output*
                         :error-output *error-output*)

        ;; Create .gitignore
        (with-open-file (stream (merge-pathnames ".gitignore" directory)
                               :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create)
          (format stream "*.log~%*.tmp~%"))

        (hemis-v2.logging:log-info
         (format nil "Git repository initialized in ~A" directory))

        t)

    (error (e)
      (hemis-v2.logging:log-error
       (format nil "Failed to initialize Git repo: ~A" e))
      nil)))

(defun commit-notes (&key (message "Auto-commit notes backup")
                         (directory *backup-directory*))
  "Commit notes to Git repository"
  (handler-case
      (progn
        ;; Add all backup files
        (uiop:run-program (list "git" "add" "*.db")
                         :directory directory
                         :output *standard-output*
                         :error-output *error-output*)

        ;; Commit with message
        (uiop:run-program (list "git" "commit" "-m" message)
                         :directory directory
                         :output *standard-output*
                         :error-output *error-output*)

        (hemis-v2.logging:log-info
         (format nil "Committed notes: ~A" message))

        t)

    (error (e)
      (hemis-v2.logging:log-warn
       (format nil "Git commit failed (maybe no changes): ~A" e))
      nil)))

(defun sync-with-remote (&key (remote "origin")
                             (branch "main")
                             (directory *backup-directory*))
  "Sync notes with Git remote"
  (handler-case
      (progn
        ;; Pull changes
        (uiop:run-program (list "git" "pull" remote branch)
                         :directory directory
                         :output *standard-output*
                         :error-output *error-output*)

        ;; Push changes
        (uiop:run-program (list "git" "push" remote branch)
                         :directory directory
                         :output *standard-output*
                         :error-output *error-output*)

        (hemis-v2.logging:log-info
         (format nil "Synced with remote ~A/~A" remote branch))

        t)

    (error (e)
      (hemis-v2.logging:log-error
       (format nil "Git sync failed: ~A" e))
      nil)))

(defun get-git-history (&optional (directory *backup-directory*) (limit 10))
  "Get Git commit history"
  (handler-case
      (let ((output
              (uiop:run-program
               (list "git" "log" (format nil "--max-count=~D" limit)
                     "--pretty=format:%H|%an|%ae|%ad|%s")
               :directory directory
               :output :string)))

        (loop for line in (cl-ppcre:split "\\n" output)
              collect (let ((parts (cl-ppcre:split "\\|" line)))
                       (list :hash (nth 0 parts)
                             :author (nth 1 parts)
                             :email (nth 2 parts)
                             :date (nth 3 parts)
                             :message (nth 4 parts)))))

    (error (e)
      (hemis-v2.logging:log-error
       (format nil "Failed to get Git history: ~A" e))
      nil)))

;;; Example usage:
;;;
;;; ;; Start auto-backup (every hour, keep 7 backups)
;;; (start-auto-backup :interval 3600 :retention 7)
;;;
;;; ;; Manual backup
;;; (create-backup)
;;;
;;; ;; List backups
;;; (list-backups)
;;;
;;; ;; Restore from backup
;;; (restore-backup (first (list-backups)))
;;;
;;; ;; Export to JSON
;;; (export-notes-json "my-notes.json")
;;;
;;; ;; Export to Markdown
;;; (export-notes-markdown "notes-export/")
;;;
;;; ;; Import from JSON
;;; (import-notes-json "my-notes.json")
;;;
;;; ;; Git integration
;;; (init-git-repo)
;;; (commit-notes :message "Backup on 2024-01-01")
;;; (sync-with-remote :remote "origin" :branch "main")
;;;
;;; ;; Get status
;;; (auto-backup-status)
