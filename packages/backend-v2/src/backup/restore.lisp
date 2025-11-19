;;;; Advanced Backup Restoration
;;;;
;;;; Enhanced restore functionality with preview, selective restore, and verification

(defpackage #:hemis-v2/backup/restore
  (:use #:cl)
  (:import-from #:hemis-v2.backup
                #:*backup-directory*
                #:list-backups)
  (:export #:get-backup-info
           #:preview-backup
           #:verify-backup
           #:restore-full-backup
           #:restore-selective
           #:list-backup-contents
           #:compare-backups
           #:get-restore-history))

(in-package #:hemis-v2/backup/restore)

;;; Backup Information

(defun get-backup-info (backup-file)
  "Get detailed information about a backup file"
  (when (probe-file backup-file)
    (let ((write-date (file-write-date backup-file))
          (size (with-open-file (s backup-file :element-type '(unsigned-byte 8))
                  (file-length s))))

      (multiple-value-bind (note-count tag-count)
          (get-backup-counts backup-file)

        (list :file (namestring backup-file)
              :filename (file-namestring backup-file)
              :date write-date
              :date-string (format-date write-date)
              :size size
              :size-mb (/ size 1048576.0)
              :note-count note-count
              :tag-count tag-count)))))

(defun get-backup-counts (backup-file)
  "Get note and tag counts from backup"
  (handler-case
      (let ((db (sqlite:connect backup-file)))
        (unwind-protect
            (let ((note-count
                    (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM notes")))
                  (tag-count
                    (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM tags"))))
              (values note-count tag-count))
          (sqlite:disconnect db)))
    (error (e)
      (format t "~&Error reading backup: ~A~%" e)
      (values 0 0))))

(defun format-date (universal-time)
  "Format universal time as readable string"
  (multiple-value-bind (sec min hour date month year)
      (decode-universal-time universal-time)
    (declare (ignore sec))
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D"
            year month date hour min)))

;;; Backup Preview

(defun preview-backup (backup-file &key (limit 100))
  "Preview contents of a backup without restoring"
  (handler-case
      (let ((db (sqlite:connect backup-file)))
        (unwind-protect
            (let ((notes '())
                  (tags '()))

              ;; Get notes
              (sqlite:execute-to-list db
                (format nil "SELECT id, title, tags, created_at FROM notes LIMIT ~D" limit)
                :row-fn (lambda (row)
                         (push (list :id (nth 0 row)
                                    :title (nth 1 row)
                                    :tags (nth 2 row)
                                    :created-at (nth 3 row))
                               notes)))

              ;; Get tags
              (sqlite:execute-to-list db
                "SELECT name, COUNT(*) as count FROM tags GROUP BY name ORDER BY count DESC LIMIT 50"
                :row-fn (lambda (row)
                         (push (list :name (nth 0 row)
                                    :count (nth 1 row))
                               tags)))

              (list :notes (nreverse notes)
                    :notes-total (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM notes"))
                    :tags (nreverse tags)
                    :tags-total (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM tags"))
                    :preview-limit limit))

          (sqlite:disconnect db)))

    (error (e)
      (format t "~&Error previewing backup: ~A~%" e)
      nil)))

(defun list-backup-contents (backup-file &key (type :all))
  "List contents of backup by type (:all, :notes, :tags)"
  (handler-case
      (let ((db (sqlite:connect backup-file)))
        (unwind-protect
            (cond
              ((eq type :notes)
               (sqlite:execute-to-list db
                 "SELECT id, title, created_at, updated_at FROM notes ORDER BY updated_at DESC"))

              ((eq type :tags)
               (sqlite:execute-to-list db
                 "SELECT name, COUNT(*) as count FROM tags GROUP BY name ORDER BY count DESC"))

              ((eq type :all)
               (list :notes (sqlite:execute-to-list db
                              "SELECT id, title FROM notes ORDER BY updated_at DESC")
                     :tags (sqlite:execute-to-list db
                             "SELECT name FROM tags ORDER BY name"))))

          (sqlite:disconnect db)))

    (error (e)
      (format t "~&Error listing backup contents: ~A~%" e)
      nil)))

;;; Backup Verification

(defun verify-backup (backup-file)
  "Verify integrity of backup file"
  (let ((results (make-hash-table :test 'equal)))

    (setf (gethash "file_exists" results) (probe-file backup-file))

    (unless (gethash "file_exists" results)
      (setf (gethash "valid" results) nil)
      (setf (gethash "error" results) "Backup file does not exist")
      (return-from verify-backup results))

    ;; Check if it's a valid SQLite database
    (handler-case
        (let ((db (sqlite:connect backup-file)))
          (unwind-protect
              (progn
                (setf (gethash "is_sqlite" results) t)

                ;; Check for required tables
                (let ((tables (mapcar #'car
                                    (sqlite:execute-to-list db
                                      "SELECT name FROM sqlite_master WHERE type='table'"))))

                  (setf (gethash "has_notes_table" results)
                       (member "notes" tables :test #'string=))

                  (setf (gethash "has_tags_table" results)
                       (member "tags" tables :test #'string=))

                  (setf (gethash "has_note_tags_table" results)
                       (member "note_tags" tables :test #'string=)))

                ;; Run integrity check
                (let ((integrity (caar (sqlite:execute-to-list db "PRAGMA integrity_check"))))
                  (setf (gethash "integrity_ok" results)
                       (string= integrity "ok")))

                ;; Get counts
                (setf (gethash "note_count" results)
                     (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM notes")))

                (setf (gethash "tag_count" results)
                     (caar (sqlite:execute-to-list db "SELECT COUNT(*) FROM tags")))

                ;; Overall validity
                (setf (gethash "valid" results)
                     (and (gethash "has_notes_table" results)
                          (gethash "integrity_ok" results))))

            (sqlite:disconnect db)))

      (error (e)
        (setf (gethash "is_sqlite" results) nil)
        (setf (gethash "valid" results) nil)
        (setf (gethash "error" results) (format nil "~A" e))))

    results))

;;; Selective Restore

(defun restore-selective (backup-file note-ids &key (merge t))
  "Restore only specific notes from backup"
  (unless (and note-ids (listp note-ids) (> (length note-ids) 0))
    (error "Note IDs must be a non-empty list"))

  (handler-case
      (let ((source-db (sqlite:connect backup-file))
            (target-db (hemis-v2.notes:get-database))
            (restored 0)
            (skipped 0))

        (unwind-protect
            (progn
              ;; For each note ID
              (dolist (note-id note-ids)
                (let ((note-data (car
                                 (sqlite:execute-to-list source-db
                                   "SELECT title, content, file_path, ast_node_id, tags FROM notes WHERE id = ?"
                                   note-id))))

                  (when note-data
                    (handler-case
                        (progn
                          (if merge
                              ;; Merge: create new note (new ID)
                              (hemis-v2.notes:create-note
                               :title (nth 0 note-data)
                               :content (nth 1 note-data)
                               :file-path (nth 2 note-data)
                               :ast-node-id (nth 3 note-data)
                               :tags (nth 4 note-data))

                              ;; Replace: delete existing and insert with same ID
                              (progn
                                (sqlite:execute-non-query target-db
                                  "DELETE FROM notes WHERE id = ?" note-id)
                                (sqlite:execute-non-query target-db
                                  "INSERT INTO notes (id, title, content, file_path, ast_node_id, tags, created_at, updated_at)
                                   SELECT * FROM notes WHERE id = ?"
                                  note-id)))

                          (incf restored))

                      (error (e)
                        (format t "~&Failed to restore note ~A: ~A~%" note-id e)
                        (incf skipped))))))

              (list :restored restored
                    :skipped skipped
                    :total (length note-ids)))

          (sqlite:disconnect source-db)))

    (error (e)
      (format t "~&Selective restore failed: ~A~%" e)
      nil)))

(defun restore-full-backup (backup-file &key (create-safety-backup t))
  "Restore entire database from backup with safety checks"
  ;; Verify backup first
  (let ((verification (verify-backup backup-file)))
    (unless (gethash "valid" verification)
      (error "Backup verification failed: ~A"
             (gethash "error" verification "Unknown error"))))

  ;; Delegate to original restore function
  (hemis-v2.backup:restore-backup backup-file))

;;; Backup Comparison

(defun compare-backups (backup-file-1 backup-file-2)
  "Compare two backups and show differences"
  (let ((db1 (sqlite:connect backup-file-1))
        (db2 (sqlite:connect backup-file-2)))

    (unwind-protect
        (let ((notes1-ids (mapcar #'car
                                 (sqlite:execute-to-list db1 "SELECT id FROM notes")))
              (notes2-ids (mapcar #'car
                                 (sqlite:execute-to-list db2 "SELECT id FROM notes"))))

          (list :backup1 (file-namestring backup-file-1)
                :backup2 (file-namestring backup-file-2)
                :notes-only-in-1 (set-difference notes1-ids notes2-ids)
                :notes-only-in-2 (set-difference notes2-ids notes1-ids)
                :notes-in-both (intersection notes1-ids notes2-ids)
                :count-1 (length notes1-ids)
                :count-2 (length notes2-ids)))

      (sqlite:disconnect db1)
      (sqlite:disconnect db2))))

;;; Restore History

(defvar *restore-history* '()
  "History of restore operations")

(defun record-restore (backup-file operation &optional details)
  "Record a restore operation in history"
  (push (list :timestamp (get-universal-time)
             :backup-file (file-namestring backup-file)
             :operation operation
             :details details)
        *restore-history*))

(defun get-restore-history (&optional (limit 20))
  "Get recent restore history"
  (subseq *restore-history* 0 (min limit (length *restore-history*))))

;;; Restore Workflow Helpers

(defun suggest-backup ()
  "Suggest most recent backup for restore"
  (let ((backups (list-backups)))
    (when backups
      (get-backup-info (first backups)))))

(defun find-backup-by-date (target-date-string)
  "Find backup closest to target date (format: YYYY-MM-DD)"
  (let ((backups (list-backups))
        (target-time (parse-date-string target-date-string)))

    (when backups
      (let ((closest
              (reduce (lambda (a b)
                       (if (< (abs (- (file-write-date a) target-time))
                             (abs (- (file-write-date b) target-time)))
                           a
                           b))
                     backups)))

        (get-backup-info closest)))))

(defun parse-date-string (date-string)
  "Parse YYYY-MM-DD to universal time"
  (let ((parts (cl-ppcre:split "-" date-string)))
    (when (= (length parts) 3)
      (encode-universal-time 0 0 0
                            (parse-integer (third parts))
                            (parse-integer (second parts))
                            (parse-integer (first parts))))))
