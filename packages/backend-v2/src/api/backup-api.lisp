;;;; Backup API Endpoints
;;;;
;;;; JSON-RPC API for backup and restore operations

(defpackage #:hemis-v2/api/backup
  (:use #:cl)
  (:export #:handle-backup-request))

(in-package #:hemis-v2/api/backup)

;;; RPC Handlers

(defun handle-backup-request (method params)
  "Handle backup-related RPC requests"
  (cond
    ;; Backup operations
    ((string= method "backup.create")
     (handle-create-backup params))

    ((string= method "backup.list")
     (handle-list-backups params))

    ((string= method "backup.info")
     (handle-backup-info params))

    ((string= method "backup.verify")
     (handle-verify-backup params))

    ((string= method "backup.preview")
     (handle-preview-backup params))

    ;; Restore operations
    ((string= method "backup.restore")
     (handle-restore-backup params))

    ((string= method "backup.restore-selective")
     (handle-restore-selective params))

    ((string= method "backup.restore-history")
     (handle-restore-history params))

    ;; Comparison and analysis
    ((string= method "backup.compare")
     (handle-compare-backups params))

    ((string= method "backup.suggest")
     (handle-suggest-backup params))

    ((string= method "backup.find-by-date")
     (handle-find-by-date params))

    ;; Auto-backup control
    ((string= method "backup.auto-start")
     (handle-auto-start params))

    ((string= method "backup.auto-stop")
     (handle-auto-stop params))

    ((string= method "backup.auto-status")
     (handle-auto-status params))

    (t
     (error "Unknown backup method: ~A" method))))

;;; Backup Operations

(defun handle-create-backup (params)
  "Create a new backup"
  (declare (ignore params))
  (let ((backup-file (hemis-v2.backup:create-backup)))
    (if backup-file
        (hemis-v2/backup/restore:get-backup-info backup-file)
        (error "Backup creation failed"))))

(defun handle-list-backups (params)
  "List all available backups"
  (let ((limit (or (cdr (assoc :limit params)) 50)))
    (let ((backups (hemis-v2.backup:list-backups)))
      (list :backups (mapcar #'hemis-v2/backup/restore:get-backup-info
                            (subseq backups 0 (min limit (length backups))))
            :total (length backups)))))

(defun handle-backup-info (params)
  "Get detailed information about a backup"
  (let ((file (cdr (assoc :file params))))
    (unless file
      (error "Parameter 'file' is required"))

    (hemis-v2/backup/restore:get-backup-info file)))

(defun handle-verify-backup (params)
  "Verify integrity of a backup"
  (let ((file (cdr (assoc :file params))))
    (unless file
      (error "Parameter 'file' is required"))

    (hemis-v2/backup/restore:verify-backup file)))

(defun handle-preview-backup (params)
  "Preview contents of a backup"
  (let ((file (cdr (assoc :file params)))
        (limit (or (cdr (assoc :limit params)) 100)))

    (unless file
      (error "Parameter 'file' is required"))

    (hemis-v2/backup/restore:preview-backup file :limit limit)))

;;; Restore Operations

(defun handle-restore-backup (params)
  "Restore full backup"
  (let ((file (cdr (assoc :file params)))
        (verify (cdr (assoc :verify params))))

    (unless file
      (error "Parameter 'file' is required"))

    ;; Verify if requested (default: true)
    (when (or (null verify) verify)
      (let ((verification (hemis-v2/backup/restore:verify-backup file)))
        (unless (gethash "valid" verification)
          (error "Backup verification failed"))))

    ;; Perform restore
    (let ((result (hemis-v2/backup/restore:restore-full-backup file)))
      (hemis-v2/backup/restore:record-restore file "full-restore")

      (list :success result
            :message "Backup restored successfully"
            :file (file-namestring file)))))

(defun handle-restore-selective (params)
  "Restore selected notes from backup"
  (let ((file (cdr (assoc :file params)))
        (note-ids (cdr (assoc :note-ids params)))
        (merge (cdr (assoc :merge params))))

    (unless file
      (error "Parameter 'file' is required"))

    (unless note-ids
      (error "Parameter 'note-ids' is required"))

    (let ((result (hemis-v2/backup/restore:restore-selective
                   file note-ids :merge merge)))

      (hemis-v2/backup/restore:record-restore file "selective-restore" result)

      result)))

(defun handle-restore-history (params)
  "Get restore operation history"
  (let ((limit (or (cdr (assoc :limit params)) 20)))
    (list :history (hemis-v2/backup/restore:get-restore-history limit))))

;;; Comparison and Analysis

(defun handle-compare-backups (params)
  "Compare two backups"
  (let ((file1 (cdr (assoc :file1 params)))
        (file2 (cdr (assoc :file2 params))))

    (unless (and file1 file2)
      (error "Parameters 'file1' and 'file2' are required"))

    (hemis-v2/backup/restore:compare-backups file1 file2)))

(defun handle-suggest-backup (params)
  "Suggest most recent backup"
  (declare (ignore params))
  (or (hemis-v2/backup/restore:suggest-backup)
      (error "No backups available")))

(defun handle-find-by-date (params)
  "Find backup by date"
  (let ((date (cdr (assoc :date params))))
    (unless date
      (error "Parameter 'date' is required (format: YYYY-MM-DD)"))

    (or (hemis-v2/backup/restore:find-backup-by-date date)
        (error "No backup found near date ~A" date))))

;;; Auto-backup Control

(defun handle-auto-start (params)
  "Start automatic backups"
  (let ((interval (or (cdr (assoc :interval params)) 3600))
        (retention (or (cdr (assoc :retention params)) 7)))

    (hemis-v2.backup:start-auto-backup :interval interval :retention retention)

    (list :success t
          :message "Auto-backup started"
          :interval interval
          :retention retention)))

(defun handle-auto-stop (params)
  "Stop automatic backups"
  (declare (ignore params))
  (hemis-v2.backup:stop-auto-backup)

  (list :success t
        :message "Auto-backup stopped"))

(defun handle-auto-status (params)
  "Get auto-backup status"
  (declare (ignore params))
  (hemis-v2.backup:auto-backup-status))
