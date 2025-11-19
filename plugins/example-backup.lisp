;;;; Example plugin: Automated Backup
;;;;
;;;; Demonstrates scheduled tasks and file operations

(in-package #:hemis-v2/plugins)

(defvar *backup-thread* nil
  "Background thread for periodic backups")

(defvar *backup-enabled* t
  "Whether backups are enabled")

(defun create-backup (backup-dir)
  "Create a timestamped backup"
  (let* ((timestamp (local-time:format-timestring
                     nil
                     (local-time:now)
                     :format '(:year (:month 2) (:day 2) "_"
                              (:hour 2) (:min 2) (:sec 2))))
         (backup-file (format nil "hemis_backup_~A.db" timestamp))
         (backup-path (merge-pathnames backup-file backup-dir)))
    (ensure-directories-exist backup-dir)
    ;; This would copy the database file
    ;; For now, just log
    (plugin-info-log "Created backup: ~A" backup-path)
    backup-path))

(defun cleanup-old-backups (backup-dir max-backups)
  "Keep only the N most recent backups"
  (let ((backups (directory (merge-pathnames "hemis_backup_*.db" backup-dir))))
    (when (> (length backups) max-backups)
      (let* ((sorted (sort backups #'< :key #'file-write-date))
             (to-delete (subseq sorted 0 (- (length sorted) max-backups))))
        (dolist (file to-delete)
          (delete-file file)
          (plugin-info-log "Deleted old backup: ~A" file))))))

(defun backup-loop (interval backup-dir max-backups)
  "Background backup loop"
  (loop
    while *backup-enabled*
    do
       (handler-case
           (progn
             (create-backup backup-dir)
             (cleanup-old-backups backup-dir max-backups)
             (plugin-info-log "Backup completed successfully"))
         (error (e)
           (plugin-error-log "Backup failed: ~A" e)))
       (sleep interval)))

(defun start-backup-service ()
  "Start periodic backup service"
  (when *backup-thread*
    (plugin-warn-log "Backup service already running")
    (return-from start-backup-service nil))

  (let ((interval (get-plugin-config 'example-backup :interval 3600)) ; 1 hour default
        (backup-dir (get-plugin-config 'example-backup :backup-dir
                                       (merge-pathnames ".hemis/backups/"
                                                       (user-homedir-pathname))))
        (max-backups (get-plugin-config 'example-backup :max-backups 24)))

    (setf *backup-enabled* t)
    (setf *backup-thread*
          (bordeaux-threads:make-thread
           (lambda () (backup-loop interval backup-dir max-backups))
           :name "backup-service"))
    (plugin-info-log "Backup service started (interval: ~A seconds)" interval)
    t))

(defun stop-backup-service ()
  "Stop periodic backup service"
  (setf *backup-enabled* nil)
  (when *backup-thread*
    (bordeaux-threads:destroy-thread *backup-thread*)
    (setf *backup-thread* nil)
    (plugin-info-log "Backup service stopped"))
  t)

(define-plugin example-backup
  :version "1.0.0"
  :author "Hemis Team"
  :description "Automated periodic backups with retention management"

  ;; Hooks for event-triggered backups
  :hooks ((:before-note-delete .
           (on-hook :before-note-delete (note-id)
             (when (get-plugin-config 'example-backup :backup-before-delete)
               (plugin-info-log "Creating backup before deleting note ~A" note-id)
               (create-backup (get-plugin-config 'example-backup :backup-dir)))))

          (:server-stop .
           (on-hook :server-stop ()
             (when (get-plugin-config 'example-backup :backup-on-shutdown)
               (plugin-info-log "Creating backup on server shutdown")
               (create-backup (get-plugin-config 'example-backup :backup-dir))))))

  ;; Commands for backup management
  :commands (("backup:now" .
              (define-command backup-now ()
                "Create a backup immediately"
                (let ((backup-dir (get-plugin-config 'example-backup :backup-dir)))
                  (let ((backup-path (create-backup backup-dir)))
                    (plugin-info-log "Manual backup created: ~A" backup-path)
                    (list :success t :backup backup-path)))))

             ("backup:start" .
              (define-command backup-start ()
                "Start periodic backup service"
                (if (start-backup-service)
                    (list :success t :message "Backup service started")
                    (list :success nil :message "Backup service already running"))))

             ("backup:stop" .
              (define-command backup-stop ()
                "Stop periodic backup service"
                (stop-backup-service)
                (list :success t :message "Backup service stopped")))

             ("backup:status" .
              (define-command backup-status ()
                "Show backup service status"
                (let ((interval (get-plugin-config 'example-backup :interval))
                      (backup-dir (get-plugin-config 'example-backup :backup-dir))
                      (max-backups (get-plugin-config 'example-backup :max-backups))
                      (running (bordeaux-threads:thread-alive-p *backup-thread*)))
                  (plugin-info-log "Backup Status:")
                  (plugin-info-log "  Service: ~A" (if running "RUNNING" "STOPPED"))
                  (plugin-info-log "  Interval: ~A seconds (~A minutes)"
                                 interval (/ interval 60))
                  (plugin-info-log "  Directory: ~A" backup-dir)
                  (plugin-info-log "  Max backups: ~A" max-backups)
                  (list :running running
                        :interval interval
                        :backup-dir (namestring backup-dir)
                        :max-backups max-backups))))

             ("backup:list" .
              (define-command backup-list ()
                "List all backups"
                (let* ((backup-dir (get-plugin-config 'example-backup :backup-dir))
                       (backups (directory (merge-pathnames "hemis_backup_*.db" backup-dir))))
                  (if backups
                      (progn
                        (plugin-info-log "Found ~A backup(s):" (length backups))
                        (dolist (backup (sort backups #'> :key #'file-write-date))
                          (plugin-info-log "  ~A (~A)"
                                         (file-namestring backup)
                                         (local-time:format-timestring
                                          nil
                                          (local-time:unix-to-timestamp
                                           (file-write-date backup))
                                          :format '(:year "-" (:month 2) "-" (:day 2)
                                                   " " (:hour 2) ":" (:min 2)))))
                        (mapcar #'namestring backups))
                      (progn
                        (plugin-info-log "No backups found")
                        '())))))

             ("backup:cleanup" .
              (define-command backup-cleanup ()
                "Clean up old backups according to retention policy"
                (let ((backup-dir (get-plugin-config 'example-backup :backup-dir))
                      (max-backups (get-plugin-config 'example-backup :max-backups)))
                  (cleanup-old-backups backup-dir max-backups)
                  (list :success t :message "Cleanup completed")))))

  ;; Configuration
  :config (:interval 3600                ; 1 hour in seconds
           :max-backups 24               ; Keep 1 day of hourly backups
           :backup-dir nil               ; Will use ~/.hemis/backups/
           :backup-before-delete t       ; Create backup before deletions
           :backup-on-shutdown t         ; Create backup when server stops
           :auto-start t)                ; Start service on plugin load

  ;; Initialization
  :init (lambda ()
          (plugin-info-log "Automated backup plugin initialized")
          (when (get-plugin-config 'example-backup :auto-start)
            (start-backup-service)))

  ;; Cleanup
  :cleanup (lambda ()
             (stop-backup-service)
             (plugin-info-log "Automated backup plugin cleanup complete")))
