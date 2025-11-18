;;;; Example plugin: Logger
;;;;
;;;; Demonstrates hook usage by logging all note operations

(in-package #:hemis-v2/plugins)

(define-plugin example-logger
  :version "1.0.0"
  :author "Hemis Team"
  :description "Logs all note operations for debugging and auditing"

  ;; Hooks for logging
  :hooks ((:before-note-create .
           (on-hook :before-note-create (note-data)
             (plugin-info-log "Creating note with title: ~A"
                            (getf note-data :title))))

          (:after-note-create .
           (on-hook :after-note-create (note-id note-data)
             (plugin-info-log "Note created: ID=~A, Title=~A"
                            note-id
                            (getf note-data :title))))

          (:before-note-update .
           (on-hook :before-note-update (note-id updates)
             (plugin-info-log "Updating note ~A with: ~A"
                            note-id
                            updates)))

          (:after-note-update .
           (on-hook :after-note-update (note-id updates)
             (plugin-info-log "Note ~A updated successfully" note-id)))

          (:before-note-delete .
           (on-hook :before-note-delete (note-id)
             (plugin-warn-log "Deleting note ~A" note-id)))

          (:after-note-delete .
           (on-hook :after-note-delete (note-id)
             (plugin-warn-log "Note ~A deleted" note-id)))

          (:ast-element-attached .
           (on-hook :ast-element-attached (note-id ast-data)
             (plugin-info-log "AST element attached to note ~A: ~A"
                            note-id
                            (getf ast-data :type)))))

  ;; Commands for log management
  :commands (("logger:stats" .
              (define-command logger-stats ()
                "Show logger statistics"
                (let ((stats (load-plugin-data 'example-logger 'stats
                                              '(:notes-created 0
                                                :notes-updated 0
                                                :notes-deleted 0))))
                  (plugin-info-log "Logger Statistics:")
                  (plugin-info-log "  Notes created: ~A" (getf stats :notes-created))
                  (plugin-info-log "  Notes updated: ~A" (getf stats :notes-updated))
                  (plugin-info-log "  Notes deleted: ~A" (getf stats :notes-deleted))
                  stats)))

             ("logger:clear" .
              (define-command logger-clear ()
                "Clear logger statistics"
                (save-plugin-data 'example-logger 'stats
                                 '(:notes-created 0
                                   :notes-updated 0
                                   :notes-deleted 0))
                (plugin-info-log "Logger statistics cleared")
                t)))

  ;; Configuration
  :config (:log-level :info
           :max-log-entries 1000
           :log-to-file nil)

  ;; Initialization
  :init (lambda ()
          (plugin-info-log "Logger plugin initialized")
          (plugin-info-log "Log level: ~A"
                         (get-plugin-config 'example-logger :log-level))
          ;; Initialize stats if not exist
          (unless (load-plugin-data 'example-logger 'stats nil)
            (save-plugin-data 'example-logger 'stats
                             '(:notes-created 0
                               :notes-updated 0
                               :notes-deleted 0))))

  ;; Cleanup
  :cleanup (lambda ()
             (plugin-info-log "Logger plugin cleanup complete")))
