;;;; WebSocket Event Broadcasting
;;;;
;;;; High-level API for broadcasting events to WebSocket clients

(defpackage #:hemis-v2/websocket/events
  (:use #:cl)
  (:import-from #:hemis-v2/websocket
                #:broadcast-event)
  (:import-from #:hemis-v2/websocket/handler
                #:send-to-topic
                #:make-event-message)
  (:export #:notify-note-created
           #:notify-note-updated
           #:notify-note-deleted
           #:notify-tag-created
           #:notify-tag-deleted
           #:notify-tag-renamed
           #:notify-search-indexed
           #:notify-backup-complete
           #:notify-server-event))

(in-package #:hemis-v2/websocket/events)

;;; Note events

(defun notify-note-created (note-id note-data)
  "Notify all clients that a note was created"
  (let ((message (make-event-message
                  "note-created"
                  (list :note-id note-id
                        :title (gethash "title" note-data)
                        :tags (gethash "tags" note-data))
                  "notes")))
    (send-to-topic "notes" message)
    (send-to-topic "all" message)))

(defun notify-note-updated (note-id note-data)
  "Notify all clients that a note was updated"
  (let ((message (make-event-message
                  "note-updated"
                  (list :note-id note-id
                        :title (gethash "title" note-data)
                        :updated-at (gethash "updated_at" note-data))
                  "notes")))
    (send-to-topic "notes" message)
    (send-to-topic "all" message)))

(defun notify-note-deleted (note-id)
  "Notify all clients that a note was deleted"
  (let ((message (make-event-message
                  "note-deleted"
                  (list :note-id note-id)
                  "notes")))
    (send-to-topic "notes" message)
    (send-to-topic "all" message)))

;;; Tag events

(defun notify-tag-created (tag-name note-count)
  "Notify all clients that a new tag was created"
  (let ((message (make-event-message
                  "tag-created"
                  (list :tag tag-name
                        :note-count note-count)
                  "tags")))
    (send-to-topic "tags" message)
    (send-to-topic "all" message)))

(defun notify-tag-deleted (tag-name)
  "Notify all clients that a tag was deleted"
  (let ((message (make-event-message
                  "tag-deleted"
                  (list :tag tag-name)
                  "tags")))
    (send-to-topic "tags" message)
    (send-to-topic "all" message)))

(defun notify-tag-renamed (old-name new-name)
  "Notify all clients that a tag was renamed"
  (let ((message (make-event-message
                  "tag-renamed"
                  (list :old-name old-name
                        :new-name new-name)
                  "tags")))
    (send-to-topic "tags" message)
    (send-to-topic "all" message)))

;;; Search events

(defun notify-search-indexed (indexed-count)
  "Notify all clients that search index was updated"
  (let ((message (make-event-message
                  "search-indexed"
                  (list :indexed-count indexed-count
                        :timestamp (get-universal-time))
                  "search")))
    (send-to-topic "search" message)
    (send-to-topic "all" message)))

;;; Backup events

(defun notify-backup-complete (backup-file size)
  "Notify all clients that backup completed"
  (let ((message (make-event-message
                  "backup-complete"
                  (list :file backup-file
                        :size size
                        :timestamp (get-universal-time))
                  "backup")))
    (send-to-topic "backup" message)
    (send-to-topic "all" message)))

;;; Generic server events

(defun notify-server-event (event-type data &optional topic)
  "Notify clients of a generic server event"
  (let ((message (make-event-message event-type data topic)))
    (if topic
        (send-to-topic topic message)
        (send-to-topic "all" message))))

;;; Plugin integration

(defun register-websocket-hooks ()
  "Register WebSocket event notifications with plugin system"
  (when (find-package :hemis-v2/plugins)
    (let ((register-fn (find-symbol "REGISTER-HOOK" :hemis-v2/plugins)))
      (when register-fn
        ;; Note hooks
        (funcall register-fn :after-note-create
                (lambda (note)
                  (notify-note-created (gethash "id" note) note)
                  note))

        (funcall register-fn :after-note-update
                (lambda (note)
                  (notify-note-updated (gethash "id" note) note)
                  note))

        (funcall register-fn :after-note-delete
                (lambda (note)
                  (notify-note-deleted (gethash "id" note))
                  note))

        ;; Backup hook
        (funcall register-fn :on-backup
                (lambda (backup-info)
                  (notify-backup-complete
                   (gethash "file" backup-info)
                   (gethash "size" backup-info))
                  backup-info))

        (format t "~&[WS] Event hooks registered with plugin system~%")))))
