;;;; notes-handlers.lisp
;;;; JSON-RPC handlers for notes API

(in-package :hemis.server)

;;; ----------------------------------------------------------------------------
;;; Notes API Handlers
;;; ----------------------------------------------------------------------------

(defun handle-notes-create (params)
  "Handle notes.create method"
  (handler-case
      (let ((note-id (hemis.storage:create-note params)))
        ;; Return the full note object
        (hemis.storage:get-note note-id))
    (error (e)
      (log-error "Error creating note: ~A" e)
      (make-error-response nil -32603 (format nil "Failed to create note: ~A" e)))))

(defun handle-notes-update (params)
  "Handle notes.update method"
  (let ((id (getf params :|id|)))
    (handler-case
        (if (hemis.storage:update-note params)
            ;; Return updated note
            (hemis.storage:get-note id)
            (make-error-response id -32603 "Failed to update note"))
      (error (e)
        (log-error "Error updating note: ~A" e)
        (make-error-response id -32603 (format nil "Failed to update note: ~A" e))))))

(defun handle-notes-delete (params)
  "Handle notes.delete method"
  (let ((id (getf params :|id|)))
    (handler-case
        (list :|success| (if (hemis.storage:delete-note id) t :false))
      (error (e)
        (log-error "Error deleting note: ~A" e)
        (make-error-response id -32603 (format nil "Failed to delete note: ~A" e))))))

(defun handle-notes-get (params)
  "Handle notes.get method"
  (let ((id (getf params :|id|)))
    (handler-case
        (let ((note (hemis.storage:get-note id)))
          (if note
              note
              (make-error-response id -32602 "Note not found")))
      (error (e)
        (log-error "Error getting note: ~A" e)
        (make-error-response id -32603 (format nil "Failed to get note: ~A" e))))))

(defun handle-notes-list (params)
  "Handle notes.list method"
  (handler-case
      (list :|notes| (hemis.storage:list-notes params))
    (error (e)
      (log-error "Error listing notes: ~A" e)
      (make-error-response nil -32603 (format nil "Failed to list notes: ~A" e)))))

(defun handle-notes-search (params)
  "Handle notes.search method"
  (let ((query (getf params :|query|)))
    (handler-case
        (list :|notes| (hemis.storage:search-notes query))
      (error (e)
        (log-error "Error searching notes: ~A" e)
        (make-error-response nil -32603 (format nil "Failed to search notes: ~A" e))))))

(defun handle-notes-backlinks (params)
  "Handle notes.backlinks method"
  (let ((note-id (getf params :|noteId|)))
    (handler-case
        (list :|notes| (hemis.storage:get-backlinks note-id))
      (error (e)
        (log-error "Error getting backlinks: ~A" e)
        (make-error-response note-id -32603 (format nil "Failed to get backlinks: ~A" e))))))

(defun handle-notes-update-title (params)
  "Handle notes.updateTitle method"
  (let ((id (getf params :|id|))
        (new-title (getf params :|newTitle|)))
    (handler-case
        (hemis.storage:update-note-title id new-title)
      (error (e)
        (log-error "Error updating note title: ~A" e)
        (make-error-response id -32603 (format nil "Failed to update title: ~A" e))))))

;;; Register notes handlers
(defun register-notes-handlers ()
  "Register all notes API handlers"
  (register-handler "notes.create" #'handle-notes-create)
  (register-handler "notes.update" #'handle-notes-update)
  (register-handler "notes.delete" #'handle-notes-delete)
  (register-handler "notes.get" #'handle-notes-get)
  (register-handler "notes.list" #'handle-notes-list)
  (register-handler "notes.search" #'handle-notes-search)
  (register-handler "notes.backlinks" #'handle-notes-backlinks)
  (register-handler "notes.updateTitle" #'handle-notes-update-title))
