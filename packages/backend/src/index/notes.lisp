;;;; notes.lisp
;;;; Notes management for Hemis

(in-package :hemis.index)

;;; ----------------------------------------------------------------------------
;;; Notes Storage
;;; ----------------------------------------------------------------------------

(defparameter *notes-table* (make-string-hash-table 100)
  "Global notes table mapping note IDs to note structures.")

(defparameter *location-notes-index* (make-string-hash-table 100)
  "Index mapping file paths to lists of note IDs.")

;;; ----------------------------------------------------------------------------
;;; Note Operations
;;; ----------------------------------------------------------------------------

(defun add-note (note)
  "Add a note to the notes system."
  (let ((id (slot-value note 'hemis.core::id))
        (location (slot-value note 'hemis.core::location)))
    (setf (gethash id *notes-table*) note)
    ;; Index by location
    (when location
      (let ((file-path (slot-value location 'hemis.core::file-path)))
        (push id (gethash file-path *location-notes-index*))))
    (log-info "Added note: ~A" id)
    note))

(defun find-note (note-id)
  "Find a note by ID."
  (gethash note-id *notes-table*))

(defun find-notes-for-location (file-path)
  "Find all notes attached to a specific file."
  (let ((note-ids (gethash file-path *location-notes-index*)))
    (mapcar #'find-note note-ids)))

(defun update-note (note-id new-content)
  "Update the content of a note."
  (let ((note (find-note note-id)))
    (when note
      (setf (slot-value note 'hemis.core::content) new-content)
      (setf (slot-value note 'hemis.core::modified) (hemis.core:timestamp))
      (log-info "Updated note: ~A" note-id)
      note)))

(defun remove-note (note-id)
  "Remove a note."
  (let ((note (find-note note-id)))
    (when note
      (let ((location (slot-value note 'hemis.core::location)))
        (when location
          (let ((file-path (slot-value location 'hemis.core::file-path)))
            (setf (gethash file-path *location-notes-index*)
                  (remove note-id (gethash file-path *location-notes-index*)
                          :test #'string=)))))
      (remhash note-id *notes-table*)
      (log-info "Removed note: ~A" note-id))))

;;; ----------------------------------------------------------------------------
;;; Notes Queries
;;; ----------------------------------------------------------------------------

(defun all-notes ()
  "Get all notes."
  (loop for note being the hash-values of *notes-table*
        collect note))

(defun notes-by-tag (tag)
  "Find all notes with a specific tag."
  (loop for note being the hash-values of *notes-table*
        when (member tag (slot-value note 'hemis.core::tags) :test #'string=)
        collect note))

(defun clear-notes ()
  "Clear all notes."
  (clrhash *notes-table*)
  (clrhash *location-notes-index*)
  (log-info "Cleared all notes"))
