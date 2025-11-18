(in-package #:hemis-v2.notes)

(defparameter *note-link-regex*
  "\\[\\[([^\\]]+)\\]id://([0-9]+)\\]"
  "Regex to match note links in format [[Title]id://123]")

(defun parse-note-links (content)
  "Extract all note links from markdown content"
  (let ((links '()))
    (cl-ppcre:do-register-groups (title id-str) (*note-link-regex* content)
      (let ((id (parse-integer id-str :junk-allowed t)))
        (when id
          (push (list :title title :id id) links))))
    (nreverse links)))

(defun create-link (source-note-id target-note-id)
  "Create a link from source note to target note"
  (handler-case
      (progn
        (execute-non-query
         "INSERT OR IGNORE INTO note_links (source_note_id, target_note_id)
          VALUES (?, ?)"
         source-note-id target-note-id)
        t)
    (error (e)
      (format t "Error creating link: ~A~%" e)
      nil)))

(defun delete-link (source-note-id target-note-id)
  "Delete a link between two notes"
  (execute-non-query
   "DELETE FROM note_links
    WHERE source_note_id = ? AND target_note_id = ?"
   source-note-id target-note-id))

(defun get-links (note-id)
  "Get all outgoing links from a note"
  (mapcar (lambda (row) (getf row :|target_note_id|))
          (execute-query
           "SELECT target_note_id FROM note_links WHERE source_note_id = ?"
           note-id)))

(defun get-backlinks (note-id)
  "Get all notes that link to this note"
  (mapcar #'row-to-note
          (execute-query
           "SELECT n.* FROM notes n
            JOIN note_links nl ON n.id = nl.source_note_id
            WHERE nl.target_note_id = ?
            ORDER BY n.updated_at DESC"
           note-id)))

(defun update-note-links (note-id)
  "Update links based on the note's content"
  (let* ((note (get-note note-id))
         (content (note-content note))
         (new-links (parse-note-links content))
         (new-target-ids (mapcar (lambda (link) (getf link :id)) new-links))
         (existing-target-ids (get-links note-id)))

    (dolist (existing-id existing-target-ids)
      (unless (member existing-id new-target-ids)
        (delete-link note-id existing-id)))

    (dolist (new-id new-target-ids)
      (create-link note-id new-id))))

(defun format-note-link (note)
  "Format a note reference for insertion"
  (format nil "[[~A]id://~A]" (note-title note) (note-id note)))

(defun update-note-title-in-links (note-id new-title)
  "Update all references to a note when its title changes"
  (let ((backlink-notes (get-backlinks note-id)))
    (dolist (backlink-note backlink-notes)
      (let* ((old-content (note-content backlink-note))
             (old-link-pattern (format nil "\\[\\[[^\\]]+\\]id://~A\\]" note-id))
             (new-link (format nil "[[~A]id://~A]" new-title note-id))
             (new-content (cl-ppcre:regex-replace-all old-link-pattern
                                                      old-content
                                                      new-link)))
        (when (not (string= old-content new-content))
          (update-note (note-id backlink-note) :content new-content))))))

(defun find-broken-links ()
  "Find links that point to non-existent notes"
  (execute-query
   "SELECT nl.source_note_id, nl.target_note_id
    FROM note_links nl
    LEFT JOIN notes n ON nl.target_note_id = n.id
    WHERE n.id IS NULL"))

(defun delete-broken-links ()
  "Delete all links that point to non-existent notes"
  (execute-non-query
   "DELETE FROM note_links
    WHERE target_note_id NOT IN (SELECT id FROM notes)"))
