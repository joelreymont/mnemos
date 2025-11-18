(in-package #:hemis-v2.api)

(defun notes-create (params)
  "Create a new note"
  (let ((title (gethash "title" params))
        (content (gethash "content" params))
        (file-path (gethash "file_path" params))
        (ast-node-id (gethash "ast_node_id" params))
        (ast-node-type (gethash "ast_node_type" params))
        (ast-node-range (gethash "ast_node_range" params))
        (color (gethash "color" params)))

    (let ((note (hemis-v2.notes:create-note
                 :title title
                 :content content
                 :file-path file-path
                 :ast-node-id ast-node-id
                 :ast-node-type ast-node-type
                 :ast-node-range ast-node-range
                 :color color)))

      (when note
        (hemis-v2.notes:update-note-links (hemis-v2.notes:note-id note)))

      (list :success t
            :note (when note (hemis-v2.notes:note-to-plist note))))))

(defun notes-get (params)
  "Get a note by ID"
  (let ((id (gethash "id" params)))
    (let ((note (hemis-v2.notes:get-note id)))
      (if note
          (list :success t
                :note (hemis-v2.notes:note-to-plist note))
          (list :success nil
                :error "Note not found")))))

(defun notes-update (params)
  "Update a note"
  (let ((id (gethash "id" params))
        (title (gethash "title" params))
        (content (gethash "content" params))
        (color (gethash "color" params)))

    (let ((note (hemis-v2.notes:update-note id
                                            :title title
                                            :content content
                                            :color color)))

      (when note
        (hemis-v2.notes:update-note-links id)
        (when title
          (hemis-v2.notes:update-note-title-in-links id title)))

      (list :success t
            :note (when note (hemis-v2.notes:note-to-plist note))))))

(defun notes-delete (params)
  "Delete a note"
  (let ((id (gethash "id" params)))
    (hemis-v2.notes:delete-note id)
    (list :success t)))

(defun notes-list (params)
  "List notes with optional filters"
  (let ((file-path (gethash "file_path" params))
        (tag (gethash "tag" params))
        (search (gethash "search" params))
        (limit (gethash "limit" params))
        (offset (gethash "offset" params)))

    (let ((notes (hemis-v2.notes:list-notes
                  :file-path file-path
                  :tag tag
                  :search search
                  :limit limit
                  :offset offset)))

      (list :success t
            :notes (mapcar #'hemis-v2.notes:note-to-plist notes)
            :total (length notes)))))

(defun notes-backlinks (params)
  "Get backlinks for a note"
  (let ((id (gethash "id" params)))
    (let ((backlinks (hemis-v2.notes:get-backlinks id)))
      (list :success t
            :backlinks (mapcar #'hemis-v2.notes:note-to-plist backlinks)))))
