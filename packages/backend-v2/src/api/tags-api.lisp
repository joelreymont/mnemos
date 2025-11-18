(in-package #:hemis-v2.api)

(defun tags-create (params)
  "Create a tag"
  (let ((path (gethash "path" params)))
    (let ((tag (hemis-v2.tags:ensure-tag-hierarchy path)))
      (list :success t
            :tag tag))))

(defun tags-tree (params)
  "Get the tag tree"
  (declare (ignore params))
  (let ((tree (hemis-v2.tags:get-tag-tree)))
    (list :success t
          :tree tree)))

(defun tags-notes (params)
  "Get notes with a specific tag"
  (let ((tag-id (gethash "tag_id" params))
        (include-children (gethash "include_children" params)))

    (let ((notes (hemis-v2.tags:get-notes-by-tag tag-id
                                                   :include-children include-children)))
      (list :success t
            :notes (mapcar #'hemis-v2.notes:note-to-plist
                          (mapcar #'hemis-v2.notes:row-to-note notes))))))
