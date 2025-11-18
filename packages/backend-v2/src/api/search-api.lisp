(in-package #:hemis-v2.api)

(defun search-notes (params)
  "Search notes"
  (let ((query (gethash "q" params))
        (tags (gethash "tags" params))
        (file-path (gethash "file_path" params))
        (limit (gethash "limit" params 20))
        (offset (gethash "offset" params 0)))

    (if query
        (let ((results (hemis-v2.notes:search-notes query
                                                    :file-path file-path
                                                    :tags tags
                                                    :limit limit
                                                    :offset offset)))
          (list :success t
                :notes (mapcar #'hemis-v2.notes:note-to-plist results)
                :total (length results)))
        (list :success nil
              :error "Query parameter required"))))

(defun search-suggestions (params)
  "Get search suggestions for autocomplete"
  (let ((prefix (gethash "prefix" params))
        (limit (gethash "limit" params 10)))

    (let ((suggestions (hemis-v2.notes:get-search-suggestions prefix :limit limit)))
      (list :success t
            :suggestions (mapcar #'hemis-v2.notes:note-to-plist suggestions)))))
