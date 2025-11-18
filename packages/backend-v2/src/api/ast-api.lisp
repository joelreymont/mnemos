(in-package #:hemis-v2.api)

(defun ast-parse (params)
  "Parse a file and return its AST"
  (let ((file-path (gethash "file_path" params))
        (language (gethash "language" params "javascript")))

    (handler-case
        (let ((ast (hemis-v2.ast:parse-file file-path language)))
          (list :success t
                :ast (hemis-v2.ast:node-to-plist ast)
                :language language
                :file-path file-path))
      (error (e)
        (list :success nil
              :error (format nil "Parse error: ~A" e))))))

(defun ast-node-info (params)
  "Get information about the AST node at a position"
  (let ((file-path (gethash "file_path" params))
        (line (gethash "line" params))
        (column (gethash "column" params))
        (language (gethash "language" params "javascript")))

    (handler-case
        (let* ((ast (hemis-v2.ast:parse-file file-path language))
               (node (hemis-v2.ast:get-node-at-position ast line column)))
          (if node
              (list :success t
                    :node (hemis-v2.ast:node-to-plist node))
              (list :success nil
                    :error "No node found at position")))
      (error (e)
        (list :success nil
              :error (format nil "Error: ~A" e))))))
