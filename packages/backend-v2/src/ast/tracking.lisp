(in-package #:hemis-v2.ast)

(defvar *tracked-nodes* (make-hash-table :test 'equal)
  "Hash table mapping file paths to their AST nodes")

(defun track-node (file-path node)
  "Track an AST node for a file"
  (let ((file-nodes (gethash file-path *tracked-nodes*)))
    (pushnew node file-nodes :test #'equal :key #'ast-node-id)
    (setf (gethash file-path *tracked-nodes*) file-nodes)))

(defun untrack-node (file-path node-id)
  "Stop tracking an AST node"
  (let ((file-nodes (gethash file-path *tracked-nodes*)))
    (setf (gethash file-path *tracked-nodes*)
          (remove node-id file-nodes :test #'string= :key #'ast-node-id))))

(defun get-tracked-nodes (file-path)
  "Get all tracked nodes for a file"
  (gethash file-path *tracked-nodes*))

(defun clear-tracked-nodes (file-path)
  "Clear all tracked nodes for a file"
  (remhash file-path *tracked-nodes*))

(defun reparse-and-update (file-path language)
  "Re-parse a file and update tracked nodes"
  (let* ((old-nodes (get-tracked-nodes file-path))
         (new-ast (parse-file file-path language))
         (new-nodes (flatten-ast new-ast)))

    (dolist (old-node old-nodes)
      (let ((old-id (ast-node-id old-node))
            (old-type (ast-node-type old-node)))
        (let ((new-node (find-if (lambda (n)
                                   (and (string= (ast-node-type n) old-type)
                                        (string= (ast-node-text n)
                                                (ast-node-text old-node))))
                                 new-nodes)))
          (if new-node
              (track-node file-path new-node)
              (handle-node-deletion file-path old-id)))))

    new-ast))

(defun flatten-ast (node)
  "Flatten an AST into a list of all nodes"
  (cons node
        (mapcan #'flatten-ast (ast-node-children node))))
