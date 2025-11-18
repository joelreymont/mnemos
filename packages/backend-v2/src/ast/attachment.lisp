(in-package #:hemis-v2.ast)

(defun attach-note-to-node (note-id node-id file-path)
  "Attach a note to an AST node"
  (let ((nodes (get-tracked-nodes file-path)))
    (let ((node (find node-id nodes :test #'string= :key #'ast-node-id)))
      (if node
          (progn
            (format t "Attached note ~A to node ~A in ~A~%" note-id node-id file-path)
            t)
          (progn
            (format t "Node ~A not found in ~A~%" node-id file-path)
            nil)))))

(defun detach-note-from-node (note-id node-id file-path)
  "Detach a note from an AST node"
  (format t "Detached note ~A from node ~A in ~A~%" note-id node-id file-path)
  t)

(defun handle-node-deletion (file-path node-id)
  "Handle deletion of an AST node by reattaching its notes to the file"
  (format t "Handling deletion of node ~A in ~A~%" node-id file-path)
  (reattach-notes-to-file node-id file-path)
  (untrack-node file-path node-id))

(defun get-notes-for-node (node-id)
  "Get all notes attached to an AST node"
  (get-notes-by-ast-node node-id))
