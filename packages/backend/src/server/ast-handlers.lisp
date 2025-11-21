;;;; ast-handlers.lisp
;;;; JSON-RPC handlers for AST operations using real tree-sitter

(in-package :hemis.server)

;;; ----------------------------------------------------------------------------
;;; AST Utilities
;;; ----------------------------------------------------------------------------

(defun detect-language-from-extension (file-path)
  "Detect programming language from file extension.
   Returns a keyword suitable for tree-sitter parser selection."
  (let ((extension (pathname-type (pathname file-path))))
    (cond
      ((member extension '("lisp" "cl" "asd") :test #'string-equal) :commonlisp)
      ((member extension '("js") :test #'string-equal) :javascript)
      ((member extension '("ts" "tsx") :test #'string-equal) :typescript)
      ((member extension '("py") :test #'string-equal) :python)
      ((member extension '("rs") :test #'string-equal) :rust)
      ((member extension '("c" "h") :test #'string-equal) :c)
      ((member extension '("cpp" "cc" "cxx" "hpp") :test #'string-equal) :cpp)
      (t :commonlisp)))) ; default to Lisp

(defun convert-ast-node-to-json (node)
  "Convert internal AST node format to JSON-RPC response format."
  (list :|type| (string-downcase (string (getf node :type)))
        :|nodeId| (getf node :id)
        :|range| (list :|start| (list :|line| (getf node :start-line)
                                      :|column| (getf node :start-col))
                       :|end| (list :|line| (getf node :end-line)
                                    :|column| (getf node :end-col)))
        :|children| (when (getf node :children)
                     (mapcar #'convert-ast-node-to-json (getf node :children)))))

;;; ----------------------------------------------------------------------------
;;; AST API Handlers
;;; ----------------------------------------------------------------------------

(defun handle-ast-node-at (params)
  "Handle ast.nodeAt method - get AST node at cursor position using tree-sitter"
  (let ((file-path (getf params :|filePath|))
        (line (getf params :|line|))
        (column (getf params :|column|)))

    (handler-case
        (progn
          (unless file-path
            (return-from handle-ast-node-at
              (make-error-response nil -32602 "filePath is required")))

          (unless (and line column)
            (return-from handle-ast-node-at
              (make-error-response nil -32602 "line and column are required")))

          ;; Check if tree-sitter is available
          (unless (hemis.parser:tree-sitter-available-p)
            (return-from handle-ast-node-at
              (list :|filePath| file-path
                    :|line| line
                    :|column| column
                    :|node| (list :|type| "unavailable"
                                  :|nodeId| (hemis.parser:make-node-id "unavailable" line column line column)
                                  :|text| "Tree-sitter not available"
                                  :|range| (list :|start| (list :|line| line :|column| column)
                                               :|end| (list :|line| line :|column| column)))
                    :|message| "Tree-sitter is not initialized")))

          ;; Parse the file with tree-sitter
          (let* ((language (detect-language-from-extension file-path))
                 (parser (make-instance 'hemis.parser:tree-sitter-parser :language language))
                 (source (uiop:read-file-string file-path))
                 (ast (hemis.parser:parse-string parser source))
                 (node (hemis.parser:find-node-at-position ast line column)))

            (if node
                (let ((node-text (hemis.parser:extract-node-text source node)))
                  (list :|filePath| file-path
                        :|line| line
                        :|column| column
                        :|node| (list :|type| (string-downcase (string (getf node :type)))
                                      :|nodeId| (getf node :id)
                                      :|text| node-text
                                      :|range| (list :|start| (list :|line| (getf node :start-line)
                                                                    :|column| (getf node :start-col))
                                                     :|end| (list :|line| (getf node :end-line)
                                                                  :|column| (getf node :end-col))))))
                (list :|filePath| file-path
                      :|line| line
                      :|column| column
                      :|node| :null
                      :|message| "No AST node found at the given position"))))
      (error (e)
        (log-error "Error getting AST node: ~A" e)
        (make-error-response nil -32603 (format nil "Failed to get AST node: ~A" e))))))

(defun handle-ast-node-by-id (params)
  "Handle ast.nodeById method - retrieve node by stable ID using tree-sitter"
  (let ((node-id (getf params :|nodeId|))
        (file-path (getf params :|filePath|)))

    (handler-case
        (progn
          (unless node-id
            (return-from handle-ast-node-by-id
              (make-error-response nil -32602 "nodeId is required")))

          (unless file-path
            (return-from handle-ast-node-by-id
              (make-error-response nil -32602 "filePath is required")))

          ;; Check if tree-sitter is available
          (unless (hemis.parser:tree-sitter-available-p)
            (return-from handle-ast-node-by-id
              (list :|nodeId| node-id
                    :|filePath| file-path
                    :|found| :false
                    :|message| "Tree-sitter is not initialized")))

          (multiple-value-bind (node-type start-line start-col end-line end-col)
              (hemis.parser:parse-node-id node-id)
            (unless node-type
              (return-from handle-ast-node-by-id
                (make-error-response nil -32602 "Invalid nodeId format")))

            ;; Parse the file and find the node
            (let* ((language (detect-language-from-extension file-path))
                   (parser (make-instance 'hemis.parser:tree-sitter-parser :language language))
                   (source (uiop:read-file-string file-path))
                   (ast (hemis.parser:parse-string parser source))
                   (node (hemis.parser:find-node-by-id ast node-id)))

              (if node
                  (let ((node-text (hemis.parser:extract-node-text source node)))
                    (list :|nodeId| node-id
                          :|filePath| file-path
                          :|found| :true
                          :|node| (list :|type| (string-downcase (string (getf node :type)))
                                        :|text| node-text
                                        :|range| (list :|start| (list :|line| (getf node :start-line)
                                                                      :|column| (getf node :start-col))
                                                       :|end| (list :|line| (getf node :end-line)
                                                                    :|column| (getf node :end-col))))))
                  ;; Node not found - code may have changed
                  (list :|nodeId| node-id
                        :|filePath| file-path
                        :|found| :false
                        :|orphaned| :true
                        :|originalPosition| (list :|start| (list :|line| start-line :|column| start-col)
                                                :|end| (list :|line| end-line :|column| end-col))
                        :|message| "Node not found at original position - code may have changed")))))
      (error (e)
        (log-error "Error getting AST node by ID: ~A" e)
        (make-error-response nil -32603 (format nil "Failed to get AST node by ID: ~A" e))))))

;;; Register AST handlers
(defun register-ast-handlers ()
  "Register all AST API handlers"
  (register-handler "ast.nodeAt" #'handle-ast-node-at)
  (register-handler "ast.nodeById" #'handle-ast-node-by-id))
