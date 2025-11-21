;;;; tree-sitter.lisp
;;;; Real tree-sitter integration using cl-tree-sitter
;;;;
;;;; Tree-sitter is optional. If cl-tree-sitter is not available or cannot
;;;; load the native library, the system will gracefully fall back to
;;;; providing line-based code positions without full AST parsing.

(in-package :hemis.parser)

;;; Configure CFFI to look in Homebrew directories for tree-sitter libraries
;;; This allows tree-sitter to work without requiring sudo to create symlinks
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (find-package :cffi)
    (let ((homebrew-lib-paths '("/opt/homebrew/lib/"
                                "/opt/homebrew/Cellar/tree-sitter/0.25.10/lib/"
                                "/usr/local/lib/")))
      (dolist (path homebrew-lib-paths)
        (when (probe-file path)
          (pushnew (pathname path)
                   (symbol-value (find-symbol "*FOREIGN-LIBRARY-DIRECTORIES*" :cffi))
                   :test #'equal)))
      (hemis.core:log-debug "CFFI library search paths configured for tree-sitter"))))

;;; Check if cl-tree-sitter is available
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *tree-sitter-available*
    (and (find-package :cl-tree-sitter)
         (handler-case
             (progn
               (funcall (find-symbol "REGISTER-LANGUAGE" :cl-tree-sitter)
                        :test "tree-sitter-test")
               t)
           (error ()
             nil)))
    "Whether cl-tree-sitter is available and functional."))

;;; ----------------------------------------------------------------------------
;;; Language Registration
;;; ----------------------------------------------------------------------------

(defvar *ts-languages* (make-hash-table :test 'eq)
  "Hash table mapping language keywords to registered tree-sitter languages.")

(defun register-ts-language (language-keyword library-name)
  "Register a tree-sitter language parser.
   LANGUAGE-KEYWORD: e.g., :commonlisp, :javascript, :python
   LIBRARY-NAME: Name of the shared library (without extension)"
  (unless *tree-sitter-available*
    (return-from register-ts-language nil))

  (handler-case
      (progn
        (funcall (find-symbol "REGISTER-LANGUAGE" :cl-tree-sitter)
                 language-keyword library-name)
        (setf (gethash language-keyword *ts-languages*) t)
        (log-info "Registered tree-sitter language: ~A (~A)" language-keyword library-name)
        t)
    (error (e)
      (log-error "Failed to register tree-sitter language ~A: ~A" language-keyword e)
      nil)))

(defun initialize-ts-languages ()
  "Initialize tree-sitter language parsers for supported languages."
  ;; CommonLisp
  (register-ts-language :commonlisp "tree-sitter-commonlisp")

  ;; Additional languages can be added here as grammars are installed
  ;; (register-ts-language :javascript "tree-sitter-javascript")
  ;; (register-ts-language :python "tree-sitter-python")
  ;; (register-ts-language :typescript "tree-sitter-typescript")
  )

(defun ts-language-available-p (language-keyword)
  "Check if a tree-sitter language is registered."
  (gethash language-keyword *ts-languages*))

;;; ----------------------------------------------------------------------------
;;; AST Node Structure
;;; ----------------------------------------------------------------------------

(defun make-node-id (node-type start-line start-col end-line end-col)
  "Generate a stable node ID from position information.
   Format: type:startLine:startCol:endLine:endCol
   Example: defun:10:0:25:1"
  (format nil "~(~A~):~D:~D:~D:~D"
          node-type start-line start-col end-line end-col))

(defun parse-node-id (node-id)
  "Parse a node ID string back into components.
   Returns (values type start-line start-col end-line end-col)"
  (let ((parts (cl-ppcre:split ":" node-id)))
    (when (= (length parts) 5)
      (values
       (intern (string-upcase (first parts)) :keyword)
       (parse-integer (second parts))
       (parse-integer (third parts))
       (parse-integer (fourth parts))
       (parse-integer (fifth parts))))))

;;; ----------------------------------------------------------------------------
;;; Tree-Sitter Parser Implementation
;;; ----------------------------------------------------------------------------

(defclass tree-sitter-parser ()
  ((language :initarg :language
             :initform :commonlisp
             :reader parser-language
             :documentation "Language being parsed (:commonlisp, :javascript, etc.)"))
  (:documentation "Real tree-sitter parser using cl-tree-sitter."))

(defun make-tree-sitter-parser (&optional (language :commonlisp))
  "Create a new tree-sitter parser for LANGUAGE."
  (make-instance 'tree-sitter-parser :language language))

(defun convert-ts-node (ts-node)
  "Convert a tree-sitter node (S-expression) to our internal format.
   cl-tree-sitter returns nodes as:
   (:NODE-TYPE ((start-row start-col) (end-row end-col)) children...)

   We convert to:
   (:type NODE-TYPE
    :id \"type:sr:sc:er:ec\"
    :start-line sr :start-col sc
    :end-line er :end-col ec
    :text nil  ; We don't store text in the node, get it from source
    :children (...))"
  (destructuring-bind (node-type ((start-row start-col) (end-row end-col)) &rest children) ts-node
    (let ((node-id (make-node-id node-type start-row start-col end-row end-col)))
      (list :type node-type
            :id node-id
            :start-line start-row
            :start-col start-col
            :end-line end-row
            :end-col end-col
            :children (when children
                       (mapcar #'convert-ts-node children))))))

(defmethod parse-string ((parser tree-sitter-parser) source-string)
  "Parse source code string using tree-sitter.
   Returns AST in our internal format."
  (unless *tree-sitter-available*
    (error "Tree-sitter is not available"))

  (let ((language (parser-language parser)))
    (unless (ts-language-available-p language)
      (error "Tree-sitter language ~A is not registered" language))

    (handler-case
        (let* ((parse-fn (find-symbol "PARSE-STRING" :cl-tree-sitter))
               (ts-tree (funcall parse-fn language source-string))
               (converted (convert-ts-node ts-tree)))
          (log-debug "Parsed ~D characters with tree-sitter (~A)"
                     (length source-string) language)
          converted)
      (error (e)
        (log-error "Tree-sitter parse error for ~A: ~A" language e)
        (error "Failed to parse with tree-sitter: ~A" e)))))

(defmethod parse-file ((parser tree-sitter-parser) file-path)
  "Parse a file using tree-sitter."
  (let ((source (uiop:read-file-string file-path)))
    (parse-string parser source)))

;;; ----------------------------------------------------------------------------
;;; AST Query Functions
;;; ----------------------------------------------------------------------------

(defun find-node-at-position (ast line column)
  "Find the AST node at the given line/column position.
   Returns the smallest (most specific) node containing that position."
  (labels ((node-contains-p (node line col)
             "Check if a node's range contains the given position."
             (and (>= line (getf node :start-line))
                  (<= line (getf node :end-line))
                  (if (= line (getf node :start-line))
                      (>= col (getf node :start-col))
                      t)
                  (if (= line (getf node :end-line))
                      (<= col (getf node :end-col))
                      t)))

           (find-deepest (node line col)
             "Recursively find the deepest node containing the position."
             (when (node-contains-p node line col)
               (let ((children (getf node :children)))
                 (if (null children)
                     node
                     (or (some (lambda (child)
                                (find-deepest child line col))
                              children)
                         node))))))

    (find-deepest ast line column)))

(defun find-node-by-id (ast node-id)
  "Find a node in the AST by its stable ID."
  (labels ((search-tree (node)
             (cond
               ((null node) nil)
               ((string= (getf node :id) node-id) node)
               ((getf node :children)
                (some #'search-tree (getf node :children)))
               (t nil))))
    (search-tree ast)))

(defun extract-node-text (source-string node)
  "Extract the text for a node from the source string.
   Source string is the full file content."
  (let* ((start-line (getf node :start-line))
         (start-col (getf node :start-col))
         (end-line (getf node :end-line))
         (end-col (getf node :end-col))
         (lines (cl-ppcre:split "\\n" source-string)))

    (cond
      ;; Single line node
      ((= start-line end-line)
       (let ((line (nth start-line lines)))
         (when line
           (subseq line start-col (min end-col (length line))))))

      ;; Multi-line node
      (t
       (with-output-to-string (s)
         (loop for line-num from start-line to end-line
               for line = (nth line-num lines)
               when line do
                 (cond
                   ((= line-num start-line)
                    (write-string (subseq line start-col) s)
                    (terpri s))
                   ((= line-num end-line)
                    (write-string (subseq line 0 (min end-col (length line))) s))
                   (t
                    (write-line line s)))))))))

;;; ----------------------------------------------------------------------------
;;; Initialization
;;; ----------------------------------------------------------------------------

(defun tree-sitter-available-p ()
  "Check if tree-sitter is available and initialized."
  (and *tree-sitter-available*
       (find-package :cl-tree-sitter)
       (> (hash-table-count *ts-languages*) 0)))

;; Initialize languages when this file is loaded (if cl-tree-sitter is available)
(eval-when (:load-toplevel :execute)
  (when *tree-sitter-available*
    (handler-case
        (initialize-ts-languages)
      (error (e)
        (log-warn "Failed to initialize tree-sitter languages: ~A" e)
        (log-warn "Tree-sitter will not be available. System will use line-based positioning.")
        (setf *tree-sitter-available* nil)))))
