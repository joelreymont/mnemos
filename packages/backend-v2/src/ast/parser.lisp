(in-package #:hemis-v2.ast)

(defclass ast-node ()
  ((id :initarg :id :accessor ast-node-id :type string)
   (type :initarg :type :accessor ast-node-type :type string)
   (range :initarg :range :accessor ast-node-range :type list)
   (text :initarg :text :accessor ast-node-text :type (or null string) :initform nil)
   (children :initarg :children :accessor ast-node-children :type list :initform nil)))

(defun make-ast-node (id type range &key text children)
  "Create an AST node"
  (make-instance 'ast-node
                 :id id
                 :type type
                 :range range
                 :text text
                 :children (or children '())))

(defun parse-file (file-path language)
  "Parse a file and return its AST. This is a stub implementation using simple regex-based parsing for JavaScript."
  (with-open-file (stream file-path :direction :input :if-does-not-exist nil)
    (if stream
        (let ((content (make-string-output-stream)))
          (loop for line = (read-line stream nil nil)
                while line
                do (write-line line content))
          (parse-string (get-output-stream-string content) language file-path))
        (error "File not found: ~A" file-path))))

(defun parse-string (content language &optional file-path)
  "Parse a string and return its AST. Simple regex-based implementation for JavaScript."
  (declare (ignore language))
  (let ((nodes '())
        (id-counter 0))
    (labels ((generate-id ()
               (format nil "~A-~A" (or file-path "string") (incf id-counter)))
             (find-functions (text start-line)
               (let ((matches '()))
                 (cl-ppcre:do-register-groups (name)
                     ("function\\s+(\\w+)\\s*\\(" text)
                   (let ((match-start (cl-ppcre:scan (format nil "function\\s+~A" name) text)))
                     (when match-start
                       (push (make-ast-node
                              (generate-id)
                              "function_declaration"
                              (list :start (list :line start-line :column 0)
                                    :end (list :line (+ start-line 5) :column 0))
                              :text name)
                             matches))))
                 (nreverse matches)))
             (find-classes (text start-line)
               (let ((matches '()))
                 (cl-ppcre:do-register-groups (name)
                     ("class\\s+(\\w+)" text)
                   (let ((match-start (cl-ppcre:scan (format nil "class\\s+~A" name) text)))
                     (when match-start
                       (push (make-ast-node
                              (generate-id)
                              "class_declaration"
                              (list :start (list :line start-line :column 0)
                                    :end (list :line (+ start-line 10) :column 0))
                              :text name)
                             matches))))
                 (nreverse matches)))
             (find-arrow-functions (text start-line)
               (let ((matches '()))
                 (cl-ppcre:do-register-groups (name)
                     ("const\\s+(\\w+)\\s*=\\s*\\([^)]*\\)\\s*=>" text)
                   (push (make-ast-node
                          (generate-id)
                          "arrow_function"
                          (list :start (list :line start-line :column 0)
                                :end (list :line (+ start-line 3) :column 0))
                          :text name)
                         matches))
                 (nreverse matches))))

      (setf nodes (find-functions content 1))
      (setf nodes (append nodes (find-classes content 1)))
      (setf nodes (append nodes (find-arrow-functions content 1)))

      (make-ast-node
       "root"
       "program"
       (list :start (list :line 1 :column 0)
             :end (list :line (1+ (count #\Newline content)) :column 0))
       :text (or file-path "string")
       :children nodes))))

(defun get-node-at-position (ast line column)
  "Find the AST node at the given position"
  (labels ((in-range-p (node)
             (let* ((range (ast-node-range node))
                    (start (getf range :start))
                    (end (getf range :end))
                    (start-line (getf start :line))
                    (end-line (getf end :line)))
               (and (>= line start-line)
                    (<= line end-line))))
           (find-node (node)
             (when (in-range-p node)
               (let ((child-match (find-if #'find-node (ast-node-children node))))
                 (or child-match node)))))
    (find-node ast)))

(defun get-node-range (node)
  "Get the range of an AST node"
  (ast-node-range node))

(defun get-node-type (node)
  "Get the type of an AST node"
  (ast-node-type node))

(defun get-node-children (node)
  "Get the children of an AST node"
  (ast-node-children node))

(defun node-to-plist (node)
  "Convert an AST node to a plist for JSON serialization"
  (list :id (ast-node-id node)
        :type (ast-node-type node)
        :range (ast-node-range node)
        :text (ast-node-text node)
        :children (mapcar #'node-to-plist (ast-node-children node))))
