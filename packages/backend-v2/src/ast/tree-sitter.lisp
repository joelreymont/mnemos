(defpackage #:hemis-v2.ast.tree-sitter
  (:use #:cl)
  (:export
   ;; Initialization
   #:initialize-tree-sitter
   #:register-language
   #:*supported-languages*

   ;; Parsing
   #:parse-file
   #:parse-string
   #:parse-with-cache

   ;; Language detection
   #:detect-language
   #:language-from-extension

   ;; AST traversal
   #:walk-tree
   #:find-nodes-by-type
   #:get-node-text
   #:get-node-range

   ;; Integration with existing AST system
   #:tree-sitter-to-hemis-ast
   #:extract-functions
   #:extract-classes
   #:extract-symbols))

(in-package #:hemis-v2.ast.tree-sitter)

;;; Configuration

(defparameter *tree-sitter-available* nil
  "Whether tree-sitter is available (cl-tree-sitter loaded)")

(defparameter *supported-languages* nil
  "Alist of (language-keyword . parser-library-name)")

(defparameter *language-extensions*
  '((:c . ("c" "h"))
    (:cpp . ("cpp" "cxx" "cc" "hpp" "hxx" "hh"))
    (:javascript . ("js" "mjs"))
    (:typescript . ("ts" "tsx"))
    (:python . ("py"))
    (:go . ("go"))
    (:rust . ("rs"))
    (:lisp . ("lisp" "cl" "asd"))
    (:java . ("java"))
    (:ruby . ("rb"))
    (:php . ("php"))
    (:swift . ("swift"))
    (:kotlin . ("kt" "kts")))
  "Mapping of languages to file extensions")

;;; Initialization

(defun check-tree-sitter-availability ()
  "Check if cl-tree-sitter is available"
  (handler-case
      (progn
        (require :cl-tree-sitter)
        t)
    (error ()
      nil)))

(defun initialize-tree-sitter (&key parser-dir)
  "Initialize tree-sitter and register available language parsers

Parameters:
  parser-dir - Directory containing tree-sitter parser .so files
               (default: /usr/lib/tree-sitter/ or ~/.local/lib/tree-sitter/)"
  (setf *tree-sitter-available* (check-tree-sitter-availability))

  (unless *tree-sitter-available*
    (hemis-v2.logging:log-warn "cl-tree-sitter not available, falling back to regex parser")
    (return-from initialize-tree-sitter nil))

  ;; Set parser library path if provided
  (when parser-dir
    (setf cffi:*foreign-library-directories*
          (cons parser-dir cffi:*foreign-library-directories*)))

  ;; Try to register available parsers
  (hemis-v2.logging:log-info "Initializing tree-sitter...")

  (flet ((try-register (lang lib-name)
           (handler-case
               (progn
                 (funcall (find-symbol "REGISTER-LANGUAGE" :cl-tree-sitter)
                         lang lib-name)
                 (push (cons lang lib-name) *supported-languages*)
                 (hemis-v2.logging:log-info (format nil "Registered tree-sitter parser: ~A" lang))
                 t)
             (error (e)
               (hemis-v2.logging:log-warn
                (format nil "Failed to register ~A parser: ~A" lang e))
               nil))))

    ;; Try to register common parsers
    (try-register :c "tree-sitter-c")
    (try-register :cpp "tree-sitter-cpp")
    (try-register :javascript "tree-sitter-javascript")
    (try-register :typescript "tree-sitter-typescript")
    (try-register :python "tree-sitter-python")
    (try-register :go "tree-sitter-go")
    (try-register :rust "tree-sitter-rust")
    (try-register :lisp "tree-sitter-commonlisp")
    (try-register :java "tree-sitter-java")
    (try-register :ruby "tree-sitter-ruby"))

  (hemis-v2.logging:log-info
   (format nil "Tree-sitter initialized with ~D languages" (length *supported-languages*)))

  t)

(defun register-language (language library-name)
  "Manually register a language parser

Parameters:
  language - Keyword for the language (e.g., :python)
  library-name - Name of the parser library (e.g., \"tree-sitter-python\")"
  (when *tree-sitter-available*
    (funcall (find-symbol "REGISTER-LANGUAGE" :cl-tree-sitter)
            language library-name)
    (pushnew (cons language library-name) *supported-languages* :test #'equal)))

;;; Language Detection

(defun language-from-extension (file-path)
  "Detect language from file extension"
  (let ((extension (pathname-type file-path)))
    (when extension
      (setf extension (string-downcase extension))
      (loop for (lang . exts) in *language-extensions*
            when (member extension exts :test #'string=)
            return lang))))

(defun detect-language (file-path &optional content)
  "Detect language from file path and optionally content

Returns language keyword or NIL if not detected"
  (declare (ignore content))  ; TODO: Could use content-based detection
  (language-from-extension file-path))

;;; Parsing Functions

(defun parse-string (language source-code)
  "Parse source code string using tree-sitter

Returns nested s-expression representation of the syntax tree"
  (unless *tree-sitter-available*
    (error "Tree-sitter not available"))

  (unless (assoc language *supported-languages*)
    (error "Language ~A not registered. Available: ~{~A~^, ~}"
           language (mapcar #'car *supported-languages*)))

  (handler-case
      (funcall (find-symbol "PARSE-STRING" :cl-tree-sitter)
              language source-code)
    (error (e)
      (hemis-v2.logging:log-error
       (format nil "Failed to parse with tree-sitter: ~A" e))
      (error e))))

(defun parse-file (file-path &key (language (detect-language file-path)))
  "Parse a file using tree-sitter

Parameters:
  file-path - Path to file to parse
  language - Language keyword (auto-detected if not provided)

Returns syntax tree as nested s-expression"
  (unless language
    (error "Could not detect language for ~A" file-path))

  (let ((source-code (alexandria:read-file-into-string file-path)))
    (parse-string language source-code)))

(defun parse-with-cache (file-path)
  "Parse file with AST caching

Checks cache first, parses if not cached"
  (multiple-value-bind (cached-ast found-p)
      (hemis-v2.cache:get-cached-ast file-path)
    (if found-p
        (progn
          (hemis-v2.logging:log-debug
           (format nil "AST cache hit: ~A" file-path))
          cached-ast)
        (progn
          (hemis-v2.logging:log-debug
           (format nil "AST cache miss: ~A" file-path))
          (let ((ast (parse-file file-path)))
            (hemis-v2.cache:cache-ast file-path ast)
            ast)))))

;;; AST Traversal

(defun walk-tree (tree visitor-fn)
  "Walk syntax tree depth-first, calling visitor-fn on each node

visitor-fn receives: (node-type children text-content range)"
  (labels ((walk (node)
             (cond
               ;; Leaf node (string)
               ((stringp node)
                (funcall visitor-fn :leaf nil node nil))

               ;; Internal node (list)
               ((and (consp node) (keywordp (car node)))
                (let* ((node-type (car node))
                       (children (cdr node)))
                  (funcall visitor-fn node-type children nil nil)
                  (dolist (child children)
                    (walk child))))

               ;; Other (skip)
               (t nil))))
    (walk tree)))

(defun find-nodes-by-type (tree node-type)
  "Find all nodes of a specific type in the tree"
  (let ((results nil))
    (walk-tree tree
               (lambda (type children text range)
                 (declare (ignore children text range))
                 (when (eq type node-type)
                   (push type results))))
    (nreverse results)))

(defun get-node-text (node source-code)
  "Extract source code text for a node (if range info available)"
  ;; Note: Current cl-tree-sitter API doesn't provide byte offsets
  ;; This is a placeholder for future enhancement
  (declare (ignore node source-code))
  nil)

(defun get-node-range (node)
  "Get byte range (start . end) for a node"
  ;; Placeholder - cl-tree-sitter API doesn't currently expose ranges
  (declare (ignore node))
  nil)

;;; Hemis AST Integration

(defun tree-sitter-to-hemis-ast (tree language file-path)
  "Convert tree-sitter AST to Hemis internal AST format"
  ;; This maintains compatibility with existing Hemis AST structure
  (list :type :file
        :language language
        :path file-path
        :tree tree
        :parser :tree-sitter))

(defun extract-functions (tree language)
  "Extract function definitions from syntax tree"
  (let ((function-nodes
          (case language
            (:c (find-nodes-by-type tree :function-definition))
            (:cpp (find-nodes-by-type tree :function-definition))
            (:javascript (find-nodes-by-type tree :function-declaration))
            (:typescript (find-nodes-by-type tree :function-declaration))
            (:python (find-nodes-by-type tree :function-definition))
            (:go (find-nodes-by-type tree :function-declaration))
            (:rust (find-nodes-by-type tree :function-item))
            (:lisp (find-nodes-by-type tree :defun))
            (:java (find-nodes-by-type tree :method-declaration))
            (t nil))))
    function-nodes))

(defun extract-classes (tree language)
  "Extract class definitions from syntax tree"
  (case language
    ((:cpp :java :typescript :python)
     (find-nodes-by-type tree :class-definition))
    (:rust
     (find-nodes-by-type tree :struct-item))
    (:go
     (find-nodes-by-type tree :type-declaration))
    (t nil)))

(defun extract-symbols (tree language)
  "Extract important symbols (functions, classes, etc.) from tree"
  (append (extract-functions tree language)
          (extract-classes tree language)))

;;; Fallback to Regex Parser

(defun parse-with-fallback (file-path)
  "Parse file with tree-sitter, fall back to regex parser if unavailable"
  (if *tree-sitter-available*
      (handler-case
          (parse-with-cache file-path)
        (error (e)
          (hemis-v2.logging:log-warn
           (format nil "Tree-sitter failed for ~A: ~A. Using fallback parser." file-path e))
          (hemis-v2.ast:parse-file file-path)))  ; Fallback to regex parser
      (hemis-v2.ast:parse-file file-path)))

;;; Example usage:
;;;
;;; ;; Initialize on startup
;;; (initialize-tree-sitter)
;;;
;;; ;; Parse a file
;;; (parse-file "src/main.rs")  ; Auto-detects Rust
;;;
;;; ;; Parse with explicit language
;;; (parse-string :python "def hello(): pass")
;;;
;;; ;; Extract functions
;;; (let ((tree (parse-file "src/utils.js")))
;;;   (extract-functions tree :javascript))
;;;
;;; ;; Walk tree
;;; (walk-tree tree
;;;   (lambda (type children text range)
;;;     (format t "Node: ~A~%" type)))
;;;
;;; ;; With caching
;;; (parse-with-cache "large-file.py")  ; Cached on subsequent calls
