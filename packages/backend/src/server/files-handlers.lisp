;;;; files-handlers.lisp
;;;; JSON-RPC handlers for file system operations

(in-package :hemis.server)

;;; ----------------------------------------------------------------------------
;;; File System Utilities
;;; ----------------------------------------------------------------------------

(defparameter *language-extensions*
  '(("lisp" . ("lisp" "cl" "asd"))
    ("python" . ("py" "pyw"))
    ("javascript" . ("js" "jsx" "mjs"))
    ("typescript" . ("ts" "tsx"))
    ("rust" . ("rs"))
    ("go" . ("go"))
    ("c" . ("c" "h"))
    ("cpp" . ("cpp" "cc" "cxx" "hpp" "hh" "hxx"))
    ("java" . ("java"))
    ("json" . ("json"))
    ("yaml" . ("yaml" "yml"))
    ("markdown" . ("md" "markdown"))
    ("html" . ("html" "htm"))
    ("css" . ("css" "scss" "sass"))
    ("shell" . ("sh" "bash" "zsh")))
  "Map of language names to file extensions")

(defun detect-language (file-path)
  "Detect programming language from file extension"
  (let* ((extension (pathname-type file-path))
         (ext-string (when extension (string-downcase extension))))
    (if ext-string
        (or (loop for (lang . exts) in *language-extensions*
                  when (member ext-string exts :test #'string=)
                  return lang)
            "text")
        "text")))

(defun directory-p (path)
  "Check if path is a directory"
  (and (probe-file path)
       (uiop:directory-pathname-p path)))

(defun should-ignore-file-p (name)
  "Check if file/directory should be ignored"
  (or (string= name ".")
      (string= name "..")
      (and (> (length name) 0)
           (char= (char name 0) #\.))
      (string= name "node_modules")
      (string= name "__pycache__")
      (string= name "target")
      (string= name "dist")
      (string= name "build")))

(defun file-tree-node (path &key (relative-to nil))
  "Create a file tree node with metadata"
  (let* ((name (file-namestring path))
         (is-dir (directory-p path))
         (rel-path (if relative-to
                       (enough-namestring path relative-to)
                       (namestring path))))
    (list :|name| name
          :|path| (namestring path)
          :|relativePath| rel-path
          :|isDirectory| (if is-dir t :false)
          :|language| (unless is-dir (detect-language path)))))

(defun list-directory-contents (directory &key (recursive nil) (relative-to nil) (max-depth 3) (current-depth 0))
  "List directory contents as a tree structure"
  (when (> current-depth max-depth)
    (return-from list-directory-contents nil))

  (let ((entries '()))
    (handler-case
        (dolist (entry (uiop:directory-files directory))
          (let ((name (file-namestring entry)))
            (unless (should-ignore-file-p name)
              (push (file-tree-node entry :relative-to relative-to) entries))))
      (error (e)
        (log-warn "Error listing files in ~A: ~A" directory e)))

    (handler-case
        (dolist (subdir (uiop:subdirectories directory))
          (let ((name (car (last (pathname-directory subdir)))))
            (unless (should-ignore-file-p name)
              (let ((dir-node (file-tree-node subdir :relative-to relative-to)))
                (when recursive
                  (setf (getf dir-node :|children|)
                        (list-directory-contents subdir
                                               :recursive t
                                               :relative-to relative-to
                                               :max-depth max-depth
                                               :current-depth (1+ current-depth))))
                (push dir-node entries)))))
      (error (e)
        (log-warn "Error listing subdirectories in ~A: ~A" directory e)))

    (nreverse entries)))

(defun match-glob-pattern (pattern path)
  "Simple glob pattern matching (* and **)"
  (let ((pattern-regex (cl-ppcre:regex-replace-all "\\*\\*" pattern ".*")))
    (setf pattern-regex (cl-ppcre:regex-replace-all "\\*" pattern-regex "[^/]*"))
    (cl-ppcre:scan (concatenate 'string "^" pattern-regex "$") path)))

;;; ----------------------------------------------------------------------------
;;; File Operations
;;; ----------------------------------------------------------------------------

(defun read-file-contents (file-path)
  "Read file contents and return as string"
  (handler-case
      (with-open-file (stream file-path :direction :input
                             :if-does-not-exist nil
                             :external-format :utf-8)
        (if stream
            (let ((contents (make-string (file-length stream))))
              (read-sequence contents stream)
              contents)
            nil))
    (error (e)
      (log-error "Error reading file ~A: ~A" file-path e)
      nil)))

;;; ----------------------------------------------------------------------------
;;; API Handlers
;;; ----------------------------------------------------------------------------

(defun handle-files-list (params)
  "Handle files.list method - list directory contents"
  (let ((project-path (getf params :|projectPath|))
        (pattern (getf params :|pattern|))
        (recursive (getf params :|recursive|)))

    (handler-case
        (progn
          (unless project-path
            (return-from handle-files-list
              (make-error-response nil -32602 "projectPath is required")))

          (let* ((dir-path (uiop:ensure-directory-pathname project-path))
                 (entries (list-directory-contents dir-path
                                                  :recursive recursive
                                                  :relative-to dir-path)))
            ;; Filter by pattern if provided
            (when pattern
              (setf entries
                    (remove-if-not
                     (lambda (entry)
                       (match-glob-pattern pattern (getf entry :|relativePath|)))
                     entries)))

            (list :|files| entries
                  :|count| (length entries))))
      (error (e)
        (log-error "Error listing files: ~A" e)
        (make-error-response nil -32603 (format nil "Failed to list files: ~A" e))))))

(defun handle-files-read (params)
  "Handle files.read method - read file contents"
  (let ((file-path (getf params :|filePath|)))

    (handler-case
        (progn
          (unless file-path
            (return-from handle-files-read
              (make-error-response nil -32602 "filePath is required")))

          (let ((probe (probe-file file-path)))
            (unless probe
              (return-from handle-files-read
                (make-error-response nil -32602 "File not found")))

            (when (directory-p probe)
              (return-from handle-files-read
                (make-error-response nil -32602 "Path is a directory, not a file")))

            (let ((contents (read-file-contents file-path)))
              (unless contents
                (return-from handle-files-read
                  (make-error-response nil -32603 "Failed to read file")))

              (list :|filePath| file-path
                    :|content| contents
                    :|language| (detect-language file-path)
                    :|size| (with-open-file (s file-path) (file-length s))))))
      (error (e)
        (log-error "Error reading file: ~A" e)
        (make-error-response nil -32603 (format nil "Failed to read file: ~A" e))))))

(defun handle-files-parse (params)
  "Handle files.parse method - parse file with tree-sitter"
  (let ((file-path (getf params :|filePath|))
        (content (getf params :|content|)))

    (handler-case
        (progn
          (unless file-path
            (return-from handle-files-parse
              (make-error-response nil -32602 "filePath is required")))

          ;; For now, return a stub indicating tree-sitter integration needed
          ;; This will be implemented in Task 2.2
          (list :|filePath| file-path
                :|language| (detect-language file-path)
                :|parsed| :false
                :|message| "Tree-sitter parsing not yet implemented"
                :|ast| (list)))
      (error (e)
        (log-error "Error parsing file: ~A" e)
        (make-error-response nil -32603 (format nil "Failed to parse file: ~A" e))))))

;;; Register file handlers
(defun register-files-handlers ()
  "Register all file system API handlers"
  (register-handler "files.list" #'handle-files-list)
  (register-handler "files.read" #'handle-files-read)
  (register-handler "files.parse" #'handle-files-parse))
