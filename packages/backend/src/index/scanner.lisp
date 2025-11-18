;;;; scanner.lisp
;;;; File scanning for Hemis indexing

(in-package :hemis.index)

;;; ----------------------------------------------------------------------------
;;; File Type Detection
;;; ----------------------------------------------------------------------------

(defparameter *indexable-extensions*
  '("lisp" "cl" "asd" "py" "js" "ts" "tsx" "jsx" "rs" "go" "java" "c" "cpp" "h" "hpp")
  "List of file extensions that should be indexed.")

(defparameter *exclude-patterns*
  '("node_modules" ".git" "dist" "build" "target" ".hemis")
  "Directory patterns to exclude from indexing.")

(defun should-index-file-p (path)
  "Check if a file should be indexed based on its extension and path."
  (let ((extension (pathname-type path))
        (path-str (namestring path)))
    (and extension
         (member extension *indexable-extensions* :test #'string-equal)
         (not (some (lambda (pattern)
                      (search pattern path-str :test #'string-equal))
                    *exclude-patterns*)))))

;;; ----------------------------------------------------------------------------
;;; Directory Scanning
;;; ----------------------------------------------------------------------------

(defun scan-directory (root &key (recursive t))
  "Scan a directory for files to index.
   Returns a list of file paths that should be indexed."
  (let ((files '()))
    (uiop:collect-sub*directories
     (uiop:ensure-directory-pathname root)
     (constantly t)
     (constantly recursive)
     (lambda (dir)
       (dolist (file (uiop:directory-files dir))
         (when (should-index-file-p file)
           (push file files)))))
    (nreverse files)))

(defun scan-file (path)
  "Scan a single file and return basic file info."
  (when (probe-file path)
    (let ((file-info (make-file-info)))
      (setf (slot-value file-info 'hemis.core::path) (namestring path))
      (setf (slot-value file-info 'hemis.core::size) (with-open-file (s path) (file-length s)))
      (setf (slot-value file-info 'hemis.core::modified) (file-write-date path))
      (setf (slot-value file-info 'hemis.core::language)
            (intern (string-upcase (or (pathname-type path) "unknown")) :keyword))
      file-info)))

;;; ----------------------------------------------------------------------------
;;; Symbol Extraction
;;; ----------------------------------------------------------------------------

(defun extract-symbols-from-file (path)
  "Extract symbols from a file using the appropriate parser.
   Returns a list of symbol-info structures."
  (handler-case
      (let* ((extension (pathname-type path))
             (language (cond
                        ((member extension '("lisp" "cl" "asd") :test #'string-equal) :lisp)
                        ((member extension '("py") :test #'string-equal) :python)
                        ((member extension '("ts" "tsx") :test #'string-equal) :typescript)
                        (t :unknown))))
        (if (eq language :lisp)
            ;; Use parser module if available
            (if (find-package :hemis.parser)
                (funcall (find-symbol "EXTRACT-LISP-SYMBOLS" :hemis.parser) path)
                ;; Fallback: return empty list if parser not loaded
                (progn
                  (log-warn "Parser module not loaded, skipping symbol extraction for: ~A" path)
                  nil))
            ;; Non-Lisp files: placeholder
            (progn
              (log-info "Symbol extraction not yet implemented for language: ~A" language)
              nil)))
    (error (e)
      (log-error "Failed to extract symbols from ~A: ~A" path e)
      nil)))

;;; ----------------------------------------------------------------------------
;;; Incremental Scanning
;;; ----------------------------------------------------------------------------

(defun file-modified-since-p (path timestamp)
  "Check if a file has been modified since a given timestamp."
  (when (probe-file path)
    (> (file-write-date path) timestamp)))

(defun find-modified-files (files since-timestamp)
  "Find files that have been modified since a timestamp."
  (remove-if-not
   (lambda (file)
     (file-modified-since-p file since-timestamp))
   files))
