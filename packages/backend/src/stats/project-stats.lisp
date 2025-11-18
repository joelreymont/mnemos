(in-package #:hemis.stats)

;;;; Project Statistics Module
;;;;
;;;; Analyzes codebases to provide comprehensive statistics:
;;;; - File and line counts by language
;;;; - Symbol counts (functions, classes, etc.)
;;;; - Code complexity metrics
;;;; - Language distribution
;;;; - Git activity metrics (if available)

;;; ===========================================================================
;;; Data Structures
;;; ===========================================================================

(defstruct file-stats
  "Statistics for a single file."
  (path "" :type string)
  (language :unknown :type keyword)
  (lines 0 :type integer)
  (code-lines 0 :type integer)
  (comment-lines 0 :type integer)
  (blank-lines 0 :type integer)
  (symbols nil :type list))  ; List of symbol counts by type

(defstruct language-stats
  "Aggregated statistics for a language."
  (name :unknown :type keyword)
  (files 0 :type integer)
  (lines 0 :type integer)
  (code-lines 0 :type integer)
  (comment-lines 0 :type integer)
  (blank-lines 0 :type integer)
  (symbols 0 :type integer))

(defstruct project-stats
  "Overall project statistics."
  (root-path "" :type string)
  (file-counts nil :type list)        ; (language . count) alist
  (line-counts nil :type list)        ; (language . lines) alist
  (symbol-counts nil :type list)      ; (language . symbols) alist
  (language-breakdown nil :type list) ; List of language-stats
  (complexity-metrics nil :type list) ; Various complexity metrics
  (git-metrics nil :type list)        ; Git-related metrics
  (total-files 0 :type integer)
  (total-lines 0 :type integer)
  (total-symbols 0 :type integer))

;;; ===========================================================================
;;; Language Detection
;;; ===========================================================================

(defparameter *language-extensions*
  '((:lisp . ("lisp" "cl" "asd" "lsp"))
    (:python . ("py" "pyw" "pyx"))
    (:typescript . ("ts" "tsx"))
    (:javascript . ("js" "jsx" "mjs" "cjs"))
    (:go . ("go"))
    (:rust . ("rs"))
    (:java . ("java"))
    (:c . ("c" "h"))
    (:cpp . ("cpp" "cc" "cxx" "hpp" "hxx"))
    (:ruby . ("rb"))
    (:php . ("php"))
    (:shell . ("sh" "bash" "zsh"))
    (:markdown . ("md" "markdown"))
    (:json . ("json"))
    (:yaml . ("yaml" "yml"))
    (:xml . ("xml"))
    (:html . ("html" "htm"))
    (:css . ("css" "scss" "sass"))
    (:sql . ("sql")))
  "Mapping of languages to file extensions.")

(defparameter *excluded-directories*
  '("node_modules" ".git" "dist" "build" "target" "out" ".next"
    "__pycache__" ".cache" "coverage" ".pytest_cache" ".venv"
    "vendor" "pkg" "bin" "obj" ".idea" ".vscode")
  "Directories to exclude from analysis.")

(defun get-language-from-extension (file-path)
  "Determine language from file extension."
  (let ((ext (pathname-type file-path)))
    (when ext
      (loop for (lang . extensions) in *language-extensions*
            when (member ext extensions :test #'string-equal)
            return lang))))

(defun is-source-file-p (file-path)
  "Check if file is a recognized source file."
  (not (null (get-language-from-extension file-path))))

(defun is-excluded-directory-p (dir-name)
  "Check if directory should be excluded from analysis."
  (member dir-name *excluded-directories* :test #'string-equal))

;;; ===========================================================================
;;; File Analysis
;;; ===========================================================================

(defun count-lines (file-path)
  "Count total lines in file."
  (handler-case
      (with-open-file (stream file-path :direction :input)
        (loop for line = (read-line stream nil nil)
              while line
              count t))
    (error (e)
      (log-warning "stats" "Failed to read file ~A: ~A" file-path e)
      0)))

(defun is-blank-line-p (line)
  "Check if line is blank (whitespace only)."
  (or (string= line "")
      (every (lambda (c) (member c '(#\Space #\Tab #\Newline))) line)))

(defun is-comment-line-p (line language)
  "Check if line is a comment based on language."
  (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
    (case language
      ((:lisp)
       (or (and (> (length trimmed) 0)
                (char= (char trimmed 0) #\;))
           (and (> (length trimmed) 1)
                (string= (subseq trimmed 0 2) "#|"))))
      ((:python :shell :ruby)
       (and (> (length trimmed) 0)
            (char= (char trimmed 0) #\#)))
      ((:javascript :typescript :java :c :cpp :go :rust)
       (or (and (> (length trimmed) 1)
                (string= (subseq trimmed 0 2) "//"))
           (and (> (length trimmed) 1)
                (string= (subseq trimmed 0 2) "/*"))))
      ((:html :xml)
       (and (> (length trimmed) 3)
            (string= (subseq trimmed 0 4) "<!--")))
      ((:css)
       (and (> (length trimmed) 1)
            (string= (subseq trimmed 0 2) "/*")))
      (otherwise nil))))

(defun count-code-lines (file-path language)
  "Count non-comment, non-blank lines."
  (handler-case
      (with-open-file (stream file-path :direction :input)
        (loop for line = (read-line stream nil nil)
              while line
              unless (or (is-blank-line-p line)
                        (is-comment-line-p line language))
              count t))
    (error (e)
      (log-warning "stats" "Failed to analyze file ~A: ~A" file-path e)
      0)))

(defun count-comment-lines (file-path language)
  "Count comment lines."
  (handler-case
      (with-open-file (stream file-path :direction :input)
        (loop for line = (read-line stream nil nil)
              while line
              when (and (not (is-blank-line-p line))
                       (is-comment-line-p line language))
              count t))
    (error (e)
      (log-warning "stats" "Failed to analyze comments in ~A: ~A" file-path e)
      0)))

(defun count-blank-lines (file-path)
  "Count blank lines."
  (handler-case
      (with-open-file (stream file-path :direction :input)
        (loop for line = (read-line stream nil nil)
              while line
              when (is-blank-line-p line)
              count t))
    (error (e)
      (log-warning "stats" "Failed to count blank lines in ~A: ~A" file-path e)
      0)))

;;; ===========================================================================
;;; Symbol Counting
;;; ===========================================================================

(defun count-symbols-in-file (file-path language)
  "Count symbols (functions, classes, etc.) in file.
  Returns alist of (symbol-type . count)."
  (handler-case
      (case language
        (:lisp (count-lisp-symbols file-path))
        (:python (count-python-symbols file-path))
        ((:typescript :javascript) (count-ts-symbols file-path))
        (otherwise nil))
    (error (e)
      (log-warning "stats" "Failed to count symbols in ~A: ~A" file-path e)
      nil)))

(defun count-lisp-symbols (file-path)
  "Count Lisp symbols (defun, defclass, etc.)."
  (let ((functions 0)
        (classes 0)
        (macros 0)
        (generics 0))
    (with-open-file (stream file-path :direction :input)
      (loop for line = (read-line stream nil nil)
            while line
            do (progn
                 (when (scan "\\(defun\\s+" line) (incf functions))
                 (when (scan "\\(defclass\\s+" line) (incf classes))
                 (when (scan "\\(defmacro\\s+" line) (incf macros))
                 (when (scan "\\(defgeneric\\s+" line) (incf generics)))))
    (list (cons :function functions)
          (cons :class classes)
          (cons :macro macros)
          (cons :generic generics))))

(defun count-python-symbols (file-path)
  "Count Python symbols (def, class)."
  (let ((functions 0)
        (classes 0))
    (with-open-file (stream file-path :direction :input)
      (loop for line = (read-line stream nil nil)
            while line
            do (progn
                 (when (scan "^\\s*def\\s+" line) (incf functions))
                 (when (scan "^\\s*class\\s+" line) (incf classes)))))
    (list (cons :function functions)
          (cons :class classes))))

(defun count-ts-symbols (file-path)
  "Count TypeScript/JavaScript symbols."
  (let ((functions 0)
        (classes 0)
        (interfaces 0)
        (types 0))
    (with-open-file (stream file-path :direction :input)
      (loop for line = (read-line stream nil nil)
            while line
            do (progn
                 (when (scan "\\bfunction\\s+" line) (incf functions))
                 (when (scan "\\bclass\\s+" line) (incf classes))
                 (when (scan "\\binterface\\s+" line) (incf interfaces))
                 (when (scan "\\btype\\s+\\w+\\s*=" line) (incf types))
                 ;; Arrow functions
                 (when (scan "=>\\s*[\\{\\(]" line) (incf functions)))))
    (list (cons :function functions)
          (cons :class classes)
          (cons :interface interfaces)
          (cons :type types))))

(defun total-symbol-count (symbol-alist)
  "Get total count from symbol alist."
  (reduce #'+ (mapcar #'cdr symbol-alist) :initial-value 0))

;;; ===========================================================================
;;; File and Directory Traversal
;;; ===========================================================================

(defun analyze-file (file-path)
  "Analyze a single file and return file-stats."
  (let* ((language (get-language-from-extension file-path))
         (total-lines (count-lines file-path))
         (code-lines (count-code-lines file-path language))
         (comment-lines (count-comment-lines file-path language))
         (blank-lines (count-blank-lines file-path))
         (symbols (count-symbols-in-file file-path language)))
    (make-file-stats
     :path (namestring file-path)
     :language (or language :unknown)
     :lines total-lines
     :code-lines code-lines
     :comment-lines comment-lines
     :blank-lines blank-lines
     :symbols symbols)))

(defun collect-source-files (directory)
  "Recursively collect all source files in directory."
  (let ((files nil))
    (labels ((traverse (dir)
               ;; Add files from this directory
               (dolist (file (directory-files dir))
                 (when (is-source-file-p file)
                   (push file files)))
               ;; Recurse into subdirectories
               (dolist (subdir (subdirectories dir))
                 (let ((dir-name (car (last (pathname-directory subdir)))))
                   (unless (is-excluded-directory-p dir-name)
                     (traverse subdir))))))
      (traverse (uiop:ensure-directory-pathname directory)))
    (nreverse files)))

;;; ===========================================================================
;;; Project Analysis
;;; ===========================================================================

(defun aggregate-by-language (file-stats-list)
  "Aggregate file statistics by language."
  (let ((lang-table (make-hash-table :test #'eq)))
    ;; Accumulate stats
    (dolist (fstats file-stats-list)
      (let* ((lang (file-stats-language fstats))
             (lstats (or (gethash lang lang-table)
                        (make-language-stats :name lang))))
        (incf (language-stats-files lstats))
        (incf (language-stats-lines lstats) (file-stats-lines fstats))
        (incf (language-stats-code-lines lstats) (file-stats-code-lines fstats))
        (incf (language-stats-comment-lines lstats) (file-stats-comment-lines fstats))
        (incf (language-stats-blank-lines lstats) (file-stats-blank-lines fstats))
        (incf (language-stats-symbols lstats)
              (total-symbol-count (file-stats-symbols fstats)))
        (setf (gethash lang lang-table) lstats)))
    ;; Convert to list
    (loop for lang being the hash-keys of lang-table
          using (hash-value stats)
          collect stats)))

(defun analyze-project (&optional (root-path (getcwd)))
  "Analyze entire project and return project-stats."
  (log-info "stats" "Analyzing project at ~A" root-path)
  (let* ((files (collect-source-files root-path))
         (file-stats (mapcar #'analyze-file files))
         (lang-breakdown (aggregate-by-language file-stats))
         (total-files (length file-stats))
         (total-lines (reduce #'+ file-stats :key #'file-stats-lines :initial-value 0))
         (total-symbols (reduce #'+ file-stats
                               :key (lambda (fs)
                                     (total-symbol-count (file-stats-symbols fs)))
                               :initial-value 0)))
    (log-info "stats" "Found ~D files, ~D lines, ~D symbols"
             total-files total-lines total-symbols)
    (make-project-stats
     :root-path (namestring root-path)
     :language-breakdown lang-breakdown
     :total-files total-files
     :total-lines total-lines
     :total-symbols total-symbols
     :file-counts (mapcar (lambda (ls)
                           (cons (language-stats-name ls)
                                 (language-stats-files ls)))
                         lang-breakdown)
     :line-counts (mapcar (lambda (ls)
                           (cons (language-stats-name ls)
                                 (language-stats-lines ls)))
                         lang-breakdown)
     :symbol-counts (mapcar (lambda (ls)
                             (cons (language-stats-name ls)
                                   (language-stats-symbols ls)))
                           lang-breakdown)
     :complexity-metrics (calculate-complexity-metrics file-stats)
     :git-metrics (collect-git-metrics root-path))))

;;; ===========================================================================
;;; Complexity Metrics
;;; ===========================================================================

(defun calculate-complexity-metrics (file-stats-list)
  "Calculate various complexity metrics."
  (let* ((file-count (length file-stats-list))
         (avg-file-size (if (zerop file-count)
                           0
                           (/ (reduce #'+ file-stats-list
                                     :key #'file-stats-lines
                                     :initial-value 0)
                              file-count)))
         (avg-symbols (if (zerop file-count)
                         0
                         (/ (reduce #'+ file-stats-list
                                   :key (lambda (fs)
                                         (total-symbol-count (file-stats-symbols fs)))
                                   :initial-value 0)
                            file-count)))
         (largest (subseq (sort (copy-list file-stats-list)
                               #'>
                               :key #'file-stats-lines)
                         0 (min 5 file-count))))
    (list (cons :average-file-size avg-file-size)
          (cons :average-symbols-per-file avg-symbols)
          (cons :largest-files (mapcar (lambda (fs)
                                        (cons (file-stats-path fs)
                                              (file-stats-lines fs)))
                                      largest)))))

(defun collect-git-metrics (root-path)
  "Collect Git-related metrics if available."
  (handler-case
      (when (is-git-repository-p root-path)
        (let* ((repo (make-git-repository root-path))
               (commits (get-commit-history repo :limit 1000))
               (authors (remove-duplicates
                        (mapcar #'commit-author commits)
                        :test #'string=))
               (hotspots (get-hotspots repo :limit 10)))
          (list (cons :total-commits (length commits))
                (cons :total-authors (length authors))
                (cons :current-branch (repository-current-branch repo))
                (cons :hotspots hotspots))))
    (error (e)
      (log-warning "stats" "Failed to collect Git metrics: ~A" e)
      nil)))

;;; ===========================================================================
;;; Reporting
;;; ===========================================================================

(defun format-stats-report (stats &optional (stream t))
  "Format project statistics as a human-readable report."
  (format stream "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
  (format stream "Project Statistics~%")
  (format stream "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
  (format stream "~%Root: ~A~%" (stats-root-path stats))

  ;; Overall stats
  (format stream "~%Overall:~%")
  (format stream "  Total Files:   ~6D~%" (project-stats-total-files stats))
  (format stream "  Total Lines:   ~6D~%" (project-stats-total-lines stats))
  (format stream "  Total Symbols: ~6D~%~%" (project-stats-total-symbols stats))

  ;; Language breakdown
  (format stream "Language Breakdown:~%")
  (format stream "  ~20A ~8A ~10A ~10A~%" "Language" "Files" "Lines" "Symbols")
  (format stream "  ~20A ~8A ~10A ~10A~%" "--------" "-----" "-----" "-------")
  (dolist (lang-stats (stats-language-breakdown stats))
    (format stream "  ~20A ~8D ~10D ~10D~%"
            (language-stats-name lang-stats)
            (language-stats-files lang-stats)
            (language-stats-lines lang-stats)
            (language-stats-symbols lang-stats)))

  ;; Complexity metrics
  (let ((metrics (stats-complexity-metrics stats)))
    (format stream "~%Complexity Metrics:~%")
    (format stream "  Avg File Size:     ~6,2F lines~%"
            (or (cdr (assoc :average-file-size metrics)) 0))
    (format stream "  Avg Symbols/File:  ~6,2F~%"
            (or (cdr (assoc :average-symbols-per-file metrics)) 0))

    (let ((largest (cdr (assoc :largest-files metrics))))
      (when largest
        (format stream "~%  Largest Files:~%")
        (dolist (file largest)
          (format stream "    ~6D lines: ~A~%" (cdr file) (car file))))))

  ;; Git metrics
  (let ((git-metrics (stats-git-metrics stats)))
    (when git-metrics
      (format stream "~%Git Metrics:~%")
      (format stream "  Branch:        ~A~%"
              (or (cdr (assoc :current-branch git-metrics)) "N/A"))
      (format stream "  Commits:       ~D~%"
              (or (cdr (assoc :total-commits git-metrics)) 0))
      (format stream "  Contributors:  ~D~%"
              (or (cdr (assoc :total-authors git-metrics)) 0))

      (let ((hotspots (cdr (assoc :hotspots git-metrics))))
        (when hotspots
          (format stream "~%  Hotspots (most changed):~%")
          (dolist (file (subseq hotspots 0 (min 5 (length hotspots))))
            (format stream "    ~4D changes: ~A~%" (cdr file) (car file)))))))

  (format stream "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%~%"))

(defun print-stats-summary (stats)
  "Print a brief summary of project stats."
  (format t "~%Project: ~A~%" (stats-root-path stats))
  (format t "  Files: ~D | Lines: ~D | Symbols: ~D~%"
          (project-stats-total-files stats)
          (project-stats-total-lines stats)
          (project-stats-total-symbols stats)))

(defun generate-project-report (&optional (root-path (getcwd)) (output-file nil))
  "Generate and optionally save project statistics report."
  (let ((stats (analyze-project root-path)))
    (if output-file
        (with-open-file (stream output-file
                               :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create)
          (format-stats-report stats stream))
        (format-stats-report stats))
    stats))
