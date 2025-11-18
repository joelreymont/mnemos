(in-package #:hemis.git)

;;;; Git Integration Module
;;;;
;;;; Provides integration with Git for tracking code changes,
;;;; viewing history, and understanding code evolution.

;;; ===========================================================================
;;; Data Types
;;; ===========================================================================

(defstruct git-commit
  "Represents a Git commit."
  (hash "" :type string)
  (author "" :type string)
  (email "" :type string)
  (date nil)
  (message "" :type string)
  (changes nil :type list))

(defstruct git-change
  "Represents a file change in a commit."
  (type :modified :type keyword)  ; :added, :modified, :deleted, :renamed
  (file "" :type string)
  (additions 0 :type integer)
  (deletions 0 :type integer)
  (old-file nil :type (or null string)))  ; For renames

(defstruct git-blame-info
  "Represents blame information for a line."
  (line-number 0 :type integer)
  (commit-hash "" :type string)
  (author "" :type string)
  (date nil)
  (line-content "" :type string))

(defstruct git-repository
  "Represents a Git repository."
  (root "" :type string)
  (current-branch "" :type string))

;;; ===========================================================================
;;; Repository Operations
;;; ===========================================================================

(defun run-git-command (args &key directory)
  "Run a git command and return output as string.
  ARGS is a list of command arguments.
  DIRECTORY is the working directory (defaults to current)."
  (let* ((dir (or directory (uiop:getcwd)))
         (command (format nil "cd ~A && git ~{~A~^ ~}"
                         (uiop:escape-shell-token dir)
                         (mapcar #'uiop:escape-shell-token args))))
    (handler-case
        (values
         (string-trim '(#\Newline #\Space)
                     (uiop:run-program command
                                      :output :string
                                      :error-output nil
                                      :ignore-error-status t))
         t)
      (error (e)
        (log-error "git" "Git command failed: ~A - ~A" command e)
        (values nil nil)))))

(defun get-repository-root (&optional (path (uiop:getcwd)))
  "Find the Git repository root for PATH."
  (multiple-value-bind (output success)
      (run-git-command '("rev-parse" "--show-toplevel") :directory path)
    (when success
      (pathname output))))

(defun is-git-repository-p (&optional (path (uiop:getcwd)))
  "Check if PATH is inside a Git repository."
  (multiple-value-bind (output success)
      (run-git-command '("rev-parse" "--git-dir") :directory path)
    (declare (ignore output))
    success))

(defun make-git-repository (&optional (path (uiop:getcwd)))
  "Create a git-repository object for PATH."
  (let ((root (get-repository-root path)))
    (when root
      (multiple-value-bind (branch success)
          (run-git-command '("rev-parse" "--abbrev-ref" "HEAD") :directory root)
        (make-git-repository
         :root (namestring root)
         :current-branch (if success branch "unknown"))))))

;;; ===========================================================================
;;; Commit History
;;; ===========================================================================

(defun parse-git-log-line (line)
  "Parse a line from git log output."
  (let ((parts (split-string line #\Tab)))
    (when (>= (length parts) 5)
      (make-git-commit
       :hash (first parts)
       :author (second parts)
       :email (third parts)
       :date (parse-iso8601-timestamp (fourth parts))
       :message (fifth parts)))))

(defun get-commit-history (repo &key (limit 100) (file nil) (branch nil))
  "Get commit history for REPO.
  LIMIT controls how many commits to retrieve.
  FILE restricts to commits affecting a specific file.
  BRANCH restricts to a specific branch."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (args (list "log"
                    (format nil "--max-count=~D" limit)
                    "--pretty=format:%H%x09%an%x09%ae%x09%ai%x09%s"))
         (args (if branch
                   (append args (list branch))
                   args))
         (args (if file
                   (append args (list "--" file))
                   args)))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        (mapcar #'parse-git-log-line
                (split-string output #\Newline))))))

;;; ===========================================================================
;;; File Changes
;;; ===========================================================================

(defun parse-git-status-line (line)
  "Parse a line from git status --porcelain."
  (when (>= (length line) 3)
    (let ((status (subseq line 0 2))
          (file (string-trim '(#\Space) (subseq line 3))))
      (make-git-change
       :type (cond
               ((string= status "A ") :added)
               ((string= status "M ") :modified)
               ((string= status "D ") :deleted)
               ((string= status "R ") :renamed)
               (t :modified))
       :file file))))

(defun get-file-changes (repo &key staged-only)
  "Get list of changed files in REPO.
  If STAGED-ONLY is true, only show staged changes."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (args (if staged-only
                   '("diff" "--cached" "--name-status")
                   '("status" "--porcelain"))))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        (remove nil
                (mapcar #'parse-git-status-line
                        (split-string output #\Newline)))))))

;;; ===========================================================================
;;; Blame
;;; ===========================================================================

(defun parse-git-blame-line (line line-number)
  "Parse a line from git blame output."
  (let ((parts (split-string line #\Tab)))
    (when (>= (length parts) 4)
      (make-git-blame-info
       :line-number line-number
       :commit-hash (first parts)
       :author (second parts)
       :date (parse-iso8601-timestamp (third parts))
       :line-content (fourth parts)))))

(defun get-blame-for-file (repo file &key (start-line 1) (end-line nil))
  "Get blame information for FILE in REPO.
  Optionally restrict to lines START-LINE through END-LINE."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (line-range (if (and start-line end-line)
                        (format nil "-L~D,~D" start-line end-line)
                        ""))
         (args (list "blame" "--line-porcelain"
                    (format nil "--format=%H%x09%an%x09%ai%x09%s")
                    line-range file)))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        (loop for line in (split-string output #\Newline)
              for line-num from 1
              collect (parse-git-blame-line line line-num))))))

;;; ===========================================================================
;;; File History
;;; ===========================================================================

(defun get-file-at-commit (repo file commit-hash)
  "Get contents of FILE at COMMIT-HASH."
  (let ((root (if (git-repository-p repo)
                  (repository-root repo)
                  repo)))
    (multiple-value-bind (output success)
        (run-git-command (list "show" (format nil "~A:~A" commit-hash file))
                        :directory root)
      (when success
        output))))

(defun get-file-history (repo file &key (limit 50))
  "Get commit history for a specific file."
  (get-commit-history repo :file file :limit limit))

(defun get-diff (repo &key (commit nil) (file nil) (cached nil))
  "Get diff output from REPO.
  COMMIT specifies a commit to diff against.
  FILE restricts diff to a specific file.
  CACHED shows staged changes."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (args (list "diff"))
         (args (if cached (append args '("--cached")) args))
         (args (if commit (append args (list commit)) args))
         (args (if file (append args (list "--" file)) args)))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        output))))

;;; ===========================================================================
;;; Search & Analysis
;;; ===========================================================================

(defun search-commits (repo query &key (limit 100))
  "Search commit messages for QUERY."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (args (list "log"
                    (format nil "--max-count=~D" limit)
                    (format nil "--grep=~A" query)
                    "--pretty=format:%H%x09%an%x09%ae%x09%ai%x09%s")))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        (mapcar #'parse-git-log-line
                (split-string output #\Newline))))))

(defun get-branches (repo &key (remote nil))
  "Get list of branches in REPO.
  If REMOTE is true, show remote branches."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (args (if remote
                   '("branch" "-r")
                   '("branch"))))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        (mapcar (lambda (line)
                  (string-trim '(#\Space #\* #\Newline) line))
                (split-string output #\Newline))))))

(defun get-tags (repo)
  "Get list of tags in REPO."
  (let ((root (if (git-repository-p repo)
                  (repository-root repo)
                  repo)))
    (multiple-value-bind (output success)
        (run-git-command '("tag" "-l") :directory root)
      (when success
        (split-string output #\Newline)))))

(defun get-recent-changes (repo &key (since "1 week ago") (limit 50))
  "Get recent changes since SINCE (e.g., '1 week ago', '2023-01-01')."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (args (list "log"
                    (format nil "--since=~A" since)
                    (format nil "--max-count=~D" limit)
                    "--pretty=format:%H%x09%an%x09%ae%x09%ai%x09%s"
                    "--numstat")))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        (mapcar #'parse-git-log-line
                (split-string output #\Newline))))))

(defun get-hotspots (repo &key (limit 20))
  "Get files that change most frequently (hotspots).
  Returns list of (file-path . change-count) pairs."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (args '("log" "--name-only" "--pretty=format:")))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        (let ((files (split-string output #\Newline))
              (counts (make-hash-table :test #'equal)))
          ;; Count occurrences
          (dolist (file files)
            (unless (string= file "")
              (incf (gethash file counts 0))))
          ;; Sort by count and return top N
          (subseq
           (sort (hash-table-alist counts)
                 #'> :key #'cdr)
           0 (min limit (hash-table-count counts))))))))

(defun find-who-changed (repo file line-number)
  "Find who last changed LINE-NUMBER in FILE."
  (let ((blame-info (get-blame-for-file repo file
                                        :start-line line-number
                                        :end-line line-number)))
    (when (and blame-info (> (length blame-info) 0))
      (first blame-info))))

(defun get-symbol-history (repo symbol-name &key (limit 50))
  "Search commit history for changes to SYMBOL-NAME."
  (let* ((root (if (git-repository-p repo)
                   (repository-root repo)
                   repo))
         (args (list "log"
                    (format nil "--max-count=~D" limit)
                    "-S" symbol-name  ; Search for symbol
                    "--pretty=format:%H%x09%an%x09%ae%x09%ai%x09%s")))
    (multiple-value-bind (output success)
        (run-git-command args :directory root)
      (when success
        (mapcar #'parse-git-log-line
                (split-string output #\Newline))))))

;;; ===========================================================================
;;; Utilities
;;; ===========================================================================

(defun parse-iso8601-timestamp (timestamp-string)
  "Parse ISO8601 timestamp string into universal time.
  Returns NIL if parsing fails."
  (handler-case
      ;; Simple parser for ISO8601 format: YYYY-MM-DD HH:MM:SS +ZZZZ
      (let* ((parts (split-string timestamp-string #\Space))
             (date-parts (when (> (length parts) 0)
                          (split-string (first parts) #\-)))
             (time-parts (when (> (length parts) 1)
                          (split-string (second parts) #\:))))
        (when (and (= (length date-parts) 3)
                   (= (length time-parts) 3))
          (let ((year (parse-integer (first date-parts)))
                (month (parse-integer (second date-parts)))
                (day (parse-integer (third date-parts)))
                (hour (parse-integer (first time-parts)))
                (minute (parse-integer (second time-parts)))
                (second (parse-integer (third time-parts))))
            (encode-universal-time second minute hour day month year))))
    (error () nil)))
