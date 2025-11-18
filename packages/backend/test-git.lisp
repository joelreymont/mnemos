;;;; Hemis Git Integration Tests

(require :asdf)
(push (truename "packages/backend/") asdf:*central-registry*)

(handler-case
    (asdf:load-system :hemis :verbose nil)
  (error (e)
    (format t "~%ERROR: Failed to load hemis system: ~A~%" e)
    (sb-ext:exit :code 1)))

(defpackage #:hemis-git-tests
  (:use #:cl #:hemis.core #:hemis.git))

(in-package #:hemis-git-tests)

;;; Test framework
(defvar *tests-passed* 0)
(defvar *tests-failed* 0)

(defmacro deftest (name &body body)
  `(progn
     (format t "~%  Testing ~A..." ',name)
     (handler-case
         (progn
           ,@body
           (format t " ✓")
           (incf *tests-passed*))
       (error (e)
         (format t " ✗~%    Error: ~A" e)
         (incf *tests-failed*)))))

(defun run-all-tests ()
  (setf *tests-passed* 0)
  (setf *tests-failed* 0)

  (format t "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")
  (format t "~%Hemis Git Integration Tests")
  (format t "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")

  ;; Repository detection tests
  (format t "~%~%Repository Detection:")
  (deftest repository-detection
    (let ((is-git (is-git-repository-p ".")))
      (assert (not (null is-git)) () "Current directory should be a git repository")))

  (deftest get-repo-root
    (let ((root (get-repository-root ".")))
      (assert root () "Should find repository root")))

  (deftest make-repository
    (let ((repo (make-git-repository ".")))
      (assert (git-repository-p repo) () "Should create repository object")
      (assert (repository-root repo) () "Repository should have a root")
      (assert (repository-current-branch repo) () "Repository should have a current branch")))

  ;; Commit history tests
  (format t "~%~%Commit History:")
  (deftest get-commits
    (let* ((repo (make-git-repository "."))
           (commits (get-commit-history repo :limit 10)))
      (assert commits () "Should get commits")
      (assert (every #'git-commit-p commits) () "All results should be commits")
      (let ((first-commit (first commits)))
        (assert (commit-hash first-commit) () "Commit should have hash")
        (assert (commit-author first-commit) () "Commit should have author")
        (assert (commit-message first-commit) () "Commit should have message"))))

  (deftest get-commits-with-limit
    (let* ((repo (make-git-repository "."))
           (commits (get-commit-history repo :limit 5)))
      (assert (<= (length commits) 5) () "Should respect limit")))

  ;; Branch tests
  (format t "~%~%Branch Operations:")
  (deftest get-branch-list
    (let* ((repo (make-git-repository "."))
           (branches (get-branches repo)))
      (assert branches () "Should get branches")
      (assert (every #'stringp branches) () "Branches should be strings")))

  (deftest get-tags-list
    (let* ((repo (make-git-repository "."))
           (tags (get-tags repo)))
      ;; Tags may be empty, that's okay
      (assert (listp tags) () "Tags should be a list")))

  ;; File change tests
  (format t "~%~%File Changes:")
  (deftest get-status
    (let* ((repo (make-git-repository "."))
           (changes (get-file-changes repo)))
      ;; May have no changes, that's fine
      (assert (listp changes) () "Changes should be a list")
      (when changes
        (assert (every #'git-change-p changes) ()
                "All items should be git-change objects"))))

  ;; Search tests
  (format t "~%~%Search Operations:")
  (deftest search-commit-messages
    (let* ((repo (make-git-repository "."))
           ;; Search for a common word that should be in commits
           (results (search-commits repo "Add" :limit 5)))
      ;; May find nothing, that's okay
      (assert (listp results) () "Results should be a list")
      (when results
        (assert (every #'git-commit-p results) ()
                "All results should be commits"))))

  ;; Data structure tests
  (format t "~%~%Data Structures:")
  (deftest create-commit
    (let ((commit (make-git-commit
                   :hash "abc123"
                   :author "Test Author"
                   :email "test@example.com"
                   :message "Test commit")))
      (assert (git-commit-p commit) () "Should create commit")
      (assert (string= (commit-hash commit) "abc123") () "Hash should match")
      (assert (string= (commit-author commit) "Test Author") () "Author should match")))

  (deftest create-change
    (let ((change (make-git-change
                   :type :modified
                   :file "test.lisp"
                   :additions 10
                   :deletions 5)))
      (assert (git-change-p change) () "Should create change")
      (assert (eq (change-type change) :modified) () "Type should match")
      (assert (string= (change-file change) "test.lisp") () "File should match")))

  (deftest create-blame-info
    (let ((blame (make-git-blame-info
                  :line-number 42
                  :commit-hash "abc123"
                  :author "Test Author"
                  :line-content "(defun test ())")))
      (assert (git-blame-info-p blame) () "Should create blame info")
      (assert (= (blame-line-number blame) 42) () "Line number should match")
      (assert (string= (blame-commit-hash blame) "abc123") () "Hash should match")))

  ;; Utility tests
  (format t "~%~%Utilities:")
  (deftest parse-iso-timestamp
    (let ((timestamp (parse-iso8601-timestamp "2023-11-18 10:30:45")))
      (assert timestamp () "Should parse valid timestamp")))

  (deftest parse-invalid-timestamp
    (let ((timestamp (parse-iso8601-timestamp "invalid")))
      (assert (null timestamp) () "Should return nil for invalid timestamp")))

  ;; Analysis tests
  (format t "~%~%Analysis:")
  (deftest get-recent-changes-test
    (let* ((repo (make-git-repository "."))
           (changes (get-recent-changes repo :since "1 year ago" :limit 5)))
      (assert (listp changes) () "Recent changes should be a list")))

  (deftest get-hotspots-test
    (let* ((repo (make-git-repository "."))
           (hotspots (get-hotspots repo :limit 5)))
      (assert (listp hotspots) () "Hotspots should be a list")))

  ;; Summary
  (format t "~%~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")
  (format t "~%Test Results:")
  (format t "~%  Passed: ~D" *tests-passed*)
  (format t "~%  Failed: ~D" *tests-failed*)
  (format t "~%  Total:  ~D" (+ *tests-passed* *tests-failed*))
  (format t "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

  (if (zerop *tests-failed*)
      (progn
        (format t "~%✓ All Git integration tests passed!~%~%")
        (sb-ext:exit :code 0))
      (progn
        (format t "~%✗ Some tests failed!~%~%")
        (sb-ext:exit :code 1))))

;; Run tests
(run-all-tests)
