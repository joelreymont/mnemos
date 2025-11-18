(defpackage #:hemis.git
  (:use #:cl #:hemis.core)
  (:export
   ;; Types
   #:git-commit
   #:git-change
   #:git-blame-info
   #:git-repository

   ;; Commit accessors
   #:commit-hash
   #:commit-author
   #:commit-email
   #:commit-date
   #:commit-message
   #:commit-changes

   ;; Change accessors
   #:change-type
   #:change-file
   #:change-additions
   #:change-deletions

   ;; Blame accessors
   #:blame-line-number
   #:blame-commit-hash
   #:blame-author
   #:blame-date

   ;; Repository operations
   #:make-git-repository
   #:repository-p
   #:repository-root
   #:repository-current-branch

   ;; Git operations
   #:get-repository-root
   #:is-git-repository-p
   #:get-commit-history
   #:get-file-changes
   #:get-blame-for-file
   #:get-file-at-commit
   #:search-commits
   #:get-branches
   #:get-tags
   #:get-diff

   ;; Analysis
   #:get-file-history
   #:get-symbol-history
   #:find-who-changed
   #:get-recent-changes
   #:get-hotspots))
