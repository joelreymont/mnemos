(defpackage #:hemis.stats
  (:use #:cl #:hemis.core)
  (:import-from #:uiop
                #:directory-files
                #:subdirectories
                #:file-exists-p
                #:getcwd)
  (:import-from #:cl-ppcre
                #:scan
                #:split)
  (:import-from #:hemis.git
                #:is-git-repository-p
                #:make-git-repository
                #:get-commit-history
                #:get-hotspots
                #:commit-author
                #:repository-current-branch)
  (:export
   ;; Main statistics function
   #:analyze-project
   #:generate-project-report

   ;; Data structures
   #:project-stats
   #:make-project-stats
   #:stats-root-path
   #:stats-file-counts
   #:stats-line-counts
   #:stats-symbol-counts
   #:stats-language-breakdown
   #:stats-complexity-metrics
   #:stats-git-metrics

   #:file-stats
   #:make-file-stats
   #:file-stats-path
   #:file-stats-language
   #:file-stats-lines
   #:file-stats-code-lines
   #:file-stats-comment-lines
   #:file-stats-blank-lines
   #:file-stats-symbols

   #:language-stats
   #:make-language-stats
   #:language-stats-name
   #:language-stats-files
   #:language-stats-lines
   #:language-stats-symbols

   ;; File analysis
   #:analyze-file
   #:count-lines
   #:count-code-lines
   #:count-comment-lines
   #:count-blank-lines
   #:detect-file-language

   ;; Language detection
   #:get-language-from-extension
   #:is-source-file-p
   #:is-excluded-directory-p

   ;; Symbol counting
   #:count-symbols-in-file
   #:count-functions
   #:count-classes
   #:count-interfaces

   ;; Complexity metrics
   #:calculate-complexity-metrics
   #:average-file-size
   #:average-function-count
   #:largest-files
   #:most-complex-files

   ;; Reporting
   #:format-stats-report
   #:print-stats-summary
   #:stats-to-json))
