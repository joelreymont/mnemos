(defpackage #:hemis.complexity
  (:use #:cl #:hemis.core)
  (:import-from #:uiop
                #:read-file-string
                #:getcwd
                #:directory-files
                #:subdirectories)
  (:import-from #:cl-ppcre
                #:scan
                #:scan-to-strings
                #:all-matches
                #:split)
  (:import-from #:hemis.stats
                #:get-language-from-extension
                #:is-excluded-directory-p)
  (:export
   ;; Main analysis functions
   #:analyze-file-complexity
   #:analyze-function-complexity
   #:analyze-project-complexity
   #:generate-complexity-report

   ;; Data structures
   #:function-complexity
   #:make-function-complexity
   #:complexity-name
   #:complexity-location
   #:complexity-cyclomatic
   #:complexity-cognitive
   #:complexity-nesting-depth
   #:complexity-line-count
   #:complexity-parameter-count
   #:complexity-score

   #:file-complexity
   #:make-file-complexity
   #:file-complexity-path
   #:file-complexity-language
   #:file-complexity-functions
   #:file-complexity-average-cyclomatic
   #:file-complexity-max-cyclomatic
   #:file-complexity-total-functions

   ;; Cyclomatic complexity
   #:calculate-cyclomatic-complexity
   #:count-decision-points
   #:count-exit-points

   ;; Cognitive complexity
   #:calculate-cognitive-complexity
   #:calculate-nesting-penalty
   #:count-logical-operators

   ;; Code metrics
   #:calculate-nesting-depth
   #:calculate-line-count
   #:calculate-parameter-count
   #:calculate-overall-score

   ;; Thresholds and ratings
   #:complexity-rating
   #:is-high-complexity-p
   #:get-complexity-threshold

   ;; Reporting
   #:format-complexity-report
   #:find-complex-functions))
