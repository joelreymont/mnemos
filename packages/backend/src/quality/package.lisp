(defpackage #:hemis.quality
  (:use #:cl #:hemis.core)
  (:import-from #:uiop
                #:getcwd)
  (:import-from #:hemis.stats
                #:analyze-project
                #:project-stats-total-files
                #:project-stats-total-lines
                #:project-stats-total-symbols)
  (:import-from #:hemis.complexity
                #:analyze-project-complexity
                #:find-complex-functions
                #:is-high-complexity-p)
  (:import-from #:hemis.deps
                #:build-dependency-graph
                #:find-circular-dependencies
                #:find-orphaned-modules
                #:graph-average-coupling)
  (:import-from #:hemis.git
                #:is-git-repository-p
                #:make-git-repository
                #:get-commit-history
                #:get-hotspots)
  (:export
   ;; Main analysis functions
   #:analyze-code-quality
   #:generate-quality-report
   #:calculate-quality-score

   ;; Data structures
   #:quality-report
   #:make-quality-report
   #:report-score
   #:report-grade
   #:report-metrics
   #:report-issues
   #:report-recommendations

   #:quality-metrics
   #:make-quality-metrics
   #:metrics-complexity-score
   #:metrics-maintainability-score
   #:metrics-test-coverage-score
   #:metrics-documentation-score
   #:metrics-architecture-score

   ;; Scoring
   #:calculate-complexity-score
   #:calculate-maintainability-score
   #:calculate-architecture-score
   #:grade-from-score

   ;; Issue detection
   #:find-quality-issues
   #:generate-recommendations

   ;; Reporting
   #:format-quality-report
   #:export-quality-json))
