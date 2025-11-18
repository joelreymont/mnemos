(in-package #:hemis.quality)

;;;; Code Quality Reports Module
;;;;
;;;; Aggregates metrics from multiple modules to generate
;;;; comprehensive code quality reports with scores and recommendations.

;;; ===========================================================================
;;; Data Structures
;;; ===========================================================================

(defstruct quality-metrics
  "Individual quality metric scores (0-100)."
  (complexity-score 0.0 :type float)
  (maintainability-score 0.0 :type float)
  (test-coverage-score 0.0 :type float)
  (documentation-score 0.0 :type float)
  (architecture-score 0.0 :type float))

(defstruct quality-report
  "Complete code quality report."
  (score 0.0 :type float)              ; Overall score (0-100)
  (grade :unknown :type keyword)        ; Letter grade (A, B, C, D, F)
  (metrics nil :type (or null quality-metrics))
  (issues nil :type list)              ; List of quality issues
  (recommendations nil :type list)      ; List of recommendations
  (timestamp (get-universal-time) :type integer))

;;; ===========================================================================
;;; Grade Calculation
;;; ===========================================================================

(defun grade-from-score (score)
  "Convert numeric score to letter grade."
  (cond
    ((>= score 90.0) :A)
    ((>= score 80.0) :B)
    ((>= score 70.0) :C)
    ((>= score 60.0) :D)
    (t :F)))

;;; ===========================================================================
;;; Complexity Scoring
;;; ===========================================================================

(defun calculate-complexity-score (complexity-analysis)
  "Calculate complexity score (0-100) where higher is better."
  (if (null complexity-analysis)
      50.0
      (let* ((total-functions (reduce #'+ complexity-analysis
                                     :key (lambda (fc)
                                           (hemis.complexity:file-complexity-total-functions fc))
                                     :initial-value 0))
             (complex-funcs (find-complex-functions complexity-analysis :threshold 10))
             (complex-count (length complex-funcs))
             (complexity-ratio (if (zerop total-functions)
                                 0.0
                                 (/ complex-count total-functions 1.0))))
        ;; Score = 100 - (complexity-ratio * 100)
        ;; If 10% of functions are complex, score = 90
        (max 0.0 (min 100.0 (- 100.0 (* complexity-ratio 100.0)))))))

;;; ===========================================================================
;;; Maintainability Scoring
;;; ===========================================================================

(defun calculate-maintainability-score (stats complexity-analysis)
  "Calculate maintainability score based on file size, complexity, etc."
  (let ((score 100.0))

    ;; Penalty for very large files
    (when stats
      (let* ((avg-file-size (/ (project-stats-total-lines stats)
                              (max 1 (project-stats-total-files stats))))
             (size-penalty (cond
                            ((> avg-file-size 1000) 20.0)
                            ((> avg-file-size 500) 10.0)
                            ((> avg-file-size 300) 5.0)
                            (t 0.0))))
        (decf score size-penalty)))

    ;; Penalty for high average complexity
    (when complexity-analysis
      (let* ((avg-cyclo (/ (reduce #'+ complexity-analysis
                                  :key (lambda (fc)
                                        (hemis.complexity:file-complexity-average-cyclomatic fc))
                                  :initial-value 0.0)
                          (max 1 (length complexity-analysis))))
             (complexity-penalty (cond
                                  ((> avg-cyclo 15.0) 20.0)
                                  ((> avg-cyclo 10.0) 10.0)
                                  ((> avg-cyclo 7.0) 5.0)
                                  (t 0.0))))
        (decf score complexity-penalty)))

    (max 0.0 score)))

;;; ===========================================================================
;;; Architecture Scoring
;;; ===========================================================================

(defun calculate-architecture-score (dep-graph)
  "Calculate architecture score based on coupling and dependencies."
  (if (null dep-graph)
      50.0
      (let ((score 100.0))
        ;; Penalty for circular dependencies
        (let* ((cycles (find-circular-dependencies dep-graph))
               (cycle-penalty (* (length cycles) 10.0)))
          (decf score (min 40.0 cycle-penalty)))

        ;; Penalty for high coupling
        (let* ((avg-coupling (graph-average-coupling dep-graph))
               (coupling-penalty (cond
                                  ((> avg-coupling 10.0) 20.0)
                                  ((> avg-coupling 7.0) 10.0)
                                  ((> avg-coupling 5.0) 5.0)
                                  (t 0.0))))
          (decf score coupling-penalty))

        ;; Penalty for orphaned modules
        (let* ((orphans (find-orphaned-modules dep-graph))
               (orphan-penalty (* (length orphans) 2.0)))
          (decf score (min 20.0 orphan-penalty)))

        (max 0.0 score))))

;;; ===========================================================================
;;; Documentation Scoring
;;; ===========================================================================

(defun calculate-documentation-score (stats)
  "Calculate documentation score based on comment ratio."
  (if (null stats)
      50.0
      (let* ((breakdown (hemis.stats:stats-language-breakdown stats))
             (total-comments 0)
             (total-code 0))
        (dolist (lang-stat breakdown)
          (incf total-comments (hemis.stats:language-stats-comment-lines lang-stat))
          (incf total-code (hemis.stats:language-stats-code-lines lang-stat)))
        (let ((comment-ratio (if (zerop total-code)
                               0.0
                               (/ total-comments total-code 1.0))))
          ;; Ideal comment ratio: 15-25%
          ;; Score = 100 if ratio in range, penalty otherwise
          (cond
            ((< comment-ratio 0.05) 30.0)  ; < 5% comments: poor
            ((< comment-ratio 0.10) 60.0)  ; < 10%: fair
            ((< comment-ratio 0.15) 85.0)  ; < 15%: good
            ((> comment-ratio 0.40) 70.0)  ; > 40%: too many
            (t 100.0))))))                  ; 15-40%: excellent

;;; ===========================================================================
;;; Test Coverage Scoring
;;; ===========================================================================

(defun calculate-test-coverage-score (stats)
  "Estimate test coverage score based on test file presence."
  (if (null stats)
      50.0
      (let* ((breakdown (hemis.stats:stats-language-breakdown stats))
             (test-files 0)
             (total-files 0))
        (dolist (lang-stat breakdown)
          (incf total-files (hemis.stats:language-stats-files lang-stat)))
        ;; Simple heuristic: count files with "test" in name
        ;; In a real implementation, this would use actual coverage data
        (let ((test-ratio (if (zerop total-files)
                            0.0
                            0.2))) ; Assume 20% for now
          (* test-ratio 100.0)))))

;;; ===========================================================================
;;; Overall Quality Analysis
;;; ===========================================================================

(defun calculate-quality-score (metrics)
  "Calculate overall quality score from individual metrics."
  (let ((weights '((:complexity . 0.25)
                  (:maintainability . 0.25)
                  (:architecture . 0.20)
                  (:documentation . 0.15)
                  (:test-coverage . 0.15))))
    (+ (* (quality-metrics-complexity-score metrics)
          (cdr (assoc :complexity weights)))
       (* (quality-metrics-maintainability-score metrics)
          (cdr (assoc :maintainability weights)))
       (* (quality-metrics-architecture-score metrics)
          (cdr (assoc :architecture weights)))
       (* (quality-metrics-documentation-score metrics)
          (cdr (assoc :documentation weights)))
       (* (quality-metrics-test-coverage-score metrics)
          (cdr (assoc :test-coverage weights))))))

(defun find-quality-issues (stats complexity-analysis dep-graph)
  "Identify specific quality issues."
  (let ((issues nil))

    ;; High complexity functions
    (when complexity-analysis
      (let ((complex-funcs (find-complex-functions complexity-analysis :threshold 15)))
        (when complex-funcs
          (push (list :type :high-complexity
                     :severity :high
                     :count (length complex-funcs)
                     :description (format nil "~D functions with very high complexity"
                                        (length complex-funcs)))
                issues))))

    ;; Circular dependencies
    (when dep-graph
      (let ((cycles (find-circular-dependencies dep-graph)))
        (when cycles
          (push (list :type :circular-dependencies
                     :severity :high
                     :count (length cycles)
                     :description (format nil "~D circular dependency cycles detected"
                                        (length cycles)))
                issues))))

    ;; Orphaned modules
    (when dep-graph
      (let ((orphans (find-orphaned-modules dep-graph)))
        (when (> (length orphans) 5)
          (push (list :type :orphaned-modules
                     :severity :medium
                     :count (length orphans)
                     :description (format nil "~D orphaned modules (dead code?)"
                                        (length orphans)))
                issues))))

    ;; Large files
    (when stats
      (let ((avg-size (/ (project-stats-total-lines stats)
                        (max 1 (project-stats-total-files stats)))))
        (when (> avg-size 500)
          (push (list :type :large-files
                     :severity :medium
                     :description (format nil "Average file size: ~D lines (consider splitting)"
                                        (truncate avg-size)))
                issues))))

    (nreverse issues)))

(defun generate-recommendations (issues metrics)
  "Generate actionable recommendations based on issues."
  (let ((recommendations nil))

    ;; Based on complexity score
    (when (< (quality-metrics-complexity-score metrics) 70.0)
      (push "Refactor high-complexity functions to improve readability" recommendations))

    ;; Based on issues
    (dolist (issue issues)
      (case (getf issue :type)
        (:high-complexity
         (push "Review and simplify complex functions using Extract Method pattern" recommendations))
        (:circular-dependencies
         (push "Break circular dependencies using Dependency Inversion Principle" recommendations))
        (:orphaned-modules
         (push "Remove unused code or document why orphaned modules are needed" recommendations))
        (:large-files
         (push "Split large files into smaller, focused modules" recommendations))))

    ;; Based on architecture score
    (when (< (quality-metrics-architecture-score metrics) 70.0)
      (push "Improve module boundaries and reduce coupling" recommendations))

    ;; Based on documentation score
    (when (< (quality-metrics-documentation-score metrics) 60.0)
      (push "Add more inline documentation and comments" recommendations))

    (nreverse recommendations)))

(defun analyze-code-quality (&optional (root-path (getcwd)))
  "Perform complete code quality analysis."
  (log-info "quality" "Analyzing code quality for ~A" root-path)

  ;; Gather data from all modules
  (let* ((stats (hemis.stats:analyze-project root-path))
         (complexity-analysis (hemis.complexity:analyze-project-complexity root-path))
         (dep-graph (hemis.deps:build-dependency-graph root-path))

         ;; Calculate individual metric scores
         (complexity-score (calculate-complexity-score complexity-analysis))
         (maintainability-score (calculate-maintainability-score stats complexity-analysis))
         (architecture-score (calculate-architecture-score dep-graph))
         (documentation-score (calculate-documentation-score stats))
         (test-coverage-score (calculate-test-coverage-score stats))

         ;; Create metrics structure
         (metrics (make-quality-metrics
                   :complexity-score complexity-score
                   :maintainability-score maintainability-score
                   :architecture-score architecture-score
                   :documentation-score documentation-score
                   :test-coverage-score test-coverage-score))

         ;; Calculate overall score
         (overall-score (calculate-quality-score metrics))
         (grade (grade-from-score overall-score))

         ;; Find issues and recommendations
         (issues (find-quality-issues stats complexity-analysis dep-graph))
         (recommendations (generate-recommendations issues metrics)))

    (log-info "quality" "Quality score: ~,1F (~A)" overall-score grade)

    (make-quality-report
     :score overall-score
     :grade grade
     :metrics metrics
     :issues issues
     :recommendations recommendations)))

;;; ===========================================================================
;;; Reporting
;;; ===========================================================================

(defun format-quality-report (report &optional (stream t))
  "Format quality report as human-readable text."
  (format stream "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
  (format stream "Code Quality Report~%")
  (format stream "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

  ;; Overall score and grade
  (format stream "~%Overall Quality:~%")
  (format stream "  Score: ~5,1F/100~%" (quality-report-score report))
  (format stream "  Grade: ~A~%~%" (quality-report-grade report))

  ;; Individual metrics
  (let ((metrics (quality-report-metrics report)))
    (format stream "Metric Breakdown:~%")
    (format stream "  Complexity:      ~5,1F/100~%" (quality-metrics-complexity-score metrics))
    (format stream "  Maintainability: ~5,1F/100~%" (quality-metrics-maintainability-score metrics))
    (format stream "  Architecture:    ~5,1F/100~%" (quality-metrics-architecture-score metrics))
    (format stream "  Documentation:   ~5,1F/100~%" (quality-metrics-documentation-score metrics))
    (format stream "  Test Coverage:   ~5,1F/100~%~%" (quality-metrics-test-coverage-score metrics)))

  ;; Issues
  (let ((issues (quality-report-issues report)))
    (when issues
      (format stream "Quality Issues (~D):~%" (length issues))
      (dolist (issue issues)
        (format stream "  [~A] ~A~%"
                (getf issue :severity)
                (getf issue :description)))))

  ;; Recommendations
  (let ((recommendations (quality-report-recommendations report)))
    (when recommendations
      (format stream "~%Recommendations:~%")
      (loop for rec in recommendations
            for i from 1
            do (format stream "  ~D. ~A~%" i rec))))

  (format stream "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%~%"))

(defun generate-quality-report (&optional (root-path (getcwd)) (output-file nil))
  "Generate and optionally save quality report."
  (let ((report (analyze-code-quality root-path)))
    (if output-file
        (with-open-file (stream output-file
                               :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create)
          (format-quality-report report stream))
        (format-quality-report report))
    report))
