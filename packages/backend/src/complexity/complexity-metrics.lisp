(in-package #:hemis.complexity)

;;;; Complexity Metrics Module
;;;;
;;;; Calculates various code complexity metrics:
;;;; - Cyclomatic complexity (decision points)
;;;; - Cognitive complexity (nesting penalties)
;;;; - Function-level metrics (lines, parameters, depth)
;;;; - Overall complexity scores and ratings

;;; ===========================================================================
;;; Data Structures
;;; ===========================================================================

(defstruct function-complexity
  "Complexity metrics for a single function."
  (name "" :type string)
  (location 0 :type integer)           ; Line number
  (cyclomatic 1 :type integer)         ; Cyclomatic complexity (min 1)
  (cognitive 0 :type integer)          ; Cognitive complexity
  (nesting-depth 0 :type integer)      ; Maximum nesting level
  (line-count 0 :type integer)         ; Lines of code
  (parameter-count 0 :type integer)    ; Number of parameters
  (score 0.0 :type float))             ; Overall complexity score

(defstruct file-complexity
  "Aggregated complexity metrics for a file."
  (path "" :type string)
  (language :unknown :type keyword)
  (functions nil :type list)           ; List of function-complexity
  (total-functions 0 :type integer)
  (average-cyclomatic 0.0 :type float)
  (max-cyclomatic 0 :type integer)
  (average-cognitive 0.0 :type float)
  (max-cognitive 0 :type integer))

;;; ===========================================================================
;;; Complexity Thresholds
;;; ===========================================================================

(defparameter *cyclomatic-thresholds*
  '((:low . 5)
    (:moderate . 10)
    (:high . 20)
    (:very-high . 50))
  "Cyclomatic complexity thresholds.")

(defparameter *cognitive-thresholds*
  '((:low . 5)
    (:moderate . 10)
    (:high . 15)
    (:very-high . 25))
  "Cognitive complexity thresholds.")

(defun get-complexity-threshold (type level)
  "Get threshold value for complexity type and level."
  (let ((thresholds (case type
                      (:cyclomatic *cyclomatic-thresholds*)
                      (:cognitive *cognitive-thresholds*)
                      (otherwise *cyclomatic-thresholds*))))
    (or (cdr (assoc level thresholds)) 10)))

(defun complexity-rating (complexity type)
  "Rate complexity as :low, :moderate, :high, or :very-high."
  (let ((thresholds (case type
                      (:cyclomatic *cyclomatic-thresholds*)
                      (:cognitive *cognitive-thresholds*)
                      (otherwise *cyclomatic-thresholds*))))
    (cond
      ((< complexity (cdr (assoc :low thresholds))) :low)
      ((< complexity (cdr (assoc :moderate thresholds))) :moderate)
      ((< complexity (cdr (assoc :high thresholds))) :high)
      (t :very-high))))

(defun is-high-complexity-p (func-complexity)
  "Check if function has high complexity."
  (or (>= (function-complexity-cyclomatic func-complexity)
          (get-complexity-threshold :cyclomatic :high))
      (>= (function-complexity-cognitive func-complexity)
          (get-complexity-threshold :cognitive :high))))

;;; ===========================================================================
;;; Cyclomatic Complexity
;;; ===========================================================================

(defun count-decision-points (code language)
  "Count decision points in code (if, for, while, case, etc.)."
  (let ((count 0))
    (case language
      (:lisp
       (progn
         (incf count (length (all-matches "\\(if\\s+" code)))
         (incf count (length (all-matches "\\(when\\s+" code)))
         (incf count (length (all-matches "\\(unless\\s+" code)))
         (incf count (length (all-matches "\\(cond\\s+" code)))
         (incf count (length (all-matches "\\(case\\s+" code)))
         (incf count (length (all-matches "\\(loop\\s+" code)))
         (incf count (length (all-matches "\\(dolist\\s+" code)))
         (incf count (length (all-matches "\\(dotimes\\s+" code)))
         (incf count (length (all-matches "\\(do\\s+" code)))
         (incf count (length (all-matches "\\(and\\s+" code)))
         (incf count (length (all-matches "\\(or\\s+" code)))))
      (:python
       (progn
         (incf count (length (all-matches "\\bif\\s+" code)))
         (incf count (length (all-matches "\\belif\\s+" code)))
         (incf count (length (all-matches "\\bfor\\s+" code)))
         (incf count (length (all-matches "\\bwhile\\s+" code)))
         (incf count (length (all-matches "\\bexcept\\s+" code)))
         (incf count (length (all-matches "\\band\\s+" code)))
         (incf count (length (all-matches "\\bor\\s+" code)))))
      ((:typescript :javascript)
       (progn
         (incf count (length (all-matches "\\bif\\s*\\(" code)))
         (incf count (length (all-matches "\\belse\\s+if\\s*\\(" code)))
         (incf count (length (all-matches "\\bfor\\s*\\(" code)))
         (incf count (length (all-matches "\\bwhile\\s*\\(" code)))
         (incf count (length (all-matches "\\bcase\\s+" code)))
         (incf count (length (all-matches "\\bcatch\\s*\\(" code)))
         (incf count (length (all-matches "&&" code)))
         (incf count (length (all-matches "\\|\\|" code)))
         (incf count (length (all-matches "\\?" code))))) ; Ternary operator
      (otherwise 0))
    count))

(defun calculate-cyclomatic-complexity (code language)
  "Calculate cyclomatic complexity: 1 + number of decision points."
  (1+ (count-decision-points code language)))

;;; ===========================================================================
;;; Cognitive Complexity
;;; ===========================================================================

(defun calculate-nesting-depth (code language)
  "Calculate maximum nesting depth."
  (let ((max-depth 0)
        (current-depth 0))
    (loop for char across code
          do (cond
               ((char= char #\{) (incf current-depth))
               ((char= char #\}) (decf current-depth))
               ((char= char #\() (incf current-depth))
               ((char= char #\)) (decf current-depth)))
          do (setf max-depth (max max-depth current-depth)))
    max-depth))

(defun count-logical-operators (code language)
  "Count logical operators (&&, ||, and, or)."
  (let ((count 0))
    (case language
      (:lisp
       (progn
         (incf count (length (all-matches "\\(and\\s+" code)))
         (incf count (length (all-matches "\\(or\\s+" code)))))
      (:python
       (progn
         (incf count (length (all-matches "\\band\\s+" code)))
         (incf count (length (all-matches "\\bor\\s+" code)))))
      ((:typescript :javascript)
       (progn
         (incf count (length (all-matches "&&" code)))
         (incf count (length (all-matches "\\|\\|" code)))))
      (otherwise 0))
    count))

(defun calculate-cognitive-complexity (code language)
  "Calculate cognitive complexity with nesting penalties.
  Cognitive complexity = decision points + nesting penalties + logical operators."
  (let ((decision-points (count-decision-points code language))
        (nesting-depth (calculate-nesting-depth code language))
        (logical-ops (count-logical-operators code language)))
    ;; Simple formula: decisions + (nesting * 2) + logical ops
    (+ decision-points (* nesting-depth 2) logical-ops)))

;;; ===========================================================================
;;; Function Extraction and Analysis
;;; ===========================================================================

(defun extract-function-code-lisp (content start-line)
  "Extract function code starting from defun line."
  (let ((lines (split "\\n" content))
        (function-lines nil)
        (paren-count 0)
        (started nil))
    (loop for i from (1- start-line) below (length lines)
          for line = (nth i lines)
          do (progn
               (when (scan "\\(defun\\s+" line)
                 (setf started t))
               (when started
                 (push line function-lines)
                 (incf paren-count (count #\( line))
                 (decf paren-count (count #\) line))
                 (when (and (> (length function-lines) 0)
                           (<= paren-count 0))
                   (return)))))
    (format nil "~{~A~%~}" (nreverse function-lines))))

(defun extract-function-code-python (content start-line)
  "Extract function code starting from def line."
  (let ((lines (split "\\n" content))
        (function-lines nil)
        (base-indent nil))
    (loop for i from (1- start-line) below (length lines)
          for line = (nth i lines)
          do (progn
               (when (scan "^\\s*def\\s+" line)
                 (setf base-indent (length (car (split "\\S" line :limit 1))))
                 (push line function-lines))
               (when base-indent
                 (let ((current-indent (if (scan "^\\s*$" line)
                                          most-positive-fixnum
                                          (length (car (split "\\S" line :limit 1))))))
                   (if (and (> (length function-lines) 0)
                           (not (scan "^\\s*$" line))
                           (<= current-indent base-indent))
                       (return)
                       (push line function-lines))))))
    (format nil "~{~A~%~}" (nreverse function-lines))))

(defun extract-function-code-js (content start-line)
  "Extract function code starting from function declaration."
  (let ((lines (split "\\n" content))
        (function-lines nil)
        (brace-count 0)
        (started nil))
    (loop for i from (1- start-line) below (length lines)
          for line = (nth i lines)
          do (progn
               (when (or (scan "\\bfunction\\s+" line)
                        (scan "=>\\s*\\{" line))
                 (setf started t))
               (when started
                 (push line function-lines)
                 (incf brace-count (count #\{ line))
                 (decf brace-count (count #\} line))
                 (when (and (> (length function-lines) 0)
                           (<= brace-count 0))
                   (return)))))
    (format nil "~{~A~%~}" (nreverse function-lines))))

(defun extract-function-code (content start-line language)
  "Extract function code based on language."
  (case language
    (:lisp (extract-function-code-lisp content start-line))
    (:python (extract-function-code-python content start-line))
    ((:typescript :javascript) (extract-function-code-js content start-line))
    (otherwise "")))

(defun count-parameters (function-code language)
  "Count function parameters."
  (let ((count 0))
    (case language
      (:lisp
       (multiple-value-bind (match groups)
           (scan-to-strings "\\(defun\\s+\\S+\\s+\\(([^)]*)\\)" function-code)
         (when match
           (let ((params (aref groups 0)))
             (unless (string= params "")
               (setf count (1+ (count #\Space params))))))))
      (:python
       (multiple-value-bind (match groups)
           (scan-to-strings "def\\s+\\w+\\s*\\(([^)]*)\\)" function-code)
         (when match
           (let ((params (aref groups 0)))
             (unless (or (string= params "") (string= params "self"))
               (setf count (1+ (count #\, params))))))))
      ((:typescript :javascript)
       (multiple-value-bind (match groups)
           (scan-to-strings "function\\s+\\w+\\s*\\(([^)]*)\\)|\\(([^)]*)\\)\\s*=>" function-code)
         (when match
           (let ((params (or (aref groups 0) (aref groups 1))))
             (unless (string= params "")
               (setf count (1+ (count #\, params))))))))
      (otherwise 0))
    count))

(defun calculate-overall-score (func-complexity)
  "Calculate overall complexity score (weighted average)."
  (let ((cyclo (function-complexity-cyclomatic func-complexity))
        (cogn (function-complexity-cognitive func-complexity))
        (nesting (function-complexity-nesting-depth func-complexity))
        (lines (function-complexity-line-count func-complexity))
        (params (function-complexity-parameter-count func-complexity)))
    ;; Weighted formula: cyclo*2 + cogn*3 + nesting*2 + lines/10 + params
    (+ (* cyclo 2.0)
       (* cogn 3.0)
       (* nesting 2.0)
       (/ lines 10.0)
       params)))

(defun analyze-function-complexity (name location code language)
  "Analyze complexity of a single function."
  (let* ((cyclomatic (calculate-cyclomatic-complexity code language))
         (cognitive (calculate-cognitive-complexity code language))
         (nesting (calculate-nesting-depth code language))
         (lines (count #\Newline code))
         (params (count-parameters code language))
         (func-complexity (make-function-complexity
                          :name name
                          :location location
                          :cyclomatic cyclomatic
                          :cognitive cognitive
                          :nesting-depth nesting
                          :line-count lines
                          :parameter-count params)))
    (setf (function-complexity-score func-complexity)
          (calculate-overall-score func-complexity))
    func-complexity))

;;; ===========================================================================
;;; File Analysis
;;; ===========================================================================

(defun find-functions-lisp (content)
  "Find all function definitions in Lisp code."
  (let ((functions nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (multiple-value-bind (match groups)
                 (scan-to-strings "\\(defun\\s+([a-zA-Z_-][a-zA-Z0-9_-]*)" line-text)
               (when match
                 (push (list (aref groups 0) line-number) functions))))
    (nreverse functions)))

(defun find-functions-python (content)
  "Find all function definitions in Python code."
  (let ((functions nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (multiple-value-bind (match groups)
                 (scan-to-strings "^\\s*def\\s+([a-zA-Z_][a-zA-Z0-9_]*)" line-text)
               (when match
                 (push (list (aref groups 0) line-number) functions))))
    (nreverse functions)))

(defun find-functions-js (content)
  "Find all function definitions in JS/TS code."
  (let ((functions nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Regular function
               (multiple-value-bind (match groups)
                   (scan-to-strings "function\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)" line-text)
                 (when match
                   (push (list (aref groups 0) line-number) functions)))
               ;; Arrow function
               (multiple-value-bind (match groups)
                   (scan-to-strings "(?:const|let|var)\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)\\s*=\\s*\\([^)]*\\)\\s*=>" line-text)
                 (when match
                   (push (list (aref groups 0) line-number) functions)))))
    (nreverse functions)))

(defun analyze-file-complexity (file-path)
  "Analyze complexity of all functions in a file."
  (let* ((language (get-language-from-extension file-path))
         (content (handler-case
                     (read-file-string file-path)
                   (error (e)
                     (log-warning "complexity" "Failed to read ~A: ~A" file-path e)
                     (return-from analyze-file-complexity nil))))
         (functions (case language
                      (:lisp (find-functions-lisp content))
                      (:python (find-functions-python content))
                      ((:typescript :javascript) (find-functions-js content))
                      (otherwise nil)))
         (complexities nil))

    (dolist (func-info functions)
      (let* ((func-name (first func-info))
             (line-num (second func-info))
             (func-code (extract-function-code content line-num language))
             (complexity (analyze-function-complexity func-name line-num func-code language)))
        (push complexity complexities)))

    (setf complexities (nreverse complexities))

    (when complexities
      (let* ((cyclo-values (mapcar #'function-complexity-cyclomatic complexities))
             (cogn-values (mapcar #'function-complexity-cognitive complexities))
             (avg-cyclo (/ (reduce #'+ cyclo-values) (length cyclo-values) 1.0))
             (avg-cogn (/ (reduce #'+ cogn-values) (length cogn-values) 1.0))
             (max-cyclo (reduce #'max cyclo-values))
             (max-cogn (reduce #'max cogn-values)))
        (make-file-complexity
         :path (namestring file-path)
         :language language
         :functions complexities
         :total-functions (length complexities)
         :average-cyclomatic avg-cyclo
         :max-cyclomatic max-cyclo
         :average-cognitive avg-cogn
         :max-cognitive max-cogn)))))

;;; ===========================================================================
;;; Project Analysis
;;; ===========================================================================

(defun collect-source-files-for-complexity (directory)
  "Collect source files for complexity analysis."
  (let ((files nil))
    (labels ((traverse (dir)
               (dolist (file (directory-files dir))
                 (let ((lang (get-language-from-extension file)))
                   (when (member lang '(:lisp :python :typescript :javascript))
                     (push file files))))
               (dolist (subdir (subdirectories dir))
                 (let ((dir-name (car (last (pathname-directory subdir)))))
                   (unless (is-excluded-directory-p dir-name)
                     (traverse subdir))))))
      (traverse (uiop:ensure-directory-pathname directory)))
    (nreverse files)))

(defun analyze-project-complexity (&optional (root-path (getcwd)))
  "Analyze complexity of entire project."
  (log-info "complexity" "Analyzing complexity for ~A" root-path)
  (let* ((files (collect-source-files-for-complexity root-path))
         (file-complexities nil))
    (dolist (file files)
      (let ((complexity (analyze-file-complexity file)))
        (when complexity
          (push complexity file-complexities))))
    (nreverse file-complexities)))

;;; ===========================================================================
;;; Reporting
;;; ===========================================================================

(defun find-complex-functions (file-complexities &key (threshold 10))
  "Find functions with high complexity."
  (let ((complex-funcs nil))
    (dolist (file-complexity file-complexities)
      (dolist (func (file-complexity-functions file-complexity))
        (when (or (>= (function-complexity-cyclomatic func) threshold)
                  (>= (function-complexity-cognitive func) threshold))
          (push (list :file (file-complexity-path file-complexity)
                      :function func)
                complex-funcs))))
    (sort complex-funcs #'>
          :key (lambda (item)
                 (function-complexity-score (getf item :function))))))

(defun format-complexity-report (file-complexities &optional (stream t))
  "Format complexity analysis report."
  (format stream "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")
  (format stream "Complexity Analysis Report~%")
  (format stream "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

  (let ((total-files (length file-complexities))
        (total-functions (reduce #'+ file-complexities
                                :key #'file-complexity-total-functions
                                :initial-value 0))
        (complex-funcs (find-complex-functions file-complexities)))

    ;; Overall stats
    (format stream "~%Overall:~%")
    (format stream "  Files Analyzed:    ~6D~%" total-files)
    (format stream "  Total Functions:   ~6D~%" total-functions)
    (format stream "  Complex Functions: ~6D~%~%" (length complex-funcs))

    ;; Top 10 most complex functions
    (format stream "Most Complex Functions:~%")
    (format stream "  ~60A ~8A ~8A ~8A~%"
            "Function" "Cyclo" "Cogn" "Score")
    (format stream "  ~60A ~8A ~8A ~8A~%"
            "--------" "-----" "----" "-----")
    (loop for item in (subseq complex-funcs 0 (min 10 (length complex-funcs)))
          for func = (getf item :function)
          for file = (getf item :file)
          do (format stream "  ~60A ~8D ~8D ~8,1F~%"
                    (format nil "~A:~D ~A"
                            (pathname-name file)
                            (function-complexity-location func)
                            (function-complexity-name func))
                    (function-complexity-cyclomatic func)
                    (function-complexity-cognitive func)
                    (function-complexity-score func)))

    ;; Files with highest average complexity
    (format stream "~%Files with Highest Average Complexity:~%")
    (let ((sorted-files (sort (copy-list file-complexities) #'>
                             :key #'file-complexity-average-cyclomatic)))
      (loop for file in (subseq sorted-files 0 (min 5 (length sorted-files)))
            do (format stream "  ~50A avg: ~5,2F (max: ~D)~%"
                      (pathname-name (file-complexity-path file))
                      (file-complexity-average-cyclomatic file)
                      (file-complexity-max-cyclomatic file)))))

  (format stream "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%~%"))

(defun generate-complexity-report (&optional (root-path (getcwd)) (output-file nil))
  "Generate and optionally save complexity report."
  (let ((complexities (analyze-project-complexity root-path)))
    (if output-file
        (with-open-file (stream output-file
                               :direction :output
                               :if-exists :supersede
                               :if-does-not-exist :create)
          (format-complexity-report complexities stream))
        (format-complexity-report complexities))
    complexities))
