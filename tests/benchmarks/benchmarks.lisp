;;;; Performance Benchmarks for Hemis v2
;;;;
;;;; Automated performance regression testing

(defpackage #:hemis-v2/benchmarks
  (:use #:cl)
  (:import-from #:hemis-v2/monitoring
                #:with-timing
                #:record-metric)
  (:export #:run-all-benchmarks
           #:benchmark-note-creation
           #:benchmark-note-retrieval
           #:benchmark-search
           #:benchmark-cache
           #:save-baseline
           #:compare-with-baseline))

(in-package #:hemis-v2/benchmarks)

;;; Benchmark utilities

(defvar *benchmark-results* (make-hash-table :test 'equal)
  "Stores benchmark results")

(defvar *baseline-file* "tests/benchmarks/baseline.json"
  "Path to baseline results file")

(defstruct benchmark-result
  name
  iterations
  total-time      ; milliseconds
  avg-time        ; milliseconds
  min-time
  max-time
  std-dev
  memory-allocated ; bytes
  timestamp)

(defmacro benchmark (name iterations &body body)
  "Run BODY ITERATIONS times and record performance metrics"
  `(let ((times '())
         (start-memory (sb-ext:get-bytes-consed)))
     (dotimes (i ,iterations)
       (let ((start-time (get-internal-real-time)))
         ,@body
         (let ((duration (/ (- (get-internal-real-time) start-time)
                           internal-time-units-per-second
                           0.001))) ; Convert to milliseconds
           (push duration times))))

     (let* ((total-time (reduce #'+ times))
            (avg-time (/ total-time ,iterations))
            (min-time (reduce #'min times))
            (max-time (reduce #'max times))
            (variance (/ (reduce #'+ (mapcar (lambda (x)
                                              (expt (- x avg-time) 2))
                                            times))
                        ,iterations))
            (std-dev (sqrt variance))
            (memory-used (- (sb-ext:get-bytes-consed) start-memory))
            (result (make-benchmark-result
                     :name ,name
                     :iterations ,iterations
                     :total-time total-time
                     :avg-time avg-time
                     :min-time min-time
                     :max-time max-time
                     :std-dev std-dev
                     :memory-allocated memory-used
                     :timestamp (get-universal-time))))
       (setf (gethash ,name *benchmark-results*) result)
       result)))

(defun format-time (ms)
  "Format milliseconds for display"
  (cond
    ((< ms 1) (format nil "~,3f μs" (* ms 1000)))
    ((< ms 1000) (format nil "~,2f ms" ms))
    (t (format nil "~,2f s" (/ ms 1000)))))

(defun format-bytes (bytes)
  "Format bytes for display"
  (cond
    ((< bytes 1024) (format nil "~D B" bytes))
    ((< bytes (* 1024 1024)) (format nil "~,2f KB" (/ bytes 1024)))
    ((< bytes (* 1024 1024 1024)) (format nil "~,2f MB" (/ bytes 1024 1024)))
    (t (format nil "~,2f GB" (/ bytes 1024 1024 1024)))))

(defun print-benchmark-result (result)
  "Print a benchmark result"
  (format t "~&Benchmark: ~A~%" (benchmark-result-name result))
  (format t "  Iterations:  ~D~%" (benchmark-result-iterations result))
  (format t "  Total time:  ~A~%" (format-time (benchmark-result-total-time result)))
  (format t "  Average:     ~A~%" (format-time (benchmark-result-avg-time result)))
  (format t "  Min/Max:     ~A / ~A~%"
          (format-time (benchmark-result-min-time result))
          (format-time (benchmark-result-max-time result)))
  (format t "  Std dev:     ~A~%" (format-time (benchmark-result-std-dev result)))
  (format t "  Memory:      ~A~%" (format-bytes (benchmark-result-memory-allocated result)))
  (terpri))

;;; Specific benchmarks

(defun benchmark-note-creation (&optional (count 100))
  "Benchmark creating COUNT notes"
  (format t "~&Running note creation benchmark (~D notes)...~%" count)

  ;; Single note creation
  (let ((result (benchmark "note-creation-single" 100
                  (hemis-v2/notes:create-note
                   :title "Benchmark Note"
                   :content "This is a test note for benchmarking"
                   :tags '("benchmark" "test")))))
    (print-benchmark-result result))

  ;; Batch creation
  (let ((result (benchmark "note-creation-batch-100" 10
                  (dotimes (i 100)
                    (hemis-v2/notes:create-note
                     :title (format nil "Batch Note ~D" i)
                     :content "Batch test content"
                     :tags '("batch"))))))
    (print-benchmark-result result)))

(defun benchmark-note-retrieval ()
  "Benchmark retrieving notes"
  (format t "~&Running note retrieval benchmark...~%")

  ;; Create test notes first
  (let ((note-ids '()))
    (dotimes (i 100)
      (push (hemis-v2/notes:create-note
             :title (format nil "Test Note ~D" i)
             :content "Test content")
            note-ids))

    ;; Single note retrieval
    (let ((result (benchmark "note-retrieval-single" 1000
                    (hemis-v2/notes:get-note (first note-ids)))))
      (print-benchmark-result result))

    ;; Batch retrieval
    (let ((result (benchmark "note-retrieval-batch-100" 100
                    (dolist (id note-ids)
                      (hemis-v2/notes:get-note id)))))
      (print-benchmark-result result))

    ;; Cleanup
    (dolist (id note-ids)
      (hemis-v2/notes:delete-note id))))

(defun benchmark-search ()
  "Benchmark search operations"
  (format t "~&Running search benchmark...~%")

  ;; Create test dataset
  (let ((note-ids '()))
    (dotimes (i 500)
      (push (hemis-v2/notes:create-note
             :title (format nil "Search Test ~D" i)
             :content (format nil "Content with keyword-~D and data-~D" i (mod i 10))
             :tags (list (format nil "tag-~D" (mod i 5))))
            note-ids))

    ;; Simple search
    (let ((result (benchmark "search-simple" 100
                    (hemis-v2/search:search-notes "keyword" :limit 10))))
      (print-benchmark-result result))

    ;; Complex search with filters
    (let ((result (benchmark "search-with-tags" 100
                    (hemis-v2/search:search-notes "data"
                                                  :tags '("tag-0" "tag-1")
                                                  :limit 10))))
      (print-benchmark-result result))

    ;; Cleanup
    (dolist (id note-ids)
      (hemis-v2/notes:delete-note id))))

(defun benchmark-cache ()
  "Benchmark cache operations"
  (format t "~&Running cache benchmark...~%")

  (let ((cache (hemis-v2/cache:make-lru-cache 100)))

    ;; Cache writes
    (let ((result (benchmark "cache-write" 10000
                    (hemis-v2/cache:cache-put cache
                                             (format nil "key-~D" (random 1000))
                                             (make-string 100)))))
      (print-benchmark-result result))

    ;; Cache hits
    (dotimes (i 100)
      (hemis-v2/cache:cache-put cache (format nil "key-~D" i) i))

    (let ((result (benchmark "cache-hit" 10000
                    (hemis-v2/cache:cache-get cache
                                             (format nil "key-~D" (random 100))))))
      (print-benchmark-result result))

    ;; Cache misses
    (let ((result (benchmark "cache-miss" 10000
                    (hemis-v2/cache:cache-get cache
                                             (format nil "missing-~D" (random 1000))))))
      (print-benchmark-result result))))

(defun benchmark-database ()
  "Benchmark database operations"
  (format t "~&Running database benchmark...~%")

  ;; Database insert
  (let ((result (benchmark "db-insert" 1000
                  (hemis-v2/notes:create-note
                   :title "DB Benchmark"
                   :content "Testing database performance"))))
    (print-benchmark-result result))

  ;; Database select
  (let ((result (benchmark "db-select-all" 100
                  (hemis-v2/notes:list-notes :limit 100))))
    (print-benchmark-result result)))

;;; Main benchmark runner

(defun run-all-benchmarks ()
  "Run all performance benchmarks"
  (format t "~%~%")
  (format t "════════════════════════════════════════════════════════~%")
  (format t "         Hemis v2 Performance Benchmark Suite          ~%")
  (format t "════════════════════════════════════════════════════════~%")
  (format t "~%")

  (clrhash *benchmark-results*)

  ;; Run all benchmarks
  (benchmark-note-creation)
  (benchmark-note-retrieval)
  (benchmark-search)
  (benchmark-cache)
  (benchmark-database)

  (format t "~%")
  (format t "════════════════════════════════════════════════════════~%")
  (format t "                  Benchmark Complete                    ~%")
  (format t "════════════════════════════════════════════════════════~%")
  (format t "~%")

  ;; Return results
  *benchmark-results*)

;;; Baseline comparison

(defun save-baseline ()
  "Save current benchmark results as baseline"
  (let ((baseline (make-hash-table :test 'equal)))
    (maphash (lambda (name result)
               (setf (gethash name baseline)
                     (list :avg-time (benchmark-result-avg-time result)
                           :memory (benchmark-result-memory-allocated result))))
             *benchmark-results*)

    ;; Save to file (simplified - would use JSON in real implementation)
    (with-open-file (out *baseline-file*
                         :direction :output
                         :if-exists :supersede
                         :if-does-not-exist :create)
      (print baseline out))

    (format t "~&Baseline saved to ~A~%" *baseline-file*)))

(defun compare-with-baseline (&optional (threshold 10))
  "Compare current results with baseline, fail if regression > THRESHOLD%"
  (format t "~&Comparing with baseline (threshold: ~D%)...~%" threshold)

  (when (not (probe-file *baseline-file*))
    (format t "~&No baseline file found. Run (save-baseline) first.~%")
    (return-from compare-with-baseline nil))

  (let ((baseline (with-open-file (in *baseline-file*)
                    (read in)))
        (regressions '()))

    (maphash (lambda (name result)
               (let ((baseline-data (gethash name baseline)))
                 (when baseline-data
                   (let* ((baseline-time (getf baseline-data :avg-time))
                          (current-time (benchmark-result-avg-time result))
                          (diff-percent (* 100 (/ (- current-time baseline-time)
                                                 baseline-time))))
                     (when (> diff-percent threshold)
                       (push (list name diff-percent) regressions)
                       (format t "~&⚠ REGRESSION: ~A (~,1f% slower)~%"
                               name diff-percent))))))
             *benchmark-results*)

    (if regressions
        (progn
          (format t "~&~%❌ Performance regression detected!~%")
          nil)
        (progn
          (format t "~&~%✓ No performance regressions~%")
          t))))
