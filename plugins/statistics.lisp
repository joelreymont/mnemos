;;;; Statistics Plugin
;;;;
;;;; Generate statistics and insights about notes

(in-package #:hemis-v2/plugins)

;;; Basic statistics

(defun count-notes ()
  "Count total notes"
  (length (hemis-v2/notes:list-notes)))

(defun count-tags ()
  "Count unique tags"
  (length (hemis-v2/tags:list-all-tags)))

(defun count-total-words ()
  "Count total words across all notes"
  (let ((notes (hemis-v2/notes:list-notes))
        (total 0))

    (dolist (note notes)
      (let ((content (gethash "content" note)))
        (incf total (count-words content))))

    total))

(defun count-words (text)
  "Count words in text"
  (length (cl-ppcre:split "\\s+" (string-trim '(#\Space #\Newline) text))))

(defun avg-note-length ()
  "Calculate average note length in words"
  (let ((notes (hemis-v2/notes:list-notes)))
    (if (zerop (length notes))
        0
        (floor (count-total-words) (length notes)))))

;;; Tag statistics

(defun tag-frequency ()
  "Get tag usage frequency"
  (let ((tag-counts (make-hash-table :test 'equal))
        (notes (hemis-v2/notes:list-notes)))

    (dolist (note notes)
      (dolist (tag (gethash "tags" note))
        (incf (gethash tag tag-counts 0))))

    ;; Sort by frequency
    (let ((sorted '()))
      (maphash (lambda (tag count)
                (push (list :tag tag :count count) sorted))
              tag-counts)

      (sort sorted #'> :key (lambda (item) (getf item :count))))))

(defun most-used-tags (&optional (limit 10))
  "Get most frequently used tags"
  (subseq (tag-frequency) 0 (min limit (length (tag-frequency)))))

(defun unused-tags ()
  "Find tags with no associated notes"
  (let ((all-tags (hemis-v2/tags:list-all-tags))
        (used-tags (mapcar (lambda (item) (getf item :tag))
                          (tag-frequency))))

    (set-difference all-tags used-tags :test #'string=)))

;;; Time-based statistics

(defun notes-created-in-range (start-time end-time)
  "Count notes created in time range"
  (let ((notes (hemis-v2/notes:list-notes))
        (count 0))

    (dolist (note notes)
      (let ((created (gethash "created_at" note)))
        (when (and (>= created start-time)
                  (<= created end-time))
          (incf count))))

    count))

(defun notes-this-week ()
  "Count notes created this week"
  (let ((now (get-universal-time))
        (week-ago (- (get-universal-time) (* 7 24 60 60))))
    (notes-created-in-range week-ago now)))

(defun notes-this-month ()
  "Count notes created this month"
  (let ((now (get-universal-time))
        (month-ago (- (get-universal-time) (* 30 24 60 60))))
    (notes-created-in-range month-ago now)))

(defun creation-timeline (&optional (days 30))
  "Get note creation timeline for last N days"
  (let ((timeline (make-hash-table :test 'equal))
        (notes (hemis-v2/notes:list-notes))
        (now (get-universal-time)))

    ;; Initialize days
    (dotimes (i days)
      (let* ((day-offset (* i 24 60 60))
             (day-time (- now day-offset))
             (day-string (format-time day-time)))
        (setf (gethash day-string timeline) 0)))

    ;; Count notes per day
    (dolist (note notes)
      (let* ((created (gethash "created_at" note))
             (day-string (format-time created)))
        (when (gethash day-string timeline)
          (incf (gethash day-string timeline)))))

    ;; Convert to list
    (let ((result '()))
      (maphash (lambda (day count)
                (push (list :date day :count count) result))
              timeline)
      (sort result #'string< :key (lambda (item) (getf item :date))))))

(defun format-time (universal-time)
  "Format universal time as YYYY-MM-DD"
  (multiple-value-bind (sec min hour date month year)
      (decode-universal-time universal-time)
    (declare (ignore sec min hour))
    (format nil "~4,'0D-~2,'0D-~2,'0D" year month date)))

;;; Content statistics

(defun longest-notes (&optional (limit 10))
  "Find longest notes by word count"
  (let ((notes (hemis-v2/notes:list-notes))
        (with-lengths '()))

    (dolist (note notes)
      (push (list :note-id (gethash "id" note)
                 :title (gethash "title" note)
                 :words (count-words (gethash "content" note)))
            with-lengths))

    (subseq (sort with-lengths #'> :key (lambda (item) (getf item :words)))
            0
            (min limit (length with-lengths)))))

(defun notes-without-tags ()
  "Find notes with no tags"
  (let ((notes (hemis-v2/notes:list-notes))
        (untagged '()))

    (dolist (note notes)
      (when (zerop (length (gethash "tags" note)))
        (push (list :note-id (gethash "id" note)
                   :title (gethash "title" note))
              untagged)))

    untagged))

;;; Comprehensive report

(defun generate-stats-report ()
  "Generate comprehensive statistics report"
  (let ((report (make-hash-table :test 'equal)))

    ;; Basic stats
    (setf (gethash "total_notes" report) (count-notes))
    (setf (gethash "total_tags" report) (count-tags))
    (setf (gethash "total_words" report) (count-total-words))
    (setf (gethash "avg_note_length" report) (avg-note-length))

    ;; Time-based stats
    (setf (gethash "notes_this_week" report) (notes-this-week))
    (setf (gethash "notes_this_month" report) (notes-this-month))

    ;; Tag stats
    (setf (gethash "most_used_tags" report) (most-used-tags 5))
    (setf (gethash "unused_tags" report) (unused-tags))

    ;; Content stats
    (setf (gethash "longest_notes" report) (longest-notes 5))
    (setf (gethash "notes_without_tags" report)
          (length (notes-without-tags)))

    report))

;;; Commands

(defun cmd-stats (args)
  "Statistics command handler"
  (let ((type (getf args :type "summary")))

    (cond
      ((string= type "summary")
       (jonathan:to-json (generate-stats-report)))

      ((string= type "tags")
       (jonathan:to-json (tag-frequency)))

      ((string= type "timeline")
       (let ((days (or (getf args :days) 30)))
         (jonathan:to-json (creation-timeline days))))

      (t
       (format nil "Unknown stats type: ~A" type)))))

(defun cmd-report (args)
  "Generate and save stats report"
  (declare (ignore args))
  (let ((report (generate-stats-report))
        (output-file "stats-report.json"))

    (with-open-file (out output-file
                        :direction :output
                        :if-exists :supersede
                        :if-does-not-exist :create)
      (format out "~A" (jonathan:to-json report)))

    (format nil "Statistics report saved to ~A" output-file)))

;;; Plugin definition

(define-plugin statistics
  :version "1.0.0"
  :author "Hemis Team"
  :description "Generate statistics and insights about notes"

  :commands
  `(("stats" . ,#'cmd-stats)
    ("report" . ,#'cmd-report))

  :init
  (lambda (plugin)
    (format t "~&Statistics plugin initialized~%")
    (let ((stats (generate-stats-report)))
      (format t "~&Current stats:~%")
      (format t "~&  Total notes: ~A~%" (gethash "total_notes" stats))
      (format t "~&  Total tags: ~A~%" (gethash "total_tags" stats))
      (format t "~&  Total words: ~:D~%" (gethash "total_words" stats))))

  :cleanup
  (lambda (plugin)
    (format t "~&Statistics plugin cleanup complete~%")))
