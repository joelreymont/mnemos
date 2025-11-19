;;;; Advanced Search Features for Hemis v2
;;;;
;;;; Fuzzy search, filters, saved searches, and search history

(defpackage #:hemis-v2/search/advanced
  (:use #:cl)
  (:export #:fuzzy-search
           #:search-with-filters
           #:save-search
           #:get-saved-searches
           #:search-history
           #:search-suggestions))

(in-package #:hemis-v2/search/advanced)

;;; Fuzzy Search (Levenshtein distance)

(defun levenshtein-distance (str1 str2)
  "Calculate Levenshtein distance between two strings"
  (let* ((len1 (length str1))
         (len2 (length str2))
         (matrix (make-array (list (1+ len1) (1+ len2)))))
    ;; Initialize first row and column
    (dotimes (i (1+ len1))
      (setf (aref matrix i 0) i))
    (dotimes (j (1+ len2))
      (setf (aref matrix 0 j) j))
    ;; Fill matrix
    (dotimes (i len1)
      (dotimes (j len2)
        (let ((cost (if (char= (char str1 i) (char str2 j)) 0 1)))
          (setf (aref matrix (1+ i) (1+ j))
                (min (1+ (aref matrix i (1+ j)))       ; deletion
                     (1+ (aref matrix (1+ i) j))       ; insertion
                     (+ (aref matrix i j) cost))))))   ; substitution
    (aref matrix len1 len2)))

(defun fuzzy-match-p (query target &optional (max-distance 2))
  "Check if target fuzzy-matches query within max-distance"
  (<= (levenshtein-distance (string-downcase query)
                            (string-downcase target))
      max-distance))

(defun fuzzy-search (query &key (max-distance 2) (limit 50))
  "Search with fuzzy matching (typo tolerance)"
  (let ((results '()))
    ;; Search in notes
    (hemis-v2/notes:map-notes
     (lambda (note)
       (when (or (fuzzy-match-p query (getf note :title) max-distance)
                 (search (string-downcase query)
                        (string-downcase (or (getf note :content) ""))))
         (push note results))))
    (subseq results 0 (min limit (length results)))))

;;; Advanced Filters

(defun search-with-filters (query &key tags date-from date-to ast-type limit)
  "Search with multiple filters"
  (let ((results (hemis-v2/search:search-notes query)))
    ;; Filter by tags
    (when tags
      (setf results
            (remove-if-not
             (lambda (note)
               (let ((note-tags (getf note :tags)))
                 (some (lambda (tag) (member tag note-tags :test #'equal)) tags)))
             results)))
    ;; Filter by date range
    (when date-from
      (setf results
            (remove-if (lambda (note) (< (getf note :created-at) date-from))
                      results)))
    (when date-to
      (setf results
            (remove-if (lambda (note) (> (getf note :created-at) date-to))
                      results)))
    ;; Filter by AST type
    (when ast-type
      (setf results
            (remove-if-not
             (lambda (note)
               (let ((ast (getf note :ast-element)))
                 (and ast (equal (getf ast :type) ast-type))))
             results)))
    ;; Apply limit
    (when limit
      (setf results (subseq results 0 (min limit (length results)))))
    results))

;;; Saved Searches

(defvar *saved-searches* (make-hash-table :test 'equal)
  "Storage for saved searches")

(defun save-search (name query &key tags date-from date-to ast-type)
  "Save a search query for quick access"
  (setf (gethash name *saved-searches*)
        (list :query query
              :tags tags
              :date-from date-from
              :date-to date-to
              :ast-type ast-type
              :created-at (get-universal-time)))
  name)

(defun get-saved-searches ()
  "Get all saved searches"
  (let ((searches '()))
    (maphash (lambda (name params)
               (push (cons name params) searches))
             *saved-searches*)
    searches))

(defun execute-saved-search (name)
  "Execute a saved search by name"
  (let ((params (gethash name *saved-searches*)))
    (when params
      (search-with-filters (getf params :query)
                          :tags (getf params :tags)
                          :date-from (getf params :date-from)
                          :date-to (getf params :date-to)
                          :ast-type (getf params :ast-type)))))

;;; Search History

(defvar *search-history* '()
  "Recent search queries")

(defvar *max-history-size* 100
  "Maximum number of search history entries")

(defun add-to-history (query results-count)
  "Add search to history"
  (push (list :query query
              :timestamp (get-universal-time)
              :results-count results-count)
        *search-history*)
  (when (> (length *search-history*) *max-history-size*)
    (setf *search-history* (subseq *search-history* 0 *max-history-size*))))

(defun search-history (&optional (limit 20))
  "Get recent search history"
  (subseq *search-history* 0 (min limit (length *search-history*))))

;;; Search Suggestions

(defun search-suggestions (partial-query &optional (limit 5))
  "Get search suggestions based on partial query"
  (let ((suggestions '()))
    ;; Get suggestions from search history
    (dolist (entry *search-history*)
      (let ((query (getf entry :query)))
        (when (and (>= (length query) (length partial-query))
                  (string= (string-downcase partial-query)
                          (subseq (string-downcase query) 0 (length partial-query))))
          (pushnew query suggestions :test #'equal))))
    ;; Get suggestions from note titles
    (hemis-v2/notes:map-notes
     (lambda (note)
       (let ((title (getf note :title)))
         (when (search (string-downcase partial-query)
                      (string-downcase title))
           (pushnew title suggestions :test #'equal)))))
    (subseq suggestions 0 (min limit (length suggestions)))))
