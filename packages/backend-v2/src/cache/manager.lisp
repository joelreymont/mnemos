(defpackage #:hemis-v2.cache
  (:use #:cl #:hemis-v2.cache.lru)
  (:export
   ;; Cache initialization
   #:initialize-caches
   #:shutdown-caches

   ;; Cache access
   #:*ast-cache*
   #:*search-cache*
   #:*tag-cache*
   #:*file-cache*

   ;; AST cache operations
   #:get-cached-ast
   #:cache-ast
   #:invalidate-ast-cache
   #:clear-ast-cache

   ;; Search cache operations
   #:get-cached-search
   #:cache-search-results
   #:invalidate-search-cache
   #:clear-search-cache

   ;; Tag cache operations
   #:get-cached-tags
   #:cache-tags
   #:invalidate-tag-cache
   #:clear-tag-cache

   ;; File cache operations
   #:get-cached-file
   #:cache-file
   #:invalidate-file-cache
   #:clear-file-cache

   ;; Global cache operations
   #:clear-all-caches
   #:get-cache-stats

   ;; Cache warming
   #:warm-ast-cache
   #:warm-search-cache

   ;; Configuration
   #:configure-caches
   #:*cache-enabled*))

(in-package #:hemis-v2.cache)

;;; Configuration

(defparameter *cache-enabled* t
  "Global flag to enable/disable caching")

(defparameter *default-ast-cache-size* 1000
  "Default size for AST node cache")

(defparameter *default-search-cache-size* 500
  "Default size for search results cache")

(defparameter *default-tag-cache-size* 200
  "Default size for tag hierarchy cache")

(defparameter *default-file-cache-size* 100
  "Default size for file content cache")

;;; Cache Instances

(defparameter *ast-cache* nil
  "Cache for parsed AST nodes (key: file-path, value: AST)")

(defparameter *search-cache* nil
  "Cache for search results (key: search-query, value: results)")

(defparameter *tag-cache* nil
  "Cache for tag hierarchies (key: tag-name, value: hierarchy)")

(defparameter *file-cache* nil
  "Cache for file contents (key: file-path, value: content)")

;;; Cache Initialization

(defun initialize-caches (&key (ast-size *default-ast-cache-size*)
                               (search-size *default-search-cache-size*)
                               (tag-size *default-tag-cache-size*)
                               (file-size *default-file-cache-size*))
  "Initialize all cache instances with specified sizes"
  (setf *ast-cache* (make-lru-cache :capacity ast-size))
  (setf *search-cache* (make-lru-cache :capacity search-size))
  (setf *tag-cache* (make-lru-cache :capacity tag-size))
  (setf *file-cache* (make-lru-cache :capacity file-size))
  (format t "Caches initialized:~%")
  (format t "  AST cache: ~D entries~%" ast-size)
  (format t "  Search cache: ~D entries~%" search-size)
  (format t "  Tag cache: ~D entries~%" tag-size)
  (format t "  File cache: ~D entries~%" file-size))

(defun configure-caches (&key enabled ast-size search-size tag-size file-size)
  "Configure cache settings"
  (when (not (null enabled))
    (setf *cache-enabled* enabled))
  (when (or ast-size search-size tag-size file-size)
    (initialize-caches :ast-size (or ast-size *default-ast-cache-size*)
                       :search-size (or search-size *default-search-cache-size*)
                       :tag-size (or tag-size *default-tag-cache-size*)
                       :file-size (or file-size *default-file-cache-size*))))

(defun shutdown-caches ()
  "Clear and shutdown all caches"
  (when *ast-cache* (cache-clear *ast-cache*))
  (when *search-cache* (cache-clear *search-cache*))
  (when *tag-cache* (cache-clear *tag-cache*))
  (when *file-cache* (cache-clear *file-cache*))
  (setf *ast-cache* nil
        *search-cache* nil
        *tag-cache* nil
        *file-cache* nil))

;;; AST Cache Operations

(defun ast-cache-key (file-path)
  "Generate cache key for AST nodes"
  (namestring (truename file-path)))

(defun get-cached-ast (file-path)
  "Get cached AST for a file. Returns (values ast found-p)"
  (when (and *cache-enabled* *ast-cache*)
    (cache-get *ast-cache* (ast-cache-key file-path))))

(defun cache-ast (file-path ast)
  "Cache a parsed AST for a file"
  (when (and *cache-enabled* *ast-cache*)
    (cache-put *ast-cache* (ast-cache-key file-path) ast)))

(defun invalidate-ast-cache (file-path)
  "Invalidate cached AST for a specific file"
  (when *ast-cache*
    (cache-remove *ast-cache* (ast-cache-key file-path))))

(defun clear-ast-cache ()
  "Clear all cached AST nodes"
  (when *ast-cache*
    (cache-clear *ast-cache*)))

;;; Search Cache Operations

(defun search-cache-key (query &optional filters)
  "Generate cache key for search queries"
  (format nil "~A:~A" query (or filters "")))

(defun get-cached-search (query &optional filters)
  "Get cached search results. Returns (values results found-p)"
  (when (and *cache-enabled* *search-cache*)
    (cache-get *search-cache* (search-cache-key query filters))))

(defun cache-search-results (query results &optional filters)
  "Cache search results for a query"
  (when (and *cache-enabled* *search-cache*)
    (cache-put *search-cache* (search-cache-key query filters) results)))

(defun invalidate-search-cache (&optional query)
  "Invalidate search cache. If query is provided, only invalidate that query."
  (when *search-cache*
    (if query
        (cache-remove *search-cache* (search-cache-key query))
        (cache-clear *search-cache*))))

(defun clear-search-cache ()
  "Clear all cached search results"
  (when *search-cache*
    (cache-clear *search-cache*)))

;;; Tag Cache Operations

(defun tag-cache-key (tag-name &optional depth)
  "Generate cache key for tag hierarchies"
  (format nil "~A:~A" tag-name (or depth "all")))

(defun get-cached-tags (tag-name &optional depth)
  "Get cached tag hierarchy. Returns (values hierarchy found-p)"
  (when (and *cache-enabled* *tag-cache*)
    (cache-get *tag-cache* (tag-cache-key tag-name depth))))

(defun cache-tags (tag-name hierarchy &optional depth)
  "Cache a tag hierarchy"
  (when (and *cache-enabled* *tag-cache*)
    (cache-put *tag-cache* (tag-cache-key tag-name depth) hierarchy)))

(defun invalidate-tag-cache (&optional tag-name)
  "Invalidate tag cache. If tag-name is provided, only invalidate that tag."
  (when *tag-cache*
    (if tag-name
        ;; Invalidate all cache entries for this tag (all depths)
        (let ((keys (cache-keys *tag-cache*)))
          (dolist (key keys)
            (when (alexandria:starts-with-subseq tag-name key :test #'string=)
              (cache-remove *tag-cache* key))))
        (cache-clear *tag-cache*))))

(defun clear-tag-cache ()
  "Clear all cached tag hierarchies"
  (when *tag-cache*
    (cache-clear *tag-cache*)))

;;; File Cache Operations

(defun file-cache-key (file-path)
  "Generate cache key for file contents"
  (namestring (truename file-path)))

(defun get-cached-file (file-path)
  "Get cached file contents. Returns (values content found-p)"
  (when (and *cache-enabled* *file-cache*)
    (cache-get *file-cache* (file-cache-key file-path))))

(defun cache-file (file-path content)
  "Cache file contents"
  (when (and *cache-enabled* *file-cache*)
    (cache-put *file-cache* (file-cache-key file-path) content)))

(defun invalidate-file-cache (file-path)
  "Invalidate cached file contents"
  (when *file-cache*
    (cache-remove *file-cache* (file-cache-key file-path))))

(defun clear-file-cache ()
  "Clear all cached file contents"
  (when *file-cache*
    (cache-clear *file-cache*)))

;;; Global Cache Operations

(defun clear-all-caches ()
  "Clear all caches"
  (clear-ast-cache)
  (clear-search-cache)
  (clear-tag-cache)
  (clear-file-cache)
  (format t "All caches cleared~%"))

(defun get-cache-stats ()
  "Get statistics for all caches"
  (list :ast (when *ast-cache* (cache-stats *ast-cache*))
        :search (when *search-cache* (cache-stats *search-cache*))
        :tag (when *tag-cache* (cache-stats *tag-cache*))
        :file (when *file-cache* (cache-stats *file-cache*))
        :enabled *cache-enabled*))

(defun print-cache-stats (&optional (stream t))
  "Print cache statistics in a readable format"
  (let ((stats (get-cache-stats)))
    (format stream "~&Cache Statistics:~%")
    (format stream "  Enabled: ~A~%~%" (getf stats :enabled))

    (flet ((print-cache-stat (name stat)
             (when stat
               (format stream "  ~A:~%" name)
               (format stream "    Size: ~D/~D (~,1F% full)~%"
                       (getf stat :size)
                       (getf stat :capacity)
                       (* 100.0 (/ (getf stat :size) (getf stat :capacity))))
               (format stream "    Hit Rate: ~,2F (~D hits, ~D misses)~%"
                       (getf stat :hit-rate)
                       (getf stat :hit-count)
                       (getf stat :miss-count))
               (format stream "    Evictions: ~D~%~%" (getf stat :eviction-count)))))

      (print-cache-stat "AST Cache" (getf stats :ast))
      (print-cache-stat "Search Cache" (getf stats :search))
      (print-cache-stat "Tag Cache" (getf stats :tag))
      (print-cache-stat "File Cache" (getf stats :file)))))

;;; Cache Warming

(defun warm-ast-cache (file-paths parse-fn)
  "Pre-populate AST cache with frequently accessed files.
   parse-fn should be a function that takes a file-path and returns an AST."
  (when *cache-enabled*
    (format t "Warming AST cache with ~D files...~%" (length file-paths))
    (let ((start-time (get-internal-real-time)))
      (dolist (file-path file-paths)
        (handler-case
            (let ((ast (funcall parse-fn file-path)))
              (cache-ast file-path ast))
          (error (e)
            (format *error-output* "Warning: Failed to parse ~A: ~A~%" file-path e))))
      (let ((duration (/ (- (get-internal-real-time) start-time)
                        internal-time-units-per-second)))
        (format t "AST cache warmed in ~,2Fs (~D entries)~%"
                duration (cache-size *ast-cache*))))))

(defun warm-search-cache (queries search-fn)
  "Pre-populate search cache with common queries.
   search-fn should be a function that takes a query and returns results."
  (when *cache-enabled*
    (format t "Warming search cache with ~D queries...~%" (length queries))
    (let ((start-time (get-internal-real-time)))
      (dolist (query queries)
        (handler-case
            (let ((results (funcall search-fn query)))
              (cache-search-results query results))
          (error (e)
            (format *error-output* "Warning: Failed to search ~A: ~A~%" query e))))
      (let ((duration (/ (- (get-internal-real-time) start-time)
                        internal-time-units-per-second)))
        (format t "Search cache warmed in ~,2Fs (~D entries)~%"
                duration (cache-size *search-cache*))))))

;;; Cache Invalidation Hooks

(defun invalidate-related-caches (file-path)
  "Invalidate all caches related to a file modification.
   Should be called when a file is created, modified, or deleted."
  (when *cache-enabled*
    ;; Invalidate AST cache for this file
    (invalidate-ast-cache file-path)

    ;; Invalidate file content cache
    (invalidate-file-cache file-path)

    ;; Invalidate all search results (since content changed)
    (clear-search-cache)

    ;; Note: Tag cache invalidation should be selective based on
    ;; which tags are affected. For now, we clear all to be safe.
    (clear-tag-cache)))

;;; Example usage:
;;;
;;; ;; Initialize caches on startup
;;; (initialize-caches :ast-size 2000 :search-size 1000)
;;;
;;; ;; Cache an AST
;;; (let ((ast (parse-file "~/project/file.lisp")))
;;;   (cache-ast "~/project/file.lisp" ast))
;;;
;;; ;; Retrieve from cache
;;; (multiple-value-bind (ast found-p)
;;;     (get-cached-ast "~/project/file.lisp")
;;;   (if found-p
;;;       (format t "Cache hit!~%")
;;;       (format t "Cache miss~%")))
;;;
;;; ;; Cache search results
;;; (let ((results (search-notes "TODO")))
;;;   (cache-search-results "TODO" results))
;;;
;;; ;; Get cache statistics
;;; (print-cache-stats)
;;;
;;; ;; Warm caches on startup
;;; (warm-ast-cache '("file1.lisp" "file2.lisp") #'parse-file)
;;;
;;; ;; Invalidate on file change
;;; (invalidate-related-caches "~/project/file.lisp")
