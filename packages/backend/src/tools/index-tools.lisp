;;;; index-tools.lisp
;;;; Indexing tools for Hemis

(in-package :hemis.tools)

;;; ----------------------------------------------------------------------------
;;; Index Project Tool
;;; ----------------------------------------------------------------------------

(deftool "index-project" (args)
  "Index or re-index a project."
  '(:type "object"
    :properties (("path" . (:type "string"
                            :description "Project root path"))
                 ("reindex" . (:type "boolean"
                               :description "Whether to reindex from scratch")))
    :required ("path"))
  (let* ((path (getf args :path))
         (reindex (getf args :reindex))
         (project (or (current-project)
                      (hemis.index:create-project "Unnamed" path))))
    (if reindex
        (hemis.index:reindex-project project)
        (hemis.index:index-project project))
    (list :project-id (slot-value project 'hemis.core::id)
          :name (slot-value project 'hemis.core::name)
          :files-indexed (length (slot-value project 'hemis.core::indexed-files)))))

;;; ----------------------------------------------------------------------------
;;; Search Code Tool
;;; ----------------------------------------------------------------------------

(deftool "search-code" (args)
  "Search for code (placeholder - full-text search not yet implemented)."
  '(:type "object"
    :properties (("query" . (:type "string"
                             :description "Search query")))
    :required ("query"))
  (let ((query (getf args :query)))
    (log-info "Search query: ~A" query)
    ;; TODO: Implement actual search
    (list :query query
          :results '()
          :message "Search not yet fully implemented")))

;;; ----------------------------------------------------------------------------
;;; Project Stats Tool
;;; ----------------------------------------------------------------------------

(deftool "project-stats" (args)
  "Get statistics about the current project."
  '(:type "object"
    :properties ()
    :required ())
  (declare (ignore args))
  (let ((project (current-project)))
    (if project
        (list :name (slot-value project 'hemis.core::name)
              :root (slot-value project 'hemis.core::root-path)
              :files (length (slot-value project 'hemis.core::indexed-files))
              :symbols (length (hemis.index:all-symbols))
              :last-indexed (slot-value project 'hemis.core::last-indexed))
        (list :error "No project loaded"))))

;;; ----------------------------------------------------------------------------
;;; List Files Tool
;;; ----------------------------------------------------------------------------

(deftool "list-files" (args)
  "List all indexed files in the current project."
  '(:type "object"
    :properties (("limit" . (:type "integer"
                             :description "Maximum number of files to return")))
    :required ())
  (let* ((limit (or (getf args :limit) 100))
         (project (current-project)))
    (if project
        (let* ((files (slot-value project 'hemis.core::indexed-files))
               (limited-files (subseq files 0 (min limit (length files)))))
          (list :count (length files)
                :showing (length limited-files)
                :files (mapcar (lambda (file-info)
                                 (list :path (slot-value file-info 'hemis.core::path)
                                       :language (slot-value file-info 'hemis.core::language)
                                       :size (slot-value file-info 'hemis.core::size)))
                               limited-files)))
        (list :error "No project loaded"))))
