;;;; project.lisp
;;;; Project management for Hemis

(in-package :hemis.index)

;;; ----------------------------------------------------------------------------
;;; Project Storage
;;; ----------------------------------------------------------------------------

(defparameter *current-project* nil
  "The currently active project.")

(defparameter *projects* (make-string-hash-table 10)
  "Table of loaded projects, keyed by project ID.")

;;; ----------------------------------------------------------------------------
;;; Project Operations
;;; ----------------------------------------------------------------------------

(defun create-project (name root-path)
  "Create a new project."
  (let ((project (make-project)))
    (setf (slot-value project 'hemis.core::id) (hemis.core:generate-id "proj"))
    (setf (slot-value project 'hemis.core::name) name)
    (setf (slot-value project 'hemis.core::root-path) (namestring root-path))
    (setf (slot-value project 'hemis.core::config) (make-string-hash-table))
    (setf (slot-value project 'hemis.core::indexed-files) '())
    (setf (slot-value project 'hemis.core::last-indexed) nil)
    (setf (slot-value project 'hemis.core::metadata) '())
    (setf (gethash (slot-value project 'hemis.core::id) *projects*) project)
    (log-info "Created project: ~A (~A)" name (slot-value project 'hemis.core::id))
    project))

(defun load-project (project-id)
  "Load a project by ID."
  (let ((project (gethash project-id *projects*)))
    (if project
        (progn
          (setf *current-project* project)
          (log-info "Loaded project: ~A" project-id)
          project)
        (progn
          (log-error "Project not found: ~A" project-id)
          nil))))

(defun save-project (project)
  "Save a project (placeholder - actual persistence not implemented yet)."
  (let ((id (slot-value project 'hemis.core::id)))
    (setf (gethash id *projects*) project)
    (log-info "Saved project: ~A" id)
    project))

(defun project-exists-p (project-id)
  "Check if a project exists."
  (nth-value 1 (gethash project-id *projects*)))

;;; ----------------------------------------------------------------------------
;;; Project Indexing
;;; ----------------------------------------------------------------------------

(defun index-project (project)
  "Index all files in a project and extract symbols."
  (let* ((root-path (slot-value project 'hemis.core::root-path))
         (files (scan-directory root-path))
         (symbol-count 0))
    (log-info "Indexing ~A files in project ~A"
              (length files)
              (slot-value project 'hemis.core::name))

    ;; Index files and extract symbols
    (dolist (file files)
      (let ((file-info (scan-file file)))
        (when file-info
          (push file-info (slot-value project 'hemis.core::indexed-files))

          ;; Extract symbols from file
          (let ((symbols (extract-symbols-from-file file)))
            (when symbols
              (dolist (symbol symbols)
                (add-symbol symbol)
                (incf symbol-count)))))))

    (setf (slot-value project 'hemis.core::last-indexed) (hemis.core:timestamp))
    (log-info "Indexing complete: ~A files, ~A symbols extracted"
              (length files) symbol-count)
    project))

(defun reindex-project (project)
  "Re-index a project."
  (setf (slot-value project 'hemis.core::indexed-files) '())
  (clear-symbol-graph)
  (index-project project))

;;; ----------------------------------------------------------------------------
;;; Project Queries
;;; ----------------------------------------------------------------------------

(defun current-project ()
  "Get the currently active project."
  *current-project*)

(defun all-projects ()
  "Get all loaded projects."
  (loop for project being the hash-values of *projects*
        collect project))

(defun find-project-by-name (name)
  "Find a project by name."
  (loop for project being the hash-values of *projects*
        when (string= (slot-value project 'hemis.core::name) name)
        return project))
