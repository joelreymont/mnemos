(in-package #:hemis.workspace)

;;;; Workspace Management Module
;;;;
;;;; Supports multi-project workspaces and monorepos:
;;;; - Detect and manage multiple projects
;;;; - Aggregate metrics across projects
;;;; - Handle project dependencies
;;;; - Support various workspace types (npm, cargo, lerna, etc.)

;;; ===========================================================================
;;; Data Structures
;;; ===========================================================================

(defstruct project
  "Represents a single project within a workspace."
  (name "" :type string)
  (path "" :type string)
  (language :unknown :type keyword)
  (type :unknown :type keyword)         ; :npm, :cargo, :lisp, :maven, etc.
  (dependencies nil :type list)
  (metadata nil :type list))            ; Additional metadata

(defstruct workspace
  "Represents a workspace containing multiple projects."
  (name "" :type string)
  (root "" :type string)
  (projects nil :type list)             ; List of project structs
  (config nil :type list)               ; Workspace configuration
  (type :unknown :type keyword))        ; :monorepo, :multi-repo, :standalone

;;; ===========================================================================
;;; Workspace Detection
;;; ===========================================================================

(defparameter *workspace-markers*
  '((:lerna . "lerna.json")
    (:npm-workspaces . "package.json")
    (:cargo-workspace . "Cargo.toml")
    (:maven-multi . "pom.xml")
    (:gradle-multi . "settings.gradle")
    (:poetry . "pyproject.toml")
    (:asdf . "*.asd"))
  "Markers that indicate workspace/monorepo structure.")

(defun is-monorepo-p (root-path)
  "Check if directory is a monorepo/workspace."
  (or (file-exists-p (merge-pathnames "lerna.json" root-path))
      (file-exists-p (merge-pathnames "pnpm-workspace.yaml" root-path))
      (file-exists-p (merge-pathnames "nx.json" root-path))
      (and (file-exists-p (merge-pathnames "package.json" root-path))
           (has-workspace-field-p (merge-pathnames "package.json" root-path)))
      (and (file-exists-p (merge-pathnames "Cargo.toml" root-path))
           (has-workspace-section-p (merge-pathnames "Cargo.toml" root-path)))))

(defun has-workspace-field-p (package-json-path)
  "Check if package.json has workspaces field."
  (handler-case
      (let ((content (uiop:read-file-string package-json-path)))
        (search "\"workspaces\"" content))
    (error () nil)))

(defun has-workspace-section-p (cargo-toml-path)
  "Check if Cargo.toml has workspace section."
  (handler-case
      (let ((content (uiop:read-file-string cargo-toml-path)))
        (search "[workspace]" content))
    (error () nil)))

(defun detect-workspace-type (root-path)
  "Detect the type of workspace."
  (cond
    ((file-exists-p (merge-pathnames "lerna.json" root-path)) :lerna)
    ((file-exists-p (merge-pathnames "pnpm-workspace.yaml" root-path)) :pnpm)
    ((file-exists-p (merge-pathnames "nx.json" root-path)) :nx)
    ((file-exists-p (merge-pathnames "Cargo.toml" root-path)) :cargo)
    ((has-workspace-field-p (merge-pathnames "package.json" root-path)) :npm-workspaces)
    (t :standalone)))

;;; ===========================================================================
;;; Project Discovery
;;; ===========================================================================

(defun find-npm-projects (root-path)
  "Find npm projects in workspace."
  (let ((projects nil))
    (labels ((search-dir (dir depth)
               (when (< depth 5) ; Limit recursion depth
                 (let ((package-json (merge-pathnames "package.json" dir)))
                   (when (file-exists-p package-json)
                     (push (make-project
                            :name (pathname-name (directory-namestring dir))
                            :path (namestring dir)
                            :language :javascript
                            :type :npm)
                           projects)))
                 ;; Recurse into subdirectories
                 (dolist (subdir (subdirectories dir))
                   (let ((dir-name (car (last (pathname-directory subdir)))))
                     (unless (member dir-name '("node_modules" "dist" "build") :test #'string=)
                       (search-dir subdir (1+ depth))))))))
      (search-dir (uiop:ensure-directory-pathname root-path) 0))
    (nreverse projects)))

(defun find-cargo-projects (root-path)
  "Find Cargo projects in workspace."
  (let ((projects nil))
    (labels ((search-dir (dir depth)
               (when (< depth 5)
                 (let ((cargo-toml (merge-pathnames "Cargo.toml" dir)))
                   (when (file-exists-p cargo-toml)
                     (push (make-project
                            :name (pathname-name (directory-namestring dir))
                            :path (namestring dir)
                            :language :rust
                            :type :cargo)
                           projects)))
                 (dolist (subdir (subdirectories dir))
                   (let ((dir-name (car (last (pathname-directory subdir)))))
                     (unless (member dir-name '("target" ".cargo") :test #'string=)
                       (search-dir subdir (1+ depth))))))))
      (search-dir (uiop:ensure-directory-pathname root-path) 0))
    (nreverse projects)))

(defun find-lisp-projects (root-path)
  "Find Lisp projects (ASDF systems) in workspace."
  (let ((projects nil))
    (dolist (file (directory-files root-path "*.asd"))
      (push (make-project
             :name (pathname-name file)
             :path (namestring (uiop:pathname-directory-pathname file))
             :language :lisp
             :type :asdf)
            projects))
    (nreverse projects)))

(defun find-sub-projects (root-path)
  "Find all sub-projects in workspace."
  (append (find-npm-projects root-path)
          (find-cargo-projects root-path)
          (find-lisp-projects root-path)))

;;; ===========================================================================
;;; Workspace Operations
;;; ===========================================================================

(defun create-workspace (root-path &optional (name nil))
  "Create a new workspace at the given path."
  (let* ((workspace-name (or name (pathname-name (directory-namestring root-path))))
         (workspace-type (detect-workspace-type root-path))
         (projects (find-sub-projects root-path)))
    (make-workspace
     :name workspace-name
     :root (namestring root-path)
     :type workspace-type
     :projects projects)))

(defun add-project (workspace project)
  "Add a project to workspace."
  (push project (workspace-projects workspace))
  workspace)

(defun remove-project (workspace project-name)
  "Remove a project from workspace by name."
  (setf (workspace-projects workspace)
        (remove-if (lambda (p) (string= (project-name p) project-name))
                   (workspace-projects workspace)))
  workspace)

(defun list-projects (workspace)
  "List all projects in workspace."
  (workspace-projects workspace))

;;; ===========================================================================
;;; Workspace Analysis
;;; ===========================================================================

(defun analyze-workspace (workspace)
  "Perform comprehensive analysis across all projects in workspace."
  (let ((results nil))
    (dolist (project (workspace-projects workspace))
      (push (list :project (project-name project)
                  :path (project-path project)
                  :language (project-language project)
                  :stats (hemis.stats:analyze-project (project-path project)))
            results))
    (nreverse results)))

(defun workspace-statistics (workspace)
  "Aggregate statistics across all workspace projects."
  (let ((total-files 0)
        (total-lines 0)
        (total-symbols 0)
        (projects-analyzed 0))
    (dolist (project (workspace-projects workspace))
      (handler-case
          (let ((stats (hemis.stats:analyze-project (project-path project))))
            (when stats
              (incf total-files (hemis.stats:project-stats-total-files stats))
              (incf total-lines (hemis.stats:project-stats-total-lines stats))
              (incf total-symbols (hemis.stats:project-stats-total-symbols stats))
              (incf projects-analyzed)))
        (error (e)
          (log-warning "workspace" "Failed to analyze project ~A: ~A"
                      (project-name project) e))))
    (list :total-projects (length (workspace-projects workspace))
          :projects-analyzed projects-analyzed
          :total-files total-files
          :total-lines total-lines
          :total-symbols total-symbols)))

(defun workspace-dependencies (workspace)
  "Analyze dependencies across workspace projects."
  (let ((all-deps nil))
    (dolist (project (workspace-projects workspace))
      (handler-case
          (let ((deps (hemis.deps:build-dependency-graph (project-path project))))
            (when deps
              (push (list :project (project-name project)
                         :dependencies deps)
                    all-deps)))
        (error (e)
          (log-warning "workspace" "Failed to analyze dependencies for ~A: ~A"
                      (project-name project) e))))
    (nreverse all-deps)))

(defun workspace-quality-score (workspace)
  "Calculate average quality score across workspace."
  (let ((scores nil))
    (dolist (project (workspace-projects workspace))
      (handler-case
          (let ((quality (hemis.quality:analyze-code-quality (project-path project))))
            (when quality
              (push (hemis.quality:quality-report-score quality) scores)))
        (error (e)
          (log-warning "workspace" "Failed to analyze quality for ~A: ~A"
                      (project-name project) e))))
    (if scores
        (/ (reduce #'+ scores) (length scores) 1.0)
        0.0)))

;;; ===========================================================================
;;; Configuration Management
;;; ===========================================================================

(defun load-workspace-config (workspace-path)
  "Load workspace configuration from .hemis-workspace.json."
  (let ((config-file (merge-pathnames ".hemis-workspace.json" workspace-path)))
    (when (file-exists-p config-file)
      (handler-case
          (with-open-file (stream config-file :direction :input)
            (jonathan:parse stream))
        (error (e)
          (log-warning "workspace" "Failed to load config: ~A" e)
          nil)))))

(defun save-workspace-config (workspace config-path)
  "Save workspace configuration to file."
  (let ((config (list :name (workspace-name workspace)
                      :root (workspace-root workspace)
                      :type (workspace-type workspace)
                      :projects (mapcar (lambda (p)
                                         (list :name (project-name p)
                                               :path (project-path p)
                                               :language (project-language p)))
                                       (workspace-projects workspace)))))
    (with-open-file (stream config-path
                           :direction :output
                           :if-exists :supersede
                           :if-does-not-exist :create)
      (format stream "~A~%" (jonathan:to-json config :from :alist)))))

(defun load-workspace (&optional (root-path (getcwd)))
  "Load workspace from directory."
  (let ((workspace (create-workspace root-path)))
    (let ((config (load-workspace-config root-path)))
      (when config
        (setf (workspace-config workspace) config)))
    workspace))

(defun save-workspace (workspace &optional (output-path nil))
  "Save workspace configuration."
  (let ((config-path (or output-path
                        (merge-pathnames ".hemis-workspace.json"
                                       (workspace-root workspace)))))
    (save-workspace-config workspace config-path)))
