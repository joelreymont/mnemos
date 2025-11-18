#!/usr/bin/env sbcl --script
;;;; demo-workspace.lisp
;;;; Demonstration of the workspace management system

(load "packages/backend/src/core/package.lisp")
(load "packages/backend/src/core/utils.lisp")
(load "packages/backend/src/core/logging.lisp")
(load "packages/backend/src/workspace/package.lisp")
(load "packages/backend/src/workspace/workspace.lisp")

(in-package #:hemis.workspace)

(defun print-section (title)
  "Print a section header."
  (format t "~%~A~%" title)
  (format t "~A~%" (make-string (length title) :initial-element #\=)))

(defun print-workspace-info (workspace)
  "Print workspace information."
  (format t "Workspace: ~A~%" (workspace-name workspace))
  (format t "Root: ~A~%" (workspace-root workspace))
  (format t "Type: ~A~%" (workspace-type workspace))
  (format t "Projects: ~D~%~%" (length (workspace-projects workspace))))

(defun print-project-info (project)
  "Print project information."
  (format t "  - ~A (~A)~%" (project-name project) (project-type project))
  (format t "    Path: ~A~%" (project-path project))
  (when (project-version project)
    (format t "    Version: ~A~%" (project-version project))))

(defun demo-basic-workspace ()
  "Demonstrate basic workspace detection."
  (print-section "Basic Workspace Detection")

  (let* ((root-path (getcwd))
         (is-mono (is-monorepo-p root-path))
         (workspace-type (detect-workspace-type root-path)))
    (format t "Current directory: ~A~%" root-path)
    (format t "Is monorepo: ~A~%" is-mono)
    (format t "Workspace type: ~A~%~%" workspace-type)))

(defun demo-project-discovery ()
  "Demonstrate project discovery."
  (print-section "Project Discovery")

  (let* ((root-path (getcwd))
         (projects (find-sub-projects root-path)))
    (format t "Found ~D projects:~%~%" (length projects))
    (dolist (project projects)
      (print-project-info project)
      (format t "~%"))))

(defun demo-workspace-analysis ()
  "Demonstrate full workspace analysis."
  (print-section "Full Workspace Analysis")

  (let* ((root-path (getcwd))
         (workspace (analyze-workspace root-path)))
    (if workspace
        (progn
          (print-workspace-info workspace)
          (format t "Projects:~%")
          (dolist (project (workspace-projects workspace))
            (print-project-info project)
            (format t "~%")))
        (format t "Not a workspace or monorepo.~%"))))

(defun demo-workspace-aggregation ()
  "Demonstrate workspace statistics aggregation."
  (print-section "Workspace Statistics")

  (let* ((root-path (getcwd))
         (workspace (analyze-workspace root-path)))
    (when workspace
      (let* ((projects (workspace-projects workspace))
             (total-projects (length projects))
             (by-type (make-hash-table :test #'equal)))

        ;; Count projects by type
        (dolist (project projects)
          (let* ((type (project-type project))
                 (count (gethash type by-type 0)))
            (setf (gethash type by-type) (1+ count))))

        (format t "Total projects: ~D~%~%" total-projects)
        (format t "By type:~%")
        (maphash (lambda (type count)
                   (format t "  ~A: ~D~%" type count))
                 by-type)))))

(defun demo-specific-project-types ()
  "Demonstrate finding specific project types."
  (print-section "Find Specific Project Types")

  (let ((root-path (getcwd)))
    ;; Find npm projects
    (let ((npm-projects (find-npm-projects root-path)))
      (format t "NPM/Node.js projects: ~D~%" (length npm-projects))
      (dolist (project npm-projects)
        (format t "  - ~A (~A)~%"
                (project-name project)
                (project-path project))))

    (format t "~%")

    ;; Find Lisp projects
    (let ((lisp-projects (find-lisp-projects root-path)))
      (format t "Common Lisp projects: ~D~%" (length lisp-projects))
      (dolist (project lisp-projects)
        (format t "  - ~A (~A)~%"
                (project-name project)
                (project-path project))))

    (format t "~%")

    ;; Find Cargo projects
    (let ((cargo-projects (find-cargo-projects root-path)))
      (format t "Rust/Cargo projects: ~D~%" (length cargo-projects))
      (dolist (project cargo-projects)
        (format t "  - ~A (~A)~%"
                (project-name project)
                (project-path project))))))

(defun main ()
  "Run workspace management demonstrations."
  (format t "~%")
  (format t "╔══════════════════════════════════════════════╗~%")
  (format t "║   Hemis Workspace Management Demo           ║~%")
  (format t "╚══════════════════════════════════════════════╝~%")

  (handler-case
      (progn
        (demo-basic-workspace)
        (demo-project-discovery)
        (demo-workspace-analysis)
        (demo-workspace-aggregation)
        (demo-specific-project-types)

        (format t "~%")
        (print-section "Summary")
        (format t "✓ Workspace detection~%")
        (format t "✓ Project discovery~%")
        (format t "✓ Type-specific finding~%")
        (format t "✓ Statistics aggregation~%")
        (format t "~%All demonstrations completed successfully!~%~%"))
    (error (e)
      (format t "~%ERROR: ~A~%" e)
      (sb-ext:exit :code 1))))

;; Run if executed as script
(main)
