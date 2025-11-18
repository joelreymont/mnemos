;;;; paths.lisp
;;;; Path utilities for Hemis configuration

(in-package :hemis.config)

;;; ----------------------------------------------------------------------------
;;; Home Directory
;;; ----------------------------------------------------------------------------

(defun hemis-home-dir ()
  "Get the Hemis home directory (~/Library/Application Support/Hemis or ~/.hemis)."
  (let ((home (user-homedir-pathname)))
    (uiop:ensure-directory-pathname
     #+darwin (merge-pathnames "Library/Application Support/Hemis/" home)
     #-darwin (merge-pathnames ".hemis/" home))))

(defun ensure-hemis-home ()
  "Ensure the Hemis home directory exists."
  (uiop:ensure-all-directories-exist (hemis-home-dir)))

;;; ----------------------------------------------------------------------------
;;; Global Paths
;;; ----------------------------------------------------------------------------

(defun hemis-config-dir ()
  "Get the path to the Hemis configuration directory."
  (hemis-home-dir))

(defun hemis-config-file ()
  "Get the path to the global Hemis configuration file."
  (merge-pathnames "config.toml" (hemis-home-dir)))

(defun hemis-models-dir ()
  "Get the path to the models directory."
  (merge-pathnames "models/" (hemis-home-dir)))

(defun hemis-logs-dir ()
  "Get the path to the logs directory."
  (merge-pathnames "logs/" (hemis-home-dir)))

(defun hemis-cache-dir ()
  "Get the path to the cache directory."
  (merge-pathnames "cache/" (hemis-home-dir)))

(defun hemis-projects-dir ()
  "Get the path to the projects directory."
  (merge-pathnames "projects/" (hemis-home-dir)))

;;; ----------------------------------------------------------------------------
;;; Project Paths
;;; ----------------------------------------------------------------------------

(defun project-hemis-dir (project-root)
  "Get the .hemis directory for a project."
  (merge-pathnames ".hemis/" (uiop:ensure-directory-pathname project-root)))

(defun project-config-file (project-root)
  "Get the path to a project's configuration file."
  (merge-pathnames "config.toml" (project-hemis-dir project-root)))

(defun project-index-dir (project-root)
  "Get the path to a project's index directory."
  (merge-pathnames "index/" (project-hemis-dir project-root)))

(defun project-notes-dir (project-root)
  "Get the path to a project's notes directory."
  (merge-pathnames "notes/" (project-hemis-dir project-root)))
