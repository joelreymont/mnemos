(defpackage #:hemis-v2.dev.hot-reload
  (:use #:cl)
  (:export
   ;; Hot reload configuration
   #:*hot-reload-enabled*
   #:*watched-directories*
   #:*reload-hooks*

   ;; Hot reload control
   #:start-hot-reload
   #:stop-hot-reload
   #:reload-system

   ;; File watching
   #:watch-directory
   #:unwatch-directory

   ;; Hooks
   #:add-reload-hook
   #:remove-reload-hook

   ;; Status
   #:hot-reload-status))

(in-package #:hemis-v2.dev.hot-reload)

;;; Configuration

(defparameter *hot-reload-enabled* nil
  "Whether hot reload is currently active")

(defparameter *watched-directories* nil
  "List of directories being watched for changes")

(defparameter *reload-hooks* nil
  "List of functions to call after successful reload")

(defparameter *watch-thread* nil
  "Thread running the file watcher")

(defparameter *file-checksums* (make-hash-table :test 'equal)
  "Hash table mapping file paths to their last known checksums")

(defparameter *last-check-time* 0
  "Last time files were checked for changes")

(defparameter *check-interval* 2
  "Seconds between file change checks")

;;; File Change Detection

(defun file-checksum (file-path)
  "Calculate MD5 checksum of a file"
  (handler-case
      (with-open-file (stream file-path :direction :input :element-type '(unsigned-byte 8))
        (let ((buffer (make-array 8192 :element-type '(unsigned-byte 8)))
              (md5 (ironclad:make-digest :md5)))
          (loop for bytes = (read-sequence buffer stream)
                while (plusp bytes)
                do (ironclad:update-digest md5 buffer :end bytes))
          (ironclad:byte-array-to-hex-string (ironclad:produce-digest md5))))
    (error (e)
      (hemis-v2.logging:log-warn (format nil "Failed to checksum ~A: ~A" file-path e))
      nil)))

(defun collect-watched-files ()
  "Collect all Lisp files in watched directories"
  (let ((files nil))
    (dolist (dir *watched-directories*)
      (when (probe-file dir)
        (setf files
              (append files
                      (directory (merge-pathnames "**/*.lisp" dir))
                      (directory (merge-pathnames "**/*.asd" dir))))))
    (remove-duplicates files :test #'equal)))

(defun check-for-changes ()
  "Check watched files for changes, return list of changed files"
  (let ((changed-files nil))
    (dolist (file (collect-watched-files))
      (let* ((file-path (namestring file))
             (old-checksum (gethash file-path *file-checksums*))
             (new-checksum (file-checksum file-path)))
        (when (and new-checksum (not (equal old-checksum new-checksum)))
          (push file-path changed-files)
          (setf (gethash file-path *file-checksums*) new-checksum))))
    (nreverse changed-files)))

;;; Reload System

(defun reload-system (&optional (system-name :hemis-v2))
  "Reload the Hemis system"
  (handler-case
      (progn
        (hemis-v2.logging:log-info "Reloading system...")

        ;; Clear FASL cache to force recompilation
        (asdf:clear-system system-name)

        ;; Reload system
        (asdf:load-system system-name :force t)

        ;; Run reload hooks
        (dolist (hook *reload-hooks*)
          (handler-case
              (funcall hook)
            (error (e)
              (hemis-v2.logging:log-error
               (format nil "Reload hook failed: ~A" e)))))

        (hemis-v2.logging:log-info "✓ System reloaded successfully")
        t)
    (error (e)
      (hemis-v2.logging:log-error
       (format nil "✗ Reload failed: ~A" e))
      nil)))

;;; File Watching

(defun watch-loop ()
  "Main loop for file watching"
  (loop while *hot-reload-enabled*
        do
        (handler-case
            (let ((now (get-universal-time)))
              ;; Only check every N seconds
              (when (>= (- now *last-check-time*) *check-interval*)
                (setf *last-check-time* now)

                ;; Check for changes
                (let ((changed-files (check-for-changes)))
                  (when changed-files
                    (hemis-v2.logging:log-info
                     (format nil "Files changed: ~{~A~^, ~}"
                             (mapcar #'pathname-name changed-files)))

                    ;; Reload system
                    (reload-system))))

              ;; Sleep to avoid busy-waiting
              (sleep 1))
          (error (e)
            (hemis-v2.logging:log-error
             (format nil "Watch loop error: ~A" e))
            (sleep 5)))))

(defun start-hot-reload (&key (directories '("src/")))
  "Start hot reload file watching

Parameters:
  directories - List of directories to watch (relative to system root)"
  (when *hot-reload-enabled*
    (hemis-v2.logging:log-warn "Hot reload already running")
    (return-from start-hot-reload nil))

  (setf *hot-reload-enabled* t)

  ;; Convert relative paths to absolute
  (setf *watched-directories*
        (mapcar (lambda (dir)
                  (merge-pathnames dir (asdf:system-source-directory :hemis-v2)))
                directories))

  ;; Initialize checksums
  (clrhash *file-checksums*)
  (dolist (file (collect-watched-files))
    (setf (gethash (namestring file) *file-checksums*)
          (file-checksum (namestring file))))

  ;; Start watch thread
  (setf *watch-thread*
        (bt:make-thread #'watch-loop :name "hot-reload-watcher"))

  (hemis-v2.logging:log-info
   (format nil "Hot reload started, watching: ~{~A~^, ~}" *watched-directories*))

  t)

(defun stop-hot-reload ()
  "Stop hot reload file watching"
  (unless *hot-reload-enabled*
    (hemis-v2.logging:log-warn "Hot reload not running")
    (return-from stop-hot-reload nil))

  (setf *hot-reload-enabled* nil)

  ;; Wait for thread to finish
  (when (and *watch-thread* (bt:thread-alive-p *watch-thread*))
    (bt:join-thread *watch-thread* :timeout 5))

  (setf *watch-thread* nil)
  (clrhash *file-checksums*)

  (hemis-v2.logging:log-info "Hot reload stopped")
  t)

;;; Directory Management

(defun watch-directory (directory)
  "Add a directory to watch list"
  (let ((abs-dir (merge-pathnames directory (asdf:system-source-directory :hemis-v2))))
    (unless (member abs-dir *watched-directories* :test #'equal)
      (push abs-dir *watched-directories*)
      (hemis-v2.logging:log-info (format nil "Now watching: ~A" abs-dir)))))

(defun unwatch-directory (directory)
  "Remove a directory from watch list"
  (let ((abs-dir (merge-pathnames directory (asdf:system-source-directory :hemis-v2))))
    (setf *watched-directories*
          (remove abs-dir *watched-directories* :test #'equal))
    (hemis-v2.logging:log-info (format nil "Stopped watching: ~A" abs-dir))))

;;; Hooks

(defun add-reload-hook (function)
  "Add a function to call after successful reload"
  (pushnew function *reload-hooks*))

(defun remove-reload-hook (function)
  "Remove a reload hook"
  (setf *reload-hooks* (remove function *reload-hooks*)))

;;; Status

(defun hot-reload-status ()
  "Get hot reload status"
  (list :enabled *hot-reload-enabled*
        :watching *watched-directories*
        :files-tracked (hash-table-count *file-checksums*)
        :hooks (length *reload-hooks*)
        :check-interval *check-interval*))

;;; Example usage:
;;;
;;; ;; Start hot reload in development
;;; (start-hot-reload :directories '("src/" "tests/"))
;;;
;;; ;; Add a hook to restart server after reload
;;; (add-reload-hook
;;;   (lambda ()
;;;     (hemis-v2.api:restart-server)))
;;;
;;; ;; Check status
;;; (hot-reload-status)
;;; ; => (:ENABLED T :WATCHING ("src/") :FILES-TRACKED 45 :HOOKS 1)
;;;
;;; ;; Stop hot reload
;;; (stop-hot-reload)
;;;
;;; ;; Manual reload
;;; (reload-system)
