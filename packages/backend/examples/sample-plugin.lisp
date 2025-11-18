;;;; sample-plugin.lisp
;;;; Example plugin for Hemis - demonstrates plugin capabilities

(in-package #:hemis.plugins)

;;;; ===========================================================================
;;;; Sample Plugin: Code Style Checker
;;;; ===========================================================================
;;;;
;;;; This plugin demonstrates how to create a custom analyzer that hooks into
;;;; Hemis's analysis pipeline to perform additional checks.
;;;;
;;;; Features:
;;;; - Checks for TODO/FIXME comments
;;;; - Tracks function complexity
;;;; - Reports on documentation coverage
;;;; - Maintains statistics across analysis

;;; Plugin State
(defvar *todos-found* nil "List of TODO/FIXME comments found.")
(defvar *complex-functions* nil "List of functions exceeding complexity threshold.")
(defvar *undocumented-functions* nil "List of functions without documentation.")

(defvar *complexity-threshold* 10 "Complexity threshold for warnings.")

;;; Helper Functions

(defun scan-for-todos (content file-path)
  "Scan file content for TODO/FIXME comments."
  (let ((todos nil)
        (lines (uiop:split-string content :separator '(#\Newline))))
    (loop for line in lines
          for line-num from 1
          do (when (or (search "TODO" line :test #'char-equal)
                      (search "FIXME" line :test #'char-equal))
               (push (list :file file-path
                          :line line-num
                          :text (string-trim '(#\Space #\Tab) line))
                     todos)))
    (nreverse todos)))

(defun check-function-complexity (symbol-info)
  "Check if function exceeds complexity threshold."
  (let ((name (getf symbol-info :name))
        (code (getf symbol-info :code ""))
        (file (getf symbol-info :file)))
    ;; Simple complexity metric: count branches
    (let ((complexity (+ (count-if (lambda (c) (search "IF" (string c) :test #'char-equal))
                                   (coerce code 'list))
                        (count-if (lambda (c) (search "COND" (string c) :test #'char-equal))
                                  (coerce code 'list))
                        (count-if (lambda (c) (search "CASE" (string c) :test #'char-equal))
                                  (coerce code 'list)))))
      (when (> complexity *complexity-threshold*)
        (push (list :function name
                   :file file
                   :complexity complexity)
              *complex-functions*)))))

(defun check-documentation (symbol-info)
  "Check if function has documentation."
  (let ((name (getf symbol-info :name))
        (docstring (getf symbol-info :docstring))
        (file (getf symbol-info :file)))
    (when (or (null docstring)
             (string= docstring ""))
      (push (list :function name :file file) *undocumented-functions*))))

;;; Hook Functions

(defun before-analysis-hook (path)
  "Called before analysis starts."
  (log-info "style-checker" "Starting style check for ~A" path)
  (setf *todos-found* nil
        *complex-functions* nil
        *undocumented-functions* nil))

(defun file-analyzed-hook (file-path content)
  "Called when a file is analyzed."
  (let ((todos (scan-for-todos content file-path)))
    (when todos
      (setf *todos-found* (append *todos-found* todos)))))

(defun symbol-extracted-hook (symbol-info)
  "Called when a symbol is extracted."
  (when (eq (getf symbol-info :type) :function)
    (check-function-complexity symbol-info)
    (check-documentation symbol-info)))

(defun after-analysis-hook (path)
  "Called after analysis completes."
  (log-info "style-checker" "Style check complete for ~A" path)

  ;; Report findings
  (format t "~%=== Style Check Report ===~%")

  (format t "~%TODOs/FIXMEs: ~D~%" (length *todos-found*))
  (dolist (todo *todos-found*)
    (format t "  ~A:~D - ~A~%"
            (getf todo :file)
            (getf todo :line)
            (getf todo :text)))

  (format t "~%Complex Functions (> ~D): ~D~%"
          *complexity-threshold*
          (length *complex-functions*))
  (dolist (func *complex-functions*)
    (format t "  ~A in ~A (complexity: ~D)~%"
            (getf func :function)
            (getf func :file)
            (getf func :complexity)))

  (format t "~%Undocumented Functions: ~D~%" (length *undocumented-functions*))
  (dolist (func *undocumented-functions*)
    (format t "  ~A in ~A~%"
            (getf func :function)
            (getf func :file)))

  (format t "~%"))

;;; Plugin Definition

(define-plugin "code-style-checker"
  :version "1.0.0"
  :description "Checks code style and reports issues"
  :author "Hemis Team"
  :hooks '(:before-analysis :after-analysis :file-analyzed :symbol-extracted)

  :load
  (progn
    (log-info "style-checker" "Loading code style checker plugin")

    ;; Register hook functions with appropriate priorities
    (add-hook-function :before-analysis #'before-analysis-hook :priority 60)
    (add-hook-function :after-analysis #'after-analysis-hook :priority 40)
    (add-hook-function :file-analyzed #'file-analyzed-hook :priority 50)
    (add-hook-function :symbol-extracted #'symbol-extracted-hook :priority 50)

    (log-info "style-checker" "Code style checker plugin loaded"))

  :unload
  (progn
    (log-info "style-checker" "Unloading code style checker plugin")

    ;; Clean up hook functions
    (remove-hook-function :before-analysis #'before-analysis-hook)
    (remove-hook-function :after-analysis #'after-analysis-hook)
    (remove-hook-function :file-analyzed #'file-analyzed-hook)
    (remove-hook-function :symbol-extracted #'symbol-extracted-hook)

    (log-info "style-checker" "Code style checker plugin unloaded")))

;;;; ===========================================================================
;;;; Usage Example
;;;; ===========================================================================
;;;;
;;;; To use this plugin:
;;;;
;;;; 1. Load the plugin system:
;;;;    (asdf:load-system :hemis)
;;;;
;;;; 2. Load this plugin file:
;;;;    (load "packages/backend/examples/sample-plugin.lisp")
;;;;
;;;; 3. The plugin is now active and will run during analysis:
;;;;    (hemis.index:analyze-directory "path/to/project")
;;;;
;;;; 4. To unload the plugin:
;;;;    (hemis.plugins:unload-plugin "code-style-checker")
;;;;
;;;; 5. To customize the complexity threshold:
;;;;    (setf hemis.plugins::*complexity-threshold* 15)
;;;;
;;;; ===========================================================================

;;;; Plugin Configuration (optional)
;;;;
;;;; You can add configuration options for your plugin:

(defun configure-style-checker (&key (complexity-threshold 10)
                                     (check-todos t)
                                     (check-docs t))
  "Configure the style checker plugin."
  (setf *complexity-threshold* complexity-threshold)
  (log-info "style-checker" "Configuration updated: threshold=~D" complexity-threshold))

;;;; Export configuration function
(export '(configure-style-checker) :hemis.plugins)

;;;; ===========================================================================
;;;; Testing the Plugin
;;;; ===========================================================================
;;;;
;;;; You can test the plugin with a simple file:
;;;;
;;;; (defun test-plugin ()
;;;;   (let ((test-code "
;;;;     (defun complex-function (x)
;;;;       ;; TODO: optimize this
;;;;       (if (> x 0)
;;;;           (if (< x 10)
;;;;               (if (oddp x)
;;;;                   'small-odd
;;;;                   'small-even)
;;;;               'large)
;;;;           'negative))
;;;;
;;;;     (defun undocumented-function (y)
;;;;       (* y 2))
;;;;   "))
;;;;     (file-analyzed-hook "test.lisp" test-code)
;;;;     (after-analysis-hook "test.lisp")))
;;;;
;;;; ===========================================================================
