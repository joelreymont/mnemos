#!/usr/bin/env sbcl --script
;;;; demo-plugins.lisp
;;;; Demonstration of the plugin system

(load "packages/backend/src/core/package.lisp")
(load "packages/backend/src/core/utils.lisp")
(load "packages/backend/src/core/logging.lisp")
(load "packages/backend/src/plugins/package.lisp")
(load "packages/backend/src/plugins/plugin-system.lisp")

(in-package #:hemis.plugins)

(defun print-section (title)
  "Print a section header."
  (format t "~%~A~%" title)
  (format t "~A~%" (make-string (length title) :initial-element #\=)))

(defun demo-plugin-definition ()
  "Demonstrate defining a plugin."
  (print-section "Plugin Definition")

  ;; Define a simple logging plugin
  (define-plugin "logging-plugin"
    :version "1.0.0"
    :description "Adds enhanced logging to analysis"
    :author "Demo Author"
    :hooks '(:before-analysis :after-analysis :file-analyzed)
    :load (format t "Loading logging plugin...~%")
    :unload (format t "Unloading logging plugin...~%"))

  (format t "✓ Plugin defined and registered~%"))

(defun demo-hook-functions ()
  "Demonstrate adding functions to hooks."
  (print-section "Hook Functions")

  ;; Add some hook functions with different priorities
  (add-hook-function :before-analysis
                     (lambda (path)
                       (format t "HIGH priority: Starting analysis of ~A~%" path))
                     :priority 90)

  (add-hook-function :before-analysis
                     (lambda (path)
                       (format t "MEDIUM priority: Preparing analysis of ~A~%" path))
                     :priority 50)

  (add-hook-function :before-analysis
                     (lambda (path)
                       (format t "LOW priority: Initializing analysis of ~A~%" path))
                     :priority 10)

  (format t "✓ Added 3 hook functions with different priorities~%"))

(defun demo-running-hooks ()
  "Demonstrate running hooks."
  (print-section "Running Hooks")

  (format t "Running :before-analysis hook:~%")
  (run-hooks :before-analysis "/path/to/project")

  (format t "~%Running :file-analyzed hook:~%")
  (add-hook-function :file-analyzed
                     (lambda (file symbols)
                       (format t "Analyzed ~A, found ~D symbols~%" file symbols))
                     :priority 50)
  (run-hooks :file-analyzed "example.lisp" 42))

(defun demo-plugin-registry ()
  "Demonstrate plugin registry operations."
  (print-section "Plugin Registry")

  ;; List all plugins
  (let ((plugins (list-plugins)))
    (format t "Registered plugins: ~D~%~%" (length plugins))
    (dolist (plugin plugins)
      (format t "  - ~A v~A~%" (plugin-name plugin) (plugin-version plugin))
      (format t "    Description: ~A~%" (plugin-description plugin))
      (format t "    Author: ~A~%" (plugin-author plugin))
      (format t "    Enabled: ~A~%" (plugin-enabled plugin))
      (format t "    Hooks: ~A~%~%" (plugin-hooks plugin)))))

(defun demo-plugin-lifecycle ()
  "Demonstrate plugin lifecycle management."
  (print-section "Plugin Lifecycle")

  ;; Define another plugin
  (define-plugin "metrics-plugin"
    :version "2.0.0"
    :description "Collects code metrics"
    :author "Metrics Team"
    :hooks '(:quality-calculated)
    :load (format t "Metrics plugin loaded~%")
    :unload (format t "Metrics plugin unloaded~%"))

  (format t "~%")

  ;; Enable/disable plugin
  (format t "Disabling metrics-plugin...~%")
  (disable-plugin "metrics-plugin")

  (let ((plugin (find-plugin "metrics-plugin")))
    (format t "Plugin enabled status: ~A~%~%" (plugin-enabled plugin)))

  (format t "Re-enabling metrics-plugin...~%")
  (enable-plugin "metrics-plugin")

  (let ((plugin (find-plugin "metrics-plugin")))
    (format t "Plugin enabled status: ~A~%~%" (plugin-enabled plugin))))

(defun demo-complex-plugin ()
  "Demonstrate a more complex plugin with state."
  (print-section "Complex Plugin Example")

  (let ((file-count 0)
        (symbol-count 0))

    ;; Define a statistics collecting plugin
    (define-plugin "stats-collector"
      :version "1.5.0"
      :description "Collects statistics during analysis"
      :author "Stats Team"
      :hooks '(:file-analyzed :symbol-extracted)
      :load (progn
              (setf file-count 0
                    symbol-count 0)
              (format t "Statistics collector initialized~%"))
      :unload (format t "Final stats: ~D files, ~D symbols~%"
                      file-count symbol-count))

    ;; Add hook functions that update state
    (add-hook-function :file-analyzed
                       (lambda (file symbols)
                         (declare (ignore file symbols))
                         (incf file-count))
                       :priority 50)

    (add-hook-function :symbol-extracted
                       (lambda (symbol)
                         (declare (ignore symbol))
                         (incf symbol-count))
                       :priority 50)

    ;; Simulate some analysis
    (format t "~%Simulating analysis...~%")
    (run-hooks :file-analyzed "file1.lisp" 10)
    (dotimes (i 10)
      (run-hooks :symbol-extracted "some-symbol"))

    (run-hooks :file-analyzed "file2.lisp" 15)
    (dotimes (i 15)
      (run-hooks :symbol-extracted "another-symbol"))

    (format t "~%Current stats: ~D files, ~D symbols~%~%"
            file-count symbol-count)))

(defun demo-standard-hooks ()
  "Demonstrate standard hooks."
  (print-section "Standard Hooks")

  (format t "Standard hooks registered by the system:~%~%")
  (let ((standard-hooks '(:before-analysis :after-analysis
                          :before-parse :after-parse
                          :file-analyzed :symbol-extracted
                          :quality-calculated :report-generated)))
    (dolist (hook standard-hooks)
      (format t "  - ~A~%" hook)))

  (format t "~%These hooks can be used by plugins to extend Hemis behavior.~%"))

(defun demo-plugin-api ()
  "Demonstrate plugin API version."
  (print-section "Plugin API")

  (format t "Current plugin API version: ~A~%~%" (plugin-api-version))
  (format t "Plugins should check this version for compatibility.~%"))

(defun main ()
  "Run plugin system demonstrations."
  (format t "~%")
  (format t "╔══════════════════════════════════════════════╗~%")
  (format t "║   Hemis Plugin System Demo                  ║~%")
  (format t "╚══════════════════════════════════════════════╝~%")

  (handler-case
      (progn
        (demo-plugin-definition)
        (demo-hook-functions)
        (demo-running-hooks)
        (demo-plugin-registry)
        (demo-plugin-lifecycle)
        (demo-complex-plugin)
        (demo-standard-hooks)
        (demo-plugin-api)

        (format t "~%")
        (print-section "Summary")
        (format t "✓ Plugin definition~%")
        (format t "✓ Hook registration~%")
        (format t "✓ Priority-based execution~%")
        (format t "✓ Plugin lifecycle~%")
        (format t "✓ State management~%")
        (format t "✓ Standard hooks~%")
        (format t "~%All demonstrations completed successfully!~%~%"))
    (error (e)
      (format t "~%ERROR: ~A~%" e)
      (sb-ext:exit :code 1))))

;; Run if executed as script
(main)
