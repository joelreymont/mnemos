;;;; tree-sitter-config.lisp
;;;; Configuration for loading tree-sitter native libraries
;;;;
;;;; This file optionally loads cl-tree-sitter if available and configures
;;;; CFFI to find tree-sitter libraries in common locations (e.g., Homebrew on macOS).
;;;;
;;;; NOTE: This file doesn't define or use any package - it runs at compile/load time
;;;; to configure the environment before other parser files load.

;; Add Homebrew and common library paths to CFFI search directories
;; This runs at compile and load time
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :cffi)
  (require :asdf)

  (let ((search-paths '("/opt/homebrew/lib/"       ; Homebrew on Apple Silicon
                       "/usr/local/lib/"           ; Homebrew on Intel / standard location
                       "/opt/local/lib/"           ; MacPorts
                       "/usr/lib/")))              ; System libraries
    (dolist (path search-paths)
      (when (probe-file path)
        (pushnew (pathname path) cffi:*foreign-library-directories* :test #'equal)
        (format t "~&; Added library search path: ~A~%" path)))))

;; Try to load cl-tree-sitter if available (only at load time to avoid ASDF warnings)
(eval-when (:load-toplevel :execute)
  (format t "~&; Attempting to load cl-tree-sitter (optional)...~%")
  (handler-case
      (progn
        (asdf:load-system :cl-tree-sitter :verbose nil)
        (format t "~&; cl-tree-sitter loaded successfully!~%"))
    (error (e)
      (format t "~&; cl-tree-sitter not available (this is OK - using fallback mode)~%")
      (format t "~&; Reason: ~A~%" (type-of e)))))
