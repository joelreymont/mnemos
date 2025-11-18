;;;; tree-sitter-stub.lisp
;;;; Stub for tree-sitter integration
;;;;
;;;; This file documents how to integrate tree-sitter when available.
;;;; For now, it provides a placeholder that delegates to sexp-parser.

(in-package :hemis.parser)

;;; ----------------------------------------------------------------------------
;;; Tree-Sitter Integration Notes
;;; ----------------------------------------------------------------------------

#|
To integrate tree-sitter with Hemis:

1. Install dependencies:
   - tree-sitter C library
   - Language grammars (compiled as .so/.dylib)
   - cl-tree-sitter (Common Lisp bindings)

2. Add to system dependencies:
   (asdf:defsystem "hemis"
     :depends-on (:cffi :cl-tree-sitter ...)
     ...)

3. Register language grammars:
   (cl-tree-sitter:register-language :common-lisp "tree-sitter-commonlisp")
   (cl-tree-sitter:register-language :python "tree-sitter-python")
   (cl-tree-sitter:register-language :typescript "tree-sitter-typescript")

4. Implement tree-sitter-parser class:
   (defclass tree-sitter-parser ()
     ((language :initarg :language)
      (ts-language :initarg :ts-language)))

   (defmethod parse-file ((parser tree-sitter-parser) file-path)
     (let* ((source (uiop:read-file-string file-path))
            (tree (cl-tree-sitter:parse-string
                   (slot-value parser 'ts-language)
                   source)))
       (cl-tree-sitter:root-node tree)))

5. Implement symbol extraction from AST:
   (defmethod extract-symbols ((parser tree-sitter-parser) tree file-path)
     ;; Walk the AST and extract symbol definitions
     ;; Based on node types from the grammar
     ...)

6. Performance considerations:
   - Cache parsed trees
   - Incremental re-parsing for changed files
   - Parallel parsing for multiple files

See: https://github.com/death/cl-tree-sitter
See: https://github.com/tree-sitter-grammars/tree-sitter-commonlisp
|#

;;; ----------------------------------------------------------------------------
;;; Stub Implementation
;;; ----------------------------------------------------------------------------

(defclass tree-sitter-parser ()
  ((language :initarg :language
             :initform :lisp
             :reader parser-language
             :documentation "Language being parsed."))
  (:documentation "Stub for tree-sitter parser - delegates to sexp-parser."))

(defmethod parse-file ((parser tree-sitter-parser) file-path)
  "Stub: delegates to sexp-parser for now."
  (log-warn "Tree-sitter not available, using sexp-parser fallback")
  (parse-file (make-sexp-parser (parser-language parser)) file-path))

(defmethod parse-string ((parser tree-sitter-parser) source-string)
  "Stub: delegates to sexp-parser for now."
  (log-warn "Tree-sitter not available, using sexp-parser fallback")
  (parse-string (make-sexp-parser (parser-language parser)) source-string))

(defmethod extract-symbols ((parser tree-sitter-parser) forms file-path)
  "Stub: delegates to sexp-parser for now."
  (extract-symbols (make-sexp-parser (parser-language parser)) forms file-path))

(defmethod extract-references ((parser tree-sitter-parser) forms file-path)
  "Stub: delegates to sexp-parser for now."
  (extract-references (make-sexp-parser (parser-language parser)) forms file-path))

(defun make-tree-sitter-parser (&optional (language :lisp))
  "Create a tree-sitter parser (stub - uses sexp-parser as fallback)."
  (make-instance 'tree-sitter-parser :language language))

;;; ----------------------------------------------------------------------------
;;; Availability Check
;;; ----------------------------------------------------------------------------

(defun parser-available-p (parser-type)
  "Check if a parser type is available."
  (ecase parser-type
    (:sexp t)  ; Always available
    (:tree-sitter nil)))  ; Not available yet
