;;;; package.lisp
;;;; Package definition for hemis.parser
;;;;
;;;; Parser abstraction layer for code analysis.
;;;; Supports pluggable backends (s-expression reader, tree-sitter, etc.)

(defpackage :hemis.parser
  (:use :cl)
  (:import-from :hemis.core
                #:log-info
                #:log-warn
                #:log-error
                #:make-source-position
                #:make-source-range
                #:make-location
                #:make-symbol-info)
  (:export
   ;; Parser registry
   #:register-parser
   #:get-parser
   #:available-parsers

   ;; Parsing API
   #:parse-file
   #:parse-string
   #:extract-symbols
   #:extract-references

   ;; Parser backends
   #:sexp-parser
   #:tree-sitter-parser
   #:make-sexp-parser
   #:make-tree-sitter-parser

   ;; Tree-sitter specific functions
   #:tree-sitter-available-p
   #:make-node-id
   #:parse-node-id
   #:find-node-at-position
   #:find-node-by-id
   #:extract-node-text

   ;; Language support
   #:lisp-language-p
   #:python-language-p
   #:typescript-language-p

   ;; Utilities
   #:detect-language
   #:parser-available-p

   ;; Convenience functions
   #:parse-lisp-file
   #:extract-lisp-symbols

   ;; Python parser
   #:parse-python-file
   #:extract-python-functions
   #:extract-python-classes
   #:extract-python-variables
   #:extract-python-imports
   #:register-python-parser))
