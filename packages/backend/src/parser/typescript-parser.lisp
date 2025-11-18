(in-package #:hemis.parser)

;;;; TypeScript/JavaScript Language Parser
;;;;
;;;; Parses TypeScript and JavaScript source code to extract symbols:
;;;; - Functions (function, arrow functions)
;;;; - Classes (class)
;;;; - Interfaces (TypeScript only)
;;;; - Types (TypeScript only)
;;;; - Variables (const, let, var)
;;;; - Imports (import, require)
;;;; - Exports (export)
;;;;
;;;; This is a regex-based parser. For production use,
;;;; integrate with tree-sitter-typescript for accurate parsing.

;;; ===========================================================================
;;; TypeScript/JavaScript Symbol Extraction
;;; ===========================================================================

(defun parse-typescript-file (file-path)
  "Parse TypeScript/JavaScript file and extract symbols.
  Returns list of symbol-info structures."
  (handler-case
      (let ((content (read-file-contents file-path))
            (symbols nil))
        (when content
          ;; Extract functions
          (setf symbols (append symbols (extract-ts-functions content file-path)))
          ;; Extract classes
          (setf symbols (append symbols (extract-ts-classes content file-path)))
          ;; Extract interfaces (TypeScript)
          (setf symbols (append symbols (extract-ts-interfaces content file-path)))
          ;; Extract types (TypeScript)
          (setf symbols (append symbols (extract-ts-types content file-path)))
          ;; Extract variables
          (setf symbols (append symbols (extract-ts-variables content file-path)))
          ;; Extract imports
          (setf symbols (append symbols (extract-ts-imports content file-path))))
        symbols)
    (error (e)
      (hemis.core:log-error "ts-parser" "Failed to parse ~A: ~A" file-path e)
      nil)))

(defun extract-ts-functions (content file-path)
  "Extract function definitions from TypeScript/JavaScript content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Regular function: function name(args)
               (multiple-value-bind (match groups)
                   (scan-to-strings "\\bfunction\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)\\s*\\(" line-text)
                 (when match
                   (let ((func-name (aref groups 0)))
                     (push (hemis.core:make-symbol-info
                            :name func-name
                            :kind :function
                            :location (hemis.core:make-location
                                       :file file-path
                                       :range (hemis.core:make-source-range
                                               :start (hemis.core:make-source-position
                                                       :line line-number
                                                       :column 0)
                                               :end (hemis.core:make-source-position
                                                     :line line-number
                                                     :column (length line-text)))))
                           symbols))))

               ;; Arrow function assigned to const/let/var: const name = () =>
               (multiple-value-bind (match groups)
                   (scan-to-strings "(?:const|let|var)\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)\\s*=\\s*\\([^)]*\\)\\s*=>" line-text)
                 (when match
                   (let ((func-name (aref groups 0)))
                     (push (hemis.core:make-symbol-info
                            :name func-name
                            :kind :function
                            :location (hemis.core:make-location
                                       :file file-path
                                       :range (hemis.core:make-source-range
                                               :start (hemis.core:make-source-position
                                                       :line line-number
                                                       :column 0)
                                               :end (hemis.core:make-source-position
                                                     :line line-number
                                                     :column (length line-text)))))
                           symbols))))

               ;; Method in class: methodName(args) { or async methodName(
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s+(?:async\\s+)?([a-zA-Z_$][a-zA-Z0-9_$]*)\\s*\\([^)]*\\)\\s*[{:]" line-text)
                 (when match
                   (let ((method-name (aref groups 0)))
                     ;; Skip constructor and common keywords
                     (unless (member method-name '("constructor" "if" "for" "while" "switch")
                                    :test #'string=)
                       (push (hemis.core:make-symbol-info
                              :name method-name
                              :kind :method
                              :location (hemis.core:make-location
                                         :file file-path
                                         :range (hemis.core:make-source-range
                                                 :start (hemis.core:make-source-position
                                                         :line line-number
                                                         :column 0)
                                                 :end (hemis.core:make-source-position
                                                       :line line-number
                                                       :column (length line-text)))))
                             symbols)))))))
    (nreverse symbols)))

(defun extract-ts-classes (content file-path)
  "Extract class definitions from TypeScript/JavaScript content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (multiple-value-bind (match groups)
                 ;; Match: class ClassName or export class ClassName
                 (scan-to-strings "(?:export\\s+)?class\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)\\s*[{<]" line-text)
               (when match
                 (let ((class-name (aref groups 0)))
                   (push (hemis.core:make-symbol-info
                          :name class-name
                          :kind :class
                          :location (hemis.core:make-location
                                     :file file-path
                                     :range (hemis.core:make-source-range
                                             :start (hemis.core:make-source-position
                                                     :line line-number
                                                     :column 0)
                                             :end (hemis.core:make-source-position
                                                   :line line-number
                                                   :column (length line-text)))))
                         symbols)))))
    (nreverse symbols)))

(defun extract-ts-interfaces (content file-path)
  "Extract interface definitions from TypeScript content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (multiple-value-bind (match groups)
                 ;; Match: interface InterfaceName or export interface InterfaceName
                 (scan-to-strings "(?:export\\s+)?interface\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)\\s*[{<]" line-text)
               (when match
                 (let ((interface-name (aref groups 0)))
                   (push (hemis.core:make-symbol-info
                          :name interface-name
                          :kind :interface
                          :location (hemis.core:make-location
                                     :file file-path
                                     :range (hemis.core:make-source-range
                                             :start (hemis.core:make-source-position
                                                     :line line-number
                                                     :column 0)
                                             :end (hemis.core:make-source-position
                                                   :line line-number
                                                   :column (length line-text)))))
                         symbols)))))
    (nreverse symbols)))

(defun extract-ts-types (content file-path)
  "Extract type definitions from TypeScript content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (multiple-value-bind (match groups)
                 ;; Match: type TypeName = or export type TypeName =
                 (scan-to-strings "(?:export\\s+)?type\\s+([a-zA-Z_$][a-zA-Z0-9_$]*)\\s*[=<]" line-text)
               (when match
                 (let ((type-name (aref groups 0)))
                   (push (hemis.core:make-symbol-info
                          :name type-name
                          :kind :type
                          :location (hemis.core:make-location
                                     :file file-path
                                     :range (hemis.core:make-source-range
                                             :start (hemis.core:make-source-position
                                                     :line line-number
                                                     :column 0)
                                             :end (hemis.core:make-source-position
                                                   :line line-number
                                                   :column (length line-text)))))
                         symbols)))))
    (nreverse symbols)))

(defun extract-ts-variables (content file-path)
  "Extract variable declarations from TypeScript/JavaScript content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (multiple-value-bind (match groups)
                 ;; Match: const/let/var UPPER_NAME = (constants pattern)
                 (scan-to-strings "(?:const|let|var)\\s+([A-Z_$][A-Z0-9_$]*)\\s*[=:]" line-text)
               (when match
                 (let ((var-name (aref groups 0)))
                   (push (hemis.core:make-symbol-info
                          :name var-name
                          :kind :variable
                          :location (hemis.core:make-location
                                     :file file-path
                                     :range (hemis.core:make-source-range
                                             :start (hemis.core:make-source-position
                                                     :line line-number
                                                     :column 0)
                                             :end (hemis.core:make-source-position
                                                   :line line-number
                                                   :column (length line-text)))))
                         symbols)))))
    (nreverse symbols)))

(defun extract-ts-imports (content file-path)
  "Extract import statements from TypeScript/JavaScript content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; ES6 imports: import { name } from 'module' or import name from 'module'
               (multiple-value-bind (match groups)
                   (scan-to-strings "import\\s+.*?from\\s+['\"]([^'\"]+)['\"]" line-text)
                 (when match
                   (let ((module-name (aref groups 0)))
                     (push (hemis.core:make-symbol-info
                            :name module-name
                            :kind :import
                            :location (hemis.core:make-location
                                       :file file-path
                                       :range (hemis.core:make-source-range
                                               :start (hemis.core:make-source-position
                                                       :line line-number
                                                       :column 0)
                                               :end (hemis.core:make-source-position
                                                     :line line-number
                                                     :column (length line-text)))))
                           symbols))))

               ;; CommonJS require: const name = require('module')
               (multiple-value-bind (match groups)
                   (scan-to-strings "require\\s*\\(['\"]([^'\"]+)['\"]\\)" line-text)
                 (when match
                   (let ((module-name (aref groups 0)))
                     (push (hemis.core:make-symbol-info
                            :name module-name
                            :kind :import
                            :location (hemis.core:make-location
                                       :file file-path
                                       :range (hemis.core:make-source-range
                                               :start (hemis.core:make-source-position
                                                       :line line-number
                                                       :column 0)
                                               :end (hemis.core:make-source-position
                                                     :line line-number
                                                     :column (length line-text)))))
                           symbols))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; TypeScript Parser Registration
;;; ===========================================================================

(defun register-typescript-parser (registry)
  "Register TypeScript parser with the parser registry."
  (hemis.parser:register-parser
   registry
   :typescript
   (lambda (file-path)
     (parse-typescript-file file-path))
   :priority 100))

(defun register-javascript-parser (registry)
  "Register JavaScript parser with the parser registry.
  Uses the same parser as TypeScript."
  (hemis.parser:register-parser
   registry
   :javascript
   (lambda (file-path)
     (parse-typescript-file file-path))
   :priority 100))
