(in-package #:hemis.parser)

;;;; Rust Language Parser
;;;;
;;;; Extracts symbols from Rust source files:
;;;; - Functions and methods
;;;; - Structs, enums, and traits
;;;; - Implementations
;;;; - Constants and statics
;;;; - Use statements (imports)

;;; ===========================================================================
;;; Function Extraction
;;; ===========================================================================

(defun extract-rust-functions (content file-path)
  "Extract function definitions from Rust content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Function: fn name(...) { or pub fn name(...)
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:pub\\s+)?(?:async\\s+)?fn\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*[<(]" line-text)
                 (when match
                   (let ((func-name (aref groups 0)))
                     (push (make-symbol-info
                            :name func-name
                            :kind :function
                            :location (make-location
                                      :file-path file-path
                                      :range (make-source-range
                                             :start (make-source-position
                                                    :line line-number
                                                    :column 0)
                                             :end (make-source-position
                                                  :line line-number
                                                  :column (length line-text)))))
                           symbols))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; Type Extraction
;;; ===========================================================================

(defun extract-rust-types (content file-path)
  "Extract type definitions from Rust content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Struct: struct Name { or pub struct Name {
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:pub\\s+)?struct\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*[<{(]" line-text)
                 (when match
                   (let ((struct-name (aref groups 0)))
                     (push (make-symbol-info
                            :name struct-name
                            :kind :struct
                            :location (make-location
                                      :file-path file-path
                                      :range (make-source-range
                                             :start (make-source-position
                                                    :line line-number
                                                    :column 0)
                                             :end (make-source-position
                                                  :line line-number
                                                  :column (length line-text)))))
                           symbols))))

               ;; Enum: enum Name { or pub enum Name {
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:pub\\s+)?enum\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*[<{]" line-text)
                 (when match
                   (let ((enum-name (aref groups 0)))
                     (push (make-symbol-info
                            :name enum-name
                            :kind :enum
                            :location (make-location
                                      :file-path file-path
                                      :range (make-source-range
                                             :start (make-source-position
                                                    :line line-number
                                                    :column 0)
                                             :end (make-source-position
                                                  :line line-number
                                                  :column (length line-text)))))
                           symbols))))

               ;; Trait: trait Name { or pub trait Name {
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:pub\\s+)?trait\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*[<{:]" line-text)
                 (when match
                   (let ((trait-name (aref groups 0)))
                     (push (make-symbol-info
                            :name trait-name
                            :kind :trait
                            :location (make-location
                                      :file-path file-path
                                      :range (make-source-range
                                             :start (make-source-position
                                                    :line line-number
                                                    :column 0)
                                             :end (make-source-position
                                                  :line line-number
                                                  :column (length line-text)))))
                           symbols))))

               ;; Type alias: type Name = OtherType
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:pub\\s+)?type\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*[<=]" line-text)
                 (when match
                   (let ((type-name (aref groups 0)))
                     (push (make-symbol-info
                            :name type-name
                            :kind :type
                            :location (make-location
                                      :file-path file-path
                                      :range (make-source-range
                                             :start (make-source-position
                                                    :line line-number
                                                    :column 0)
                                             :end (make-source-position
                                                  :line line-number
                                                  :column (length line-text)))))
                           symbols))))

               ;; Implementation: impl Name { or impl Trait for Type {
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*impl\\s+(?:(?:<[^>]+>\\s+)?([a-zA-Z_][a-zA-Z0-9_]*)\\s+for\\s+)?([a-zA-Z_][a-zA-Z0-9_]*)\\s*[<{]" line-text)
                 (when match
                   (let ((impl-name (or (aref groups 0) (aref groups 1))))
                     (when impl-name
                       (push (make-symbol-info
                              :name impl-name
                              :kind :impl
                              :location (make-location
                                        :file-path file-path
                                        :range (make-source-range
                                               :start (make-source-position
                                                      :line line-number
                                                      :column 0)
                                               :end (make-source-position
                                                    :line line-number
                                                    :column (length line-text)))))
                             symbols)))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; Variable and Constant Extraction
;;; ===========================================================================

(defun extract-rust-variables (content file-path)
  "Extract variable and constant declarations from Rust content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; const NAME: Type = value
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:pub\\s+)?const\\s+([A-Z][A-Z0-9_]*)\\s*:" line-text)
                 (when match
                   (let ((const-name (aref groups 0)))
                     (push (make-symbol-info
                            :name const-name
                            :kind :constant
                            :location (make-location
                                      :file-path file-path
                                      :range (make-source-range
                                             :start (make-source-position
                                                    :line line-number
                                                    :column 0)
                                             :end (make-source-position
                                                  :line line-number
                                                  :column (length line-text)))))
                           symbols))))

               ;; static NAME: Type = value
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:pub\\s+)?static\\s+(?:mut\\s+)?([A-Z][A-Z0-9_]*)\\s*:" line-text)
                 (when match
                   (let ((static-name (aref groups 0)))
                     (push (make-symbol-info
                            :name static-name
                            :kind :variable
                            :location (make-location
                                      :file-path file-path
                                      :range (make-source-range
                                             :start (make-source-position
                                                    :line line-number
                                                    :column 0)
                                             :end (make-source-position
                                                  :line line-number
                                                  :column (length line-text)))))
                           symbols))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; Import Extraction
;;; ===========================================================================

(defun extract-rust-imports (content file-path)
  "Extract use statements from Rust content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; use path::to::module;
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:pub\\s+)?use\\s+([a-zA-Z_][a-zA-Z0-9_:]*)" line-text)
                 (when match
                   (let ((import-path (aref groups 0)))
                     (push (make-symbol-info
                            :name import-path
                            :kind :import
                            :location (make-location
                                      :file-path file-path
                                      :range (make-source-range
                                             :start (make-source-position
                                                    :line line-number
                                                    :column 0)
                                             :end (make-source-position
                                                  :line line-number
                                                  :column (length line-text)))))
                           symbols))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; Main Parse Function
;;; ===========================================================================

(defun parse-rust-file (file-path)
  "Parse a Rust source file and extract all symbols."
  (let ((content (read-file-safely file-path)))
    (when content
      (append (extract-rust-functions content file-path)
              (extract-rust-types content file-path)
              (extract-rust-variables content file-path)
              (extract-rust-imports content file-path)))))

;;; ===========================================================================
;;; Parser Registration
;;; ===========================================================================

(defun register-rust-parser (registry)
  "Register the Rust parser with the parser registry."
  (register-parser registry :rust #'parse-rust-file))
