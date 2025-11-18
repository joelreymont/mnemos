(in-package #:hemis.parser)

;;;; Go Language Parser
;;;;
;;;; Extracts symbols from Go source files:
;;;; - Functions and methods
;;;; - Types (structs, interfaces)
;;;; - Constants and variables
;;;; - Imports

;;; ===========================================================================
;;; Function Extraction
;;; ===========================================================================

(defun extract-go-functions (content file-path)
  "Extract function definitions from Go content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Regular function: func name(...) { or func name(...) type {
               (multiple-value-bind (match groups)
                   (scan-to-strings "^func\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*\\(" line-text)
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
                           symbols))))

               ;; Method: func (receiver Type) name(...) {
               (multiple-value-bind (match groups)
                   (scan-to-strings "^func\\s+\\([^)]+\\)\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*\\(" line-text)
                 (when match
                   (let ((method-name (aref groups 0)))
                     (push (make-symbol-info
                            :name method-name
                            :kind :method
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

(defun extract-go-types (content file-path)
  "Extract type definitions from Go content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Struct: type Name struct {
               (multiple-value-bind (match groups)
                   (scan-to-strings "^type\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s+struct\\s*\\{" line-text)
                 (when match
                   (let ((type-name (aref groups 0)))
                     (push (make-symbol-info
                            :name type-name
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

               ;; Interface: type Name interface {
               (multiple-value-bind (match groups)
                   (scan-to-strings "^type\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s+interface\\s*\\{" line-text)
                 (when match
                   (let ((type-name (aref groups 0)))
                     (push (make-symbol-info
                            :name type-name
                            :kind :interface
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

               ;; Type alias: type Name = OtherType or type Name OtherType
               (multiple-value-bind (match groups)
                   (scan-to-strings "^type\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s+(?:=\\s*)?[a-zA-Z_]" line-text)
                 (when (and match
                           (not (scan "struct\\s*\\{" line-text))
                           (not (scan "interface\\s*\\{" line-text)))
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
                           symbols))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; Variable and Constant Extraction
;;; ===========================================================================

(defun extract-go-variables (content file-path)
  "Extract variable and constant declarations from Go content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; const NAME = value or const NAME Type = value
               (multiple-value-bind (match groups)
                   (scan-to-strings "^const\\s+([A-Z][a-zA-Z0-9_]*)\\s+(?:[a-zA-Z_][a-zA-Z0-9_]*\\s+)?=" line-text)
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

               ;; var NAME = value or var NAME Type = value
               (multiple-value-bind (match groups)
                   (scan-to-strings "^var\\s+([A-Z][a-zA-Z0-9_]*)\\s+(?:[a-zA-Z_][a-zA-Z0-9_]*\\s+)?=" line-text)
                 (when match
                   (let ((var-name (aref groups 0)))
                     (push (make-symbol-info
                            :name var-name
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

(defun extract-go-imports (content file-path)
  "Extract import statements from Go content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Single import: import "package/path"
               (multiple-value-bind (match groups)
                   (scan-to-strings "^import\\s+\"([^\"]+)\"" line-text)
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
                           symbols))))

               ;; Aliased import: import name "package/path"
               (multiple-value-bind (match groups)
                   (scan-to-strings "^import\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s+\"([^\"]+)\"" line-text)
                 (when match
                   (let ((import-path (aref groups 1)))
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
                           symbols))))

               ;; Import within block: "package/path"
               (when (scan "^\\s+\"[^\"]+\"" line-text)
                 (multiple-value-bind (match groups)
                     (scan-to-strings "^\\s+\"([^\"]+)\"" line-text)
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
                             symbols)))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; Main Parse Function
;;; ===========================================================================

(defun parse-go-file (file-path)
  "Parse a Go source file and extract all symbols."
  (let ((content (read-file-safely file-path)))
    (when content
      (append (extract-go-functions content file-path)
              (extract-go-types content file-path)
              (extract-go-variables content file-path)
              (extract-go-imports content file-path)))))

;;; ===========================================================================
;;; Parser Registration
;;; ===========================================================================

(defun register-go-parser (registry)
  "Register the Go parser with the parser registry."
  (register-parser registry :go #'parse-go-file))
