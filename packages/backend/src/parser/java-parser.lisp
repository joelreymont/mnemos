(in-package #:hemis.parser)

;;;; Java Language Parser
;;;;
;;;; Extracts symbols from Java source files:
;;;; - Classes and interfaces
;;;; - Methods and constructors
;;;; - Fields and constants
;;;; - Import statements

;;; ===========================================================================
;;; Class and Interface Extraction
;;; ===========================================================================

(defun extract-java-classes (content file-path)
  "Extract class and interface definitions from Java content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Class: public class Name or class Name
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:public\\s+|private\\s+|protected\\s+)?(?:abstract\\s+|final\\s+)?class\\s+([A-Z][a-zA-Z0-9_]*)\\s*[<{]" line-text)
                 (when match
                   (let ((class-name (aref groups 0)))
                     (push (make-symbol-info
                            :name class-name
                            :kind :class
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

               ;; Interface: public interface Name or interface Name
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:public\\s+)?interface\\s+([A-Z][a-zA-Z0-9_]*)\\s*[<{]" line-text)
                 (when match
                   (let ((interface-name (aref groups 0)))
                     (push (make-symbol-info
                            :name interface-name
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

               ;; Enum: public enum Name or enum Name
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:public\\s+)?enum\\s+([A-Z][a-zA-Z0-9_]*)\\s*\\{" line-text)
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
                           symbols))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; Method Extraction
;;; ===========================================================================

(defun extract-java-methods (content file-path)
  "Extract method definitions from Java content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Method: public Type methodName(...) or void methodName(...)
               ;; Skip lines that look like class declarations
               (unless (scan "\\b(?:class|interface|enum)\\s+" line-text)
                 (multiple-value-bind (match groups)
                     (scan-to-strings "^\\s*(?:public\\s+|private\\s+|protected\\s+)?(?:static\\s+)?(?:final\\s+)?(?:synchronized\\s+)?[a-zA-Z_<>\\[\\]]+\\s+([a-z][a-zA-Z0-9_]*)\\s*\\(" line-text)
                   (when match
                     (let ((method-name (aref groups 0)))
                       ;; Filter out common keywords that might match
                       (unless (member method-name '("if" "for" "while" "switch" "catch") :test #'string=)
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
                               symbols))))))))
    (nreverse symbols)))

;;; ===========================================================================
;;; Field Extraction
;;; ===========================================================================

(defun extract-java-fields (content file-path)
  "Extract field declarations from Java content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Static final fields (constants): public static final TYPE NAME = ...
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:public\\s+|private\\s+|protected\\s+)?static\\s+final\\s+[a-zA-Z_<>\\[\\]]+\\s+([A-Z][A-Z0-9_]*)\\s*=" line-text)
                 (when match
                   (let ((field-name (aref groups 0)))
                     (push (make-symbol-info
                            :name field-name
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

               ;; Regular fields: private Type fieldName;
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*(?:public\\s+|private\\s+|protected\\s+)?(?:static\\s+)?(?:final\\s+)?[a-zA-Z_<>\\[\\]]+\\s+([a-z][a-zA-Z0-9_]*)\\s*[;=]" line-text)
                 (when (and match
                           (not (scan "\\(" line-text))) ; Not a method call
                   (let ((field-name (aref groups 0)))
                     (push (make-symbol-info
                            :name field-name
                            :kind :field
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

(defun extract-java-imports (content file-path)
  "Extract import statements from Java content."
  (let ((symbols nil)
        (lines (split "\\n" content)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; import package.Class; or import package.*;
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*import\\s+(?:static\\s+)?([a-zA-Z_][a-zA-Z0-9_.*]*)" line-text)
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

(defun parse-java-file (file-path)
  "Parse a Java source file and extract all symbols."
  (let ((content (read-file-safely file-path)))
    (when content
      (append (extract-java-classes content file-path)
              (extract-java-methods content file-path)
              (extract-java-fields content file-path)
              (extract-java-imports content file-path)))))

;;; ===========================================================================
;;; Parser Registration
;;; ===========================================================================

(defun register-java-parser (registry)
  "Register the Java parser with the parser registry."
  (register-parser registry :java #'parse-java-file))
