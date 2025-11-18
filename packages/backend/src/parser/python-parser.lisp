(in-package #:hemis.parser)

;;;; Python Language Parser
;;;;
;;;; Parses Python source code to extract symbols:
;;;; - Functions (def)
;;;; - Classes (class)
;;;; - Methods (def inside class)
;;;; - Variables (assignments at module/class level)
;;;; - Imports (import, from...import)
;;;;
;;;; This is a regex-based parser for now. For production use,
;;;; integrate with tree-sitter-python for accurate parsing.

;;; ===========================================================================
;;; Python Symbol Extraction
;;; ===========================================================================

(defun parse-python-file (file-path)
  "Parse Python file and extract symbols.
  Returns list of symbol-info structures."
  (handler-case
      (let ((content (read-file-contents file-path))
            (symbols nil))
        (when content
          ;; Extract functions
          (setf symbols (append symbols (extract-python-functions content file-path)))
          ;; Extract classes
          (setf symbols (append symbols (extract-python-classes content file-path)))
          ;; Extract module-level variables
          (setf symbols (append symbols (extract-python-variables content file-path)))
          ;; Extract imports
          (setf symbols (append symbols (extract-python-imports content file-path))))
        symbols)
    (error (e)
      (hemis.core:log-error "python-parser" "Failed to parse ~A: ~A" file-path e)
      nil)))

(defun extract-python-functions (content file-path)
  "Extract function definitions from Python content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (multiple-value-bind (match groups)
                 ;; Match: def function_name(args):
                 (scan-to-strings "^\\s*def\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*\\(" line-text)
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
                         symbols)))))
    (nreverse symbols)))

(defun extract-python-classes (content file-path)
  "Extract class definitions from Python content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (multiple-value-bind (match groups)
                 ;; Match: class ClassName: or class ClassName(Base):
                 (scan-to-strings "^\\s*class\\s+([a-zA-Z_][a-zA-Z0-9_]*)\\s*[:\\(]" line-text)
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

(defun extract-python-variables (content file-path)
  "Extract module-level variable assignments from Python content."
  (let ((symbols nil)
        (lines (split-string content #\Newline))
        (in-function nil)
        (in-class nil))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Track indentation context
               (cond
                 ;; Entering function
                 ((scan "^\\s*def\\s+" line-text)
                  (setf in-function t))
                 ;; Entering class
                 ((scan "^\\s*class\\s+" line-text)
                  (setf in-class t))
                 ;; Back to module level (no indentation)
                 ((and (or in-function in-class)
                       (scan "^\\S" line-text))
                  (setf in-function nil
                        in-class nil)))

               ;; Extract variables only at module level
               (unless (or in-function in-class)
                 (multiple-value-bind (match groups)
                     ;; Match: VAR_NAME = value (not indented)
                     (scan-to-strings "^([A-Z_][A-Z0-9_]*)\\s*=" line-text)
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
                             symbols)))))))
    (nreverse symbols)))

(defun extract-python-imports (content file-path)
  "Extract import statements from Python content."
  (let ((symbols nil)
        (lines (split-string content #\Newline)))
    (loop for line-text in lines
          for line-number from 1
          do (progn
               ;; Match: import module
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*import\\s+([a-zA-Z_][a-zA-Z0-9_.]*)" line-text)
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

               ;; Match: from module import name
               (multiple-value-bind (match groups)
                   (scan-to-strings "^\\s*from\\s+([a-zA-Z_][a-zA-Z0-9_.]*)" line-text)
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
;;; Helper Functions
;;; ===========================================================================

(defun read-file-contents (file-path)
  "Read entire file contents as a string."
  (handler-case
      (with-open-file (stream file-path :direction :input)
        (let ((contents (make-string (file-length stream))))
          (read-sequence contents stream)
          contents))
    (error (e)
      (hemis.core:log-error "python-parser" "Failed to read file ~A: ~A" file-path e)
      nil)))

;;; ===========================================================================
;;; Python Parser Registration
;;; ===========================================================================

(defun register-python-parser (registry)
  "Register Python parser with the parser registry."
  (hemis.parser:register-parser
   registry
   :python
   (lambda (file-path)
     (parse-python-file file-path))
   :priority 100))
