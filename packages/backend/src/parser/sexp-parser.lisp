;;;; sexp-parser.lisp
;;;; S-expression-based parser for Common Lisp code
;;;;
;;;; Uses CL's built-in reader to parse Lisp code.
;;;; Simpler and faster than tree-sitter for Lisp-family languages.

(in-package :hemis.parser)

;;; ----------------------------------------------------------------------------
;;; Language Detection
;;; ----------------------------------------------------------------------------

(defun detect-language (file-path)
  "Detect programming language from file extension."
  (let ((ext (pathname-type file-path)))
    (cond
      ((member ext '("lisp" "lsp" "cl" "asd") :test #'string-equal) :lisp)
      ((member ext '("py" "pyw") :test #'string-equal) :python)
      ((member ext '("ts" "tsx") :test #'string-equal) :typescript)
      ((member ext '("js" "jsx") :test #'string-equal) :javascript)
      (t :unknown))))

(defun lisp-language-p (language)
  "Check if LANGUAGE is a Lisp dialect."
  (member language '(:lisp :common-lisp :scheme :clojure)))

(defun python-language-p (language)
  "Check if LANGUAGE is Python."
  (eq language :python))

(defun typescript-language-p (language)
  "Check if LANGUAGE is TypeScript."
  (member language '(:typescript :javascript)))

;;; ----------------------------------------------------------------------------
;;; S-Expression Parser for Common Lisp
;;; ----------------------------------------------------------------------------

(defclass sexp-parser ()
  ((language :initarg :language
             :initform :lisp
             :reader parser-language
             :documentation "Language being parsed."))
  (:documentation "Parser using Common Lisp's s-expression reader."))

(defmethod parse-file ((parser sexp-parser) file-path)
  "Parse a Lisp file and return a list of top-level forms."
  (log-info "Parsing file with sexp-parser: ~A" file-path)
  (with-open-file (stream file-path :direction :input)
    (parse-stream parser stream)))

(defmethod parse-string ((parser sexp-parser) source-string)
  "Parse a string of Lisp code and return a list of top-level forms."
  (with-input-from-string (stream source-string)
    (parse-stream parser stream)))

(defun parse-stream (parser stream)
  "Parse all forms from STREAM."
  (declare (ignore parser))
  (loop with eof = (gensym "EOF")
        for form = (read stream nil eof)
        until (eq form eof)
        collect form))

;;; ----------------------------------------------------------------------------
;;; Symbol Extraction from S-Expressions
;;; ----------------------------------------------------------------------------

(defmethod extract-symbols ((parser sexp-parser) forms file-path)
  "Extract symbols from parsed forms."
  (let ((symbols nil)
        (line 1))
    (dolist (form forms)
      (let ((extracted (extract-symbols-from-form form file-path line)))
        (when extracted
          (setf symbols (append symbols extracted))))
      (incf line))
    symbols))

(defun extract-symbols-from-form (form file-path line)
  "Extract symbols from a single form."
  (cond
    ;; (defun name (args) ...)
    ((and (listp form) (eq (first form) 'defun))
     (when (>= (length form) 2)
       (list (make-symbol-info
              :name (symbol-name (second form))
              :kind :function
              :location (make-location
                         (namestring file-path)
                         (make-source-range
                          (make-source-position line 0)
                          (make-source-position (1+ line) 0)))
              :signature (when (>= (length form) 3)
                          (format nil "~S" (third form)))))))

    ;; (defmacro name (args) ...)
    ((and (listp form) (eq (first form) 'defmacro))
     (when (>= (length form) 2)
       (list (make-symbol-info
              :name (symbol-name (second form))
              :kind :macro
              :location (make-location
                         (namestring file-path)
                         (make-source-range
                          (make-source-position line 0)
                          (make-source-position (1+ line) 0)))
              :signature (when (>= (length form) 3)
                          (format nil "~S" (third form)))))))

    ;; (defvar name ...)
    ;; (defparameter name ...)
    ((and (listp form)
          (member (first form) '(defvar defparameter defconstant)))
     (when (>= (length form) 2)
       (list (make-symbol-info
              :name (symbol-name (second form))
              :kind :variable
              :location (make-location
                         (namestring file-path)
                         (make-source-range
                          (make-source-position line 0)
                          (make-source-position (1+ line) 0)))))))

    ;; (defclass name ...)
    ;; (defstruct name ...)
    ((and (listp form)
          (member (first form) '(defclass defstruct)))
     (when (>= (length form) 2)
       (list (make-symbol-info
              :name (symbol-name (second form))
              :kind :class
              :location (make-location
                         (namestring file-path)
                         (make-source-range
                          (make-source-position line 0)
                          (make-source-position (1+ line) 0)))))))

    ;; (defmethod name ...)
    ((and (listp form) (eq (first form) 'defmethod))
     (when (>= (length form) 2)
       (list (make-symbol-info
              :name (symbol-name (second form))
              :kind :method
              :location (make-location
                         (namestring file-path)
                         (make-source-range
                          (make-source-position line 0)
                          (make-source-position (1+ line) 0)))
              :signature (when (>= (length form) 3)
                          (format nil "~S" (third form)))))))

    ;; (defpackage name ...)
    ((and (listp form) (eq (first form) 'defpackage))
     (when (>= (length form) 2)
       (list (make-symbol-info
              :name (if (symbolp (second form))
                        (symbol-name (second form))
                        (string (second form)))
              :kind :package
              :location (make-location
                         (namestring file-path)
                         (make-source-range
                          (make-source-position line 0)
                          (make-source-position (1+ line) 0)))))))

    ;; Unknown form
    (t nil)))

;;; ----------------------------------------------------------------------------
;;; Reference Extraction (Placeholder)
;;; ----------------------------------------------------------------------------

(defmethod extract-references ((parser sexp-parser) forms file-path)
  "Extract symbol references from parsed forms.
   This is a placeholder - full implementation would require more analysis."
  (declare (ignore parser forms file-path))
  (log-warn "Reference extraction not yet fully implemented for sexp-parser")
  nil)

;;; ----------------------------------------------------------------------------
;;; Parser Factory
;;; ----------------------------------------------------------------------------

(defun make-sexp-parser (&optional (language :lisp))
  "Create a new s-expression parser for LANGUAGE."
  (make-instance 'sexp-parser :language language))
