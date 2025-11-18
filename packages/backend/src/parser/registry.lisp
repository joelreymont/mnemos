;;;; registry.lisp
;;;; Parser registry for managing different parser implementations

(in-package :hemis.parser)

;;; ----------------------------------------------------------------------------
;;; Parser Registry
;;; ----------------------------------------------------------------------------

(defvar *parser-registry* (make-hash-table :test 'eq)
  "Registry mapping parser types to constructor functions.")

(defun register-parser (parser-type constructor-fn)
  "Register a parser type with its constructor function."
  (setf (gethash parser-type *parser-registry*) constructor-fn)
  (log-info "Registered parser: ~A" parser-type))

(defun get-parser (parser-type &optional (language :lisp))
  "Get a parser instance of the given type."
  (let ((constructor (gethash parser-type *parser-registry*)))
    (if constructor
        (funcall constructor language)
        (error "Unknown parser type: ~A" parser-type))))

(defun available-parsers ()
  "List all registered parser types."
  (loop for key being the hash-keys of *parser-registry*
        collect key))

;;; ----------------------------------------------------------------------------
;;; Initialize Built-in Parsers
;;; ----------------------------------------------------------------------------

(defun initialize-parsers ()
  "Register built-in parser implementations."
  (register-parser :sexp #'make-sexp-parser)
  (register-parser :tree-sitter #'make-tree-sitter-parser)
  (log-info "Initialized ~D parser types" (hash-table-count *parser-registry*)))

;; Auto-initialize on package load
(initialize-parsers)

;;; ----------------------------------------------------------------------------
;;; Convenience Functions
;;; ----------------------------------------------------------------------------

(defun parse-lisp-file (file-path &optional (parser-type :sexp))
  "Parse a Lisp file using the specified parser type."
  (let ((parser (get-parser parser-type :lisp)))
    (parse-file parser file-path)))

(defun extract-lisp-symbols (file-path &optional (parser-type :sexp))
  "Extract symbols from a Lisp file."
  (let* ((parser (get-parser parser-type :lisp))
         (forms (parse-file parser file-path)))
    (extract-symbols parser forms file-path)))
