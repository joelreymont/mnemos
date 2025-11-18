;;;; test-parser.lisp
;;;; Tests for hemis.parser

(format t "~%=== Testing Hemis Parser ===~%~%")

(require :asdf)

;;; Load packages
(format t "Loading parser package...~%")

(handler-case
    (progn
      ;; Load dependencies
      (load "src/core/package.lisp")
      (load "src/core/types.lisp")
      (load "src/core/utils.lisp")
      (load "src/core/errors.lisp")

      ;; Load parser
      (load "src/parser/package.lisp")
      (load "src/parser/sexp-parser.lisp")
      (load "src/parser/tree-sitter-stub.lisp")
      (load "src/parser/registry.lisp")

      (format t "✓ Parser package loaded~%~%"))
  (error (e)
    (format t "✗ Failed to load parser: ~A~%~%" e)
    (sb-ext:exit :code 1)))

;;; Test language detection
(format t "Testing language detection...~%")

(let ((lisp-file (make-pathname :type "lisp"))
      (py-file (make-pathname :type "py"))
      (ts-file (make-pathname :type "ts")))
  (assert (eq (hemis.parser:detect-language lisp-file) :lisp))
  (assert (eq (hemis.parser:detect-language py-file) :python))
  (assert (eq (hemis.parser:detect-language ts-file) :typescript))
  (format t "  ✓ Language detection works~%"))

;;; Test parser registry
(format t "~%Testing parser registry...~%")

(let ((parsers (hemis.parser:available-parsers)))
  (assert (member :sexp parsers))
  (assert (member :tree-sitter parsers))
  (format t "  ✓ Parser registry has ~D parsers~%" (length parsers)))

;;; Test s-expression parser
(format t "~%Testing s-expression parser...~%")

(let* ((test-code "(defun factorial (n)
  \"Calculate factorial of N.\"
  (if (<= n 1)
      1
      (* n (factorial (1- n)))))

(defvar *test-var* 42)")
       (parser (hemis.parser:get-parser :sexp))
       (forms (hemis.parser:parse-string parser test-code)))
  (assert (= (length forms) 2))
  (assert (eq (first (first forms)) 'defun))
  (assert (eq (second (first forms)) 'factorial))
  (format t "  ✓ S-expression parser works~%")
  (format t "  ✓ Parsed ~D forms~%" (length forms)))

;;; Test symbol extraction
(format t "~%Testing symbol extraction...~%")

(let* ((test-file (merge-pathnames "../../test-fixtures/simple-lisp/main.lisp"
                                   (uiop:getcwd)))
       (symbols (hemis.parser:extract-lisp-symbols test-file)))
  (format t "  ✓ Extracted ~D symbols from test file~%" (length symbols))
  (when symbols
    (format t "  First symbol: ~A (~A)~%"
            (hemis.core:symbol-info-name (first symbols))
            (hemis.core:symbol-info-kind (first symbols)))))

;;; Test parser availability
(format t "~%Testing parser availability...~%")

(assert (hemis.parser:parser-available-p :sexp))
(assert (not (hemis.parser:parser-available-p :tree-sitter)))
(format t "  ✓ :sexp parser available~%")
(format t "  ✓ :tree-sitter parser not available (as expected)~%")

;;; Summary
(format t "~%=== All Parser Tests Passed! ===~%~%")
(sb-ext:exit :code 0)
