;;;; test-enhanced-indexing.lisp
;;;; Test parser integration with indexing system

(format t "~%=== Testing Enhanced Indexing ===~%~%")

(require :asdf)

;;; Load all packages
(format t "Loading packages...~%")

(handler-case
    (progn
      ;; Core
      (load "src/core/package.lisp")
      (load "src/core/types.lisp")
      (load "src/core/utils.lisp")
      (load "src/core/errors.lisp")

      ;; Parser
      (load "src/parser/package.lisp")
      (load "src/parser/sexp-parser.lisp")
      (load "src/parser/tree-sitter-stub.lisp")
      (load "src/parser/registry.lisp")

      ;; Index
      (load "src/index/package.lisp")
      (load "src/index/scanner.lisp")
      (load "src/index/symbol-graph.lisp")
      (load "src/index/notes.lisp")
      (load "src/index/project.lisp")

      (format t "✓ All packages loaded~%~%"))
  (error (e)
    (format t "✗ Failed to load packages: ~A~%~%" e)
    (sb-ext:exit :code 1)))

;;; Test 1: Symbol extraction from file
(format t "Test 1: Symbol extraction from file...~%")

(let* ((test-file (merge-pathnames "../../test-fixtures/simple-lisp/main.lisp"
                                   (uiop:getcwd)))
       (symbols (hemis.index:extract-symbols-from-file test-file)))
  (assert symbols)
  (assert (> (length symbols) 0))
  (format t "  ✓ Extracted ~D symbols from test file~%" (length symbols))
  (dolist (sym symbols)
    (format t "    - ~A (~A)~%"
            (hemis.core:symbol-info-name sym)
            (hemis.core:symbol-info-kind sym))))

;;; Test 2: Project indexing with symbol extraction
(format t "~%Test 2: Project indexing with symbol extraction...~%")

(let* ((test-project-path (merge-pathnames "../../test-fixtures/simple-lisp/"
                                           (uiop:getcwd)))
       (project (hemis.index:create-project "Test Project" test-project-path)))

  (format t "  Created project: ~A~%" (slot-value project 'hemis.core::name))

  ;; Index the project
  (hemis.index:index-project project)

  (let ((indexed-files (slot-value project 'hemis.core::indexed-files)))
    (assert (> (length indexed-files) 0))
    (format t "  ✓ Indexed ~D files~%" (length indexed-files)))

  ;; Check symbol graph
  (let ((all-syms (hemis.index:all-symbols)))
    (assert (> (length all-syms) 0))
    (format t "  ✓ Symbol graph has ~D symbols~%" (length all-syms))

    ;; Check for specific symbols
    (let ((factorial-sym (hemis.index:lookup-symbol "FACTORIAL")))
      (assert factorial-sym)
      (format t "  ✓ Found FACTORIAL symbol (~A)~%"
              (hemis.core:symbol-info-kind factorial-sym)))))

;;; Test 3: Symbol lookup
(format t "~%Test 3: Symbol lookup...~%")

(let ((factorial (hemis.index:lookup-symbol "FACTORIAL"))
      (fibonacci (hemis.index:lookup-symbol "FIBONACCI"))
      (greet (hemis.index:lookup-symbol "GREET")))
  (assert factorial)
  (assert fibonacci)
  (assert greet)
  (format t "  ✓ Found all expected symbols~%")

  ;; Check symbol types
  (assert (eq (hemis.core:symbol-info-kind factorial) :function))
  (assert (eq (hemis.core:symbol-info-kind fibonacci) :function))
  (format t "  ✓ All symbols have correct types~%"))

;;; Test 4: Symbols by kind
(format t "~%Test 4: Symbols by kind...~%")

(let ((functions (hemis.index:symbols-by-kind :function)))
  (assert (>= (length functions) 3))
  (format t "  ✓ Found ~D function symbols~%" (length functions)))

;;; Test 5: File scanner integration
(format t "~%Test 5: File scanner integration...~%")

(let* ((test-dir (merge-pathnames "../../test-fixtures/simple-lisp/" (uiop:getcwd)))
       (files (hemis.index:scan-directory test-dir)))
  (assert (>= (length files) 3))
  (format t "  ✓ Scanned directory, found ~D indexable files~%" (length files))

  (dolist (file files)
    (let ((should-index (hemis.index:should-index-file-p file)))
      (assert should-index)
      (format t "    - ~A~%" (file-namestring file)))))

;;; Summary
(format t "~%=== All Enhanced Indexing Tests Passed! ===~%~%")
(sb-ext:exit :code 0)
