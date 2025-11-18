;;;; Hemis Project Statistics Tests

(require :asdf)

;; Load Quicklisp if available
(let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp"
                                       (user-homedir-pathname))))
  (when (probe-file quicklisp-init)
    (load quicklisp-init)))

(push (truename "packages/backend/") asdf:*central-registry*)

;; Try to load hemis system
(handler-case
    (asdf:load-system :hemis :verbose nil)
  (error (e)
    (format t "~%WARNING: Could not load full hemis system: ~A~%" e)
    (format t "Attempting to load minimal components...~%")
    ;; Try to at least load CL-PPCRE which we need
    (handler-case
        (progn
          (ql:quickload :cl-ppcre :silent t)
          (load "packages/backend/src/core/package.lisp")
          (load "packages/backend/src/core/utils.lisp")
          (load "packages/backend/src/stats/package.lisp")
          (load "packages/backend/src/stats/project-stats.lisp"))
      (error (e2)
        (format t "~%ERROR: Could not load even minimal components: ~A~%" e2)
        (sb-ext:exit :code 1)))))

(defpackage #:hemis-stats-tests
  (:use #:cl #:hemis.core #:hemis.stats))

(in-package #:hemis-stats-tests)

;;; Test framework
(defvar *tests-passed* 0)
(defvar *tests-failed* 0)

(defmacro deftest (name &body body)
  `(progn
     (format t "~%  Testing ~A...~%" ',name)
     (handler-case
         (progn
           ,@body
           (format t "    ✓ Passed~%")
           (incf *tests-passed*))
       (error (e)
         (format t "    ✗ Failed: ~A~%" e)
         (incf *tests-failed*)))))

(defun run-all-tests ()
  (setf *tests-passed* 0)
  (setf *tests-failed* 0)

  (format t "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")
  (format t "~%Hemis Project Statistics Tests")
  (format t "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")

  ;; Language detection tests
  (format t "~%~%Language Detection:~%")
  (deftest language-from-extension-lisp
    (let ((lang (get-language-from-extension #p"test.lisp")))
      (assert (eq lang :lisp) () "Should detect Lisp")))

  (deftest language-from-extension-python
    (let ((lang (get-language-from-extension #p"test.py")))
      (assert (eq lang :python) () "Should detect Python")))

  (deftest language-from-extension-typescript
    (let ((lang (get-language-from-extension #p"test.ts")))
      (assert (eq lang :typescript) () "Should detect TypeScript")))

  (deftest language-from-extension-javascript
    (let ((lang (get-language-from-extension #p"test.js")))
      (assert (eq lang :javascript) () "Should detect JavaScript")))

  (deftest source-file-detection
    (assert (is-source-file-p #p"test.lisp") () "Should recognize Lisp as source")
    (assert (is-source-file-p #p"test.py") () "Should recognize Python as source")
    (assert (not (is-source-file-p #p"test.txt")) () "Should not recognize txt as source"))

  (deftest excluded-directories
    (assert (is-excluded-directory-p "node_modules") () "Should exclude node_modules")
    (assert (is-excluded-directory-p ".git") () "Should exclude .git")
    (assert (not (is-excluded-directory-p "src")) () "Should not exclude src"))

  ;; Line counting tests
  (format t "~%Line Analysis:~%")
  (deftest blank-line-detection
    (assert (is-blank-line-p "") () "Empty string is blank")
    (assert (is-blank-line-p "   ") () "Whitespace is blank")
    (assert (not (is-blank-line-p "code")) () "Code is not blank"))

  (deftest comment-detection-lisp
    (assert (is-comment-line-p "; comment" :lisp) () "Lisp semicolon comment")
    (assert (is-comment-line-p "  ;; comment" :lisp) () "Lisp double-semicolon comment")
    (assert (not (is-comment-line-p "(defun foo ())" :lisp)) () "Lisp code is not comment"))

  (deftest comment-detection-python
    (assert (is-comment-line-p "# comment" :python) () "Python hash comment")
    (assert (is-comment-line-p "  # comment" :python) () "Indented Python comment")
    (assert (not (is-comment-line-p "def foo():" :python)) () "Python code is not comment"))

  (deftest comment-detection-javascript
    (assert (is-comment-line-p "// comment" :javascript) () "JS line comment")
    (assert (is-comment-line-p "/* comment" :javascript) () "JS block comment")
    (assert (not (is-comment-line-p "const x = 1;" :javascript)) () "JS code is not comment"))

  ;; File analysis tests
  (format t "~%File Analysis:~%")
  (deftest analyze-existing-file
    (let* ((test-file "packages/backend/src/stats/package.lisp")
           (stats (analyze-file test-file)))
      (assert (file-stats-p stats) () "Should create file-stats")
      (assert (> (file-stats-lines stats) 0) () "Should count lines")
      (assert (eq (file-stats-language stats) :lisp) () "Should detect Lisp")))

  ;; Symbol counting tests
  (format t "~%Symbol Counting:~%")
  (deftest total-symbol-count-function
    (let ((alist '((:function . 5) (:class . 3) (:macro . 2))))
      (assert (= (total-symbol-count alist) 10) () "Should sum all symbols")))

  (deftest total-symbol-count-empty
    (let ((alist nil))
      (assert (= (total-symbol-count alist) 0) () "Should handle empty list")))

  ;; Data structure tests
  (format t "~%Data Structures:~%")
  (deftest create-file-stats
    (let ((stats (make-file-stats
                  :path "test.lisp"
                  :language :lisp
                  :lines 100
                  :code-lines 80
                  :comment-lines 15
                  :blank-lines 5)))
      (assert (file-stats-p stats) () "Should create file-stats")
      (assert (string= (file-stats-path stats) "test.lisp") () "Path should match")
      (assert (eq (file-stats-language stats) :lisp) () "Language should match")
      (assert (= (file-stats-lines stats) 100) () "Lines should match")))

  (deftest create-language-stats
    (let ((stats (make-language-stats
                  :name :python
                  :files 10
                  :lines 5000
                  :symbols 250)))
      (assert (language-stats-p stats) () "Should create language-stats")
      (assert (eq (language-stats-name stats) :python) () "Name should match")
      (assert (= (language-stats-files stats) 10) () "Files should match")))

  (deftest create-project-stats
    (let ((stats (make-project-stats
                  :root-path "/tmp/test"
                  :total-files 50
                  :total-lines 10000
                  :total-symbols 500)))
      (assert (project-stats-p stats) () "Should create project-stats")
      (assert (= (project-stats-total-files stats) 50) () "Files should match")))

  ;; Project analysis test (on the Hemis project itself)
  (format t "~%Project Analysis:~%")
  (deftest analyze-hemis-project
    (let ((stats (analyze-project "packages/backend")))
      (assert (project-stats-p stats) () "Should create project stats")
      (assert (> (project-stats-total-files stats) 0) () "Should find files")
      (assert (> (project-stats-total-lines stats) 0) () "Should count lines")
      (format t "~%    Found ~D files, ~D lines, ~D symbols~%"
              (project-stats-total-files stats)
              (project-stats-total-lines stats)
              (project-stats-total-symbols stats))))

  ;; Aggregation tests
  (format t "~%Aggregation:~%")
  (deftest aggregate-by-language-test
    (let* ((file-stats (list
                        (make-file-stats :path "a.lisp" :language :lisp
                                        :lines 100 :code-lines 80
                                        :symbols '((:function . 5)))
                        (make-file-stats :path "b.lisp" :language :lisp
                                        :lines 200 :code-lines 150
                                        :symbols '((:function . 10)))
                        (make-file-stats :path "c.py" :language :python
                                        :lines 150 :code-lines 120
                                        :symbols '((:function . 8)))))
           (lang-stats (aggregate-by-language file-stats)))
      (assert (= (length lang-stats) 2) () "Should have 2 languages")
      (let ((lisp-stats (find :lisp lang-stats :key #'language-stats-name)))
        (assert lisp-stats () "Should have Lisp stats")
        (assert (= (language-stats-files lisp-stats) 2) () "Should count 2 Lisp files")
        (assert (= (language-stats-lines lisp-stats) 300) () "Should sum Lisp lines")
        (assert (= (language-stats-symbols lisp-stats) 15) () "Should sum Lisp symbols"))))

  ;; Reporting tests
  (format t "~%Reporting:~%")
  (deftest format-stats-report-test
    (let ((stats (make-project-stats
                  :root-path "/test/project"
                  :total-files 10
                  :total-lines 1000
                  :total-symbols 50
                  :language-breakdown (list
                                      (make-language-stats
                                       :name :lisp
                                       :files 5
                                       :lines 600
                                       :symbols 30))
                  :complexity-metrics '((:average-file-size . 100.0)
                                       (:average-symbols-per-file . 5.0)))))
      (with-output-to-string (stream)
        (format-stats-report stats stream)
        ;; Just make sure it doesn't error
        t)))

  (deftest print-stats-summary-test
    (let ((stats (make-project-stats
                  :root-path "/test/project"
                  :total-files 10
                  :total-lines 1000
                  :total-symbols 50)))
      (with-output-to-string (*standard-output*)
        (print-stats-summary stats)
        ;; Just make sure it doesn't error
        t)))

  ;; Summary
  (format t "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")
  (format t "~%Test Results:")
  (format t "~%  Passed: ~D" *tests-passed*)
  (format t "~%  Failed: ~D" *tests-failed*)
  (format t "~%  Total:  ~D" (+ *tests-passed* *tests-failed*))
  (format t "~%━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━~%")

  (when (zerop *tests-failed*)
    (format t "~%✓ All statistics tests passed!~%")
    (format t "~%Generating full project report...~%")
    (generate-project-report "packages/backend"))

  (if (zerop *tests-failed*)
      (progn
        (format t "~%~%")
        (sb-ext:exit :code 0))
      (progn
        (format t "~%✗ Some tests failed!~%~%")
        (sb-ext:exit :code 1))))

;; Run tests
(run-all-tests)
