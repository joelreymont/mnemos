#!/usr/bin/env sbcl --script

(require :asdf)

(format t "Loading Quicklisp...~%")
(load "~/quicklisp/setup.lisp")

(format t "Loading dependencies...~%")
(ql:quickload '(:cl-sqlite :jonathan :local-time :alexandria :trivial-types :cl-ppcre :fiveam) :silent t)

(format t "Loading system...~%")
(asdf:load-system :hemis-v2 :force t)
(asdf:load-system :hemis-v2/tests :force t)

(format t "~%Running tests...~%~%")
(hemis-v2/tests:run-all-tests)
