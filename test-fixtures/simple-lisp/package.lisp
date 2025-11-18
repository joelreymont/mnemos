;;;; Test fixture: Simple Lisp project
;;;; package.lisp - Package definition

(defpackage #:test-project
  (:use #:cl)
  (:export #:factorial
           #:fibonacci
           #:greet))

(in-package #:test-project)
