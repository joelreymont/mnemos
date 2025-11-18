;;;; Test fixture: Simple Lisp project
;;;; utils.lisp - Utility functions

(in-package #:test-project)

(defun square (x)
  "Return the square of X."
  (* x x))

(defun cube (x)
  "Return the cube of X."
  (* x x x))

(defun sum-list (lst)
  "Sum all numbers in LST."
  (reduce #'+ lst :initial-value 0))

(defun make-incrementer (n)
  "Return a function that increments its argument by N."
  (lambda (x) (+ x n)))
