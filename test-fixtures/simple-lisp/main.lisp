;;;; Test fixture: Simple Lisp project
;;;; main.lisp - Main functions

(in-package #:test-project)

(defun factorial (n)
  "Calculate factorial of N recursively."
  (if (<= n 1)
      1
      (* n (factorial (1- n)))))

(defun fibonacci (n)
  "Calculate Nth Fibonacci number."
  (cond
    ((<= n 0) 0)
    ((<= n 2) 1)
    (t (+ (fibonacci (- n 1))
          (fibonacci (- n 2))))))

(defun greet (name)
  "Greet NAME with a friendly message."
  (format nil "Hello, ~A!" name))
