(defpackage :inner
  (:use :cl)
  (:export #:with-thing #:measure))
(in-package :inner)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro with-thing ((name) &body body)
    `(let ((,name 1)) ,@body)))

(defun measure (thing) thing)

(defun helper () "Same name as a function in OUTER, but not the same function.")
