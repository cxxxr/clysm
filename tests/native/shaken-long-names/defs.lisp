(defpackage :a-package-with-a-rather-long-name-for-the-test (:use :cl) (:export #:a-main-function-whose-name-is-long-enough-to-be-printed-across-lines-in-its-name))
(in-package :a-package-with-a-rather-long-name-for-the-test)

(defun a-function-whose-name-is-long-enough-to-be-printed-across-lines-in-a-name (x)
  (* x 2))

(defun another-function-whose-name-is-long-enough-to-be-printed-across-lines-too (x)
  (+ x 1))

(defun a-main-function-whose-name-is-long-enough-to-be-printed-across-lines-in-its-name ()
  ;; (called through their symbols, so that their definitions are kept)
  (print (funcall 'another-function-whose-name-is-long-enough-to-be-printed-across-lines-too
                  (funcall 'a-function-whose-name-is-long-enough-to-be-printed-across-lines-in-a-name 20)))
  (terpri))
