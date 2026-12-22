;;;; 高阶约束 / Higher-order constraint
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp09-higher-order.lisp")
;;;; (csp09:demo)
(defpackage :csp09
  (:use :cl)
  (:export :demo :sum-p))
(in-package :csp09)

;; 同时检查三个变量。Test three variables together.
(defun sum-p (a b c)
  (= (+ a b c) 10))

(defun demo ()
  (list (sum-p 2 3 5) (sum-p 1 2 3)))
;; => (T NIL)
