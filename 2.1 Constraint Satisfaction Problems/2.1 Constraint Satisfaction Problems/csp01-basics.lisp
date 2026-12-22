;;;; 变量、值域与约束 / Variables, domains and constraints
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp01-basics.lisp")
;;;; (csp01:demo)
(defpackage :csp01
  (:use :cl)
  (:export :demo :valid-p))
(in-package :csp01)

;; A、B、C 各选一个数。Each variable must belong to the domain.
(defparameter *domain* '(1 2 3))

(defun valid-p (a b c)
  (and (every (lambda (x) (member x *domain*)) (list a b c))
       (< a b c)))

;; 即使顺序正确，4 也超出值域。4 is out of range.
(defun demo ()
  (list (valid-p 1 2 3) (valid-p 2 1 3) (valid-p 1 2 4)))
;; => (T NIL NIL)
