;;;; 一元约束 / Unary constraint
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp07-unary.lisp")
;;;; (csp07:demo)
(defpackage :csp07
  (:use :cl)
  (:export :demo :allowed))
(in-package :csp07)

;; A 不能是红色。Prune red from one variable's domain.
(defun allowed (colors)
  (remove :red colors))

(defun demo ()
  (let ((colors '(:red :green :blue)))
    (format t "~&Before ~s, after ~s~%" colors (allowed colors))
    (allowed colors)))
;; REMOVE 保留原列表。The original list is unchanged.
