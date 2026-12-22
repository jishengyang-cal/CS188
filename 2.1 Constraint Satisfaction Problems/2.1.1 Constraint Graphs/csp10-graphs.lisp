;;;; 约束图与状态空间图 / Constraint graph vs state space graph
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp10-graphs.lisp")
;;;; (csp10:demo)
(defpackage :csp10
  (:use :cl)
  (:export :demo :neighbors :successors))
(in-package :csp10)

;; 只取两个相邻地区 A、B。Two adjacent regions, two colors.
(defparameter *edges* '((:a :b)))
(defparameter *colors* '(:red :blue))

;; 约束图：输入变量，返回受它约束的变量。Find adjacent variables.
(defun neighbors (variable)
  (loop for (u v) in *edges*
        when (eq variable u) collect v
        else when (eq variable v) collect u))

;; 状态空间图：输入 (A的颜色 B的颜色)，NIL 表示尚未赋值。
;; Assign one variable while respecting the edge.
(defun successors (state)
  (destructuring-bind (a b) state
    (cond ((null a) (loop for x in *colors* unless (eq x b) collect (list x b)))
          ((null b) (loop for x in *colors* unless (eq x a) collect (list a x)))
          (t nil))))

(defun demo ()
  (format t "~&Neighbors of A: ~s~%" (neighbors :a))
  (format t "From empty: ~s~%" (successors '(nil nil)))
  (format t "After A=red: ~s~%" (successors '(:red nil))))
