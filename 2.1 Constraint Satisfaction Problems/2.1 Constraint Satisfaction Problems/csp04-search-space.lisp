;;;; 建模与搜索空间 / Search space
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp04-search-space.lisp")
;;;; (csp04:demo)
(defpackage :csp04
  (:use :cl)
  (:export :demo :counts))
(in-package :csp04)

;; 只计算候选总数，无需逐一生成。Count candidates without enumerating.
(defun counts (n)
  (check-type n (integer 1 *))
  (list (expt 2 (* n n))    ; 每格一个开关 / Binary cells
        (expt n n)          ; 每列选一行 / One queen per column
        (loop with product = 1 for i from 1 to n
              do (setf product (* product i))
              finally (return product)))) ; 行号排列 / Permutations

(defun demo ()
  (destructuring-bind (cells columns permutations) (counts 8)
    (format t "~&Cells ~d~%Columns ~d~%Permutations ~d~%"
            cells columns permutations)))
;; 排列仍需检查对角线。Diagonals still need checking.
