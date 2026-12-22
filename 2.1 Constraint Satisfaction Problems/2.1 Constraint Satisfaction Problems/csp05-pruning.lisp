;;;; 部分赋值与剪枝 / Partial assignment and pruning
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp05-pruning.lisp")
;;;; (csp05:demo)
(defpackage :csp05
  (:use :cl)
  (:export :demo :solve))
(in-package :csp05)

;; A、B 一旦违反约束，直接跳过所有 C。Reject invalid prefixes early.
(defun solve (&key (trace nil))
  (let ((domain '(1 2 3)) (checks 0) (answers nil))
    (dolist (a domain)
      (dolist (b domain)
        (if (< a b)
            (dolist (c domain)
              (incf checks)
              (when (< b c) (push (list a b c) answers)))
            (when trace (format t "~&Prune (~d ~d NIL)~%" a b)))))
    ;; 只统计完整赋值。Count complete assignments only.
    (values (reverse answers) checks)))

(defun demo ()
  (multiple-value-bind (answers checks) (solve :trace t)
    (format t "~&Solutions ~a, checked ~d of 27~%" answers checks)
    answers))
