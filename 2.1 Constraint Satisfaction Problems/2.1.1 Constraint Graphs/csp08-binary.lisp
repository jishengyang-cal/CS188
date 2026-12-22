;;;; 二元约束 / Binary constraint
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp08-binary.lisp")
;;;; (csp08:demo)
(defpackage :csp08
  (:use :cl)
  (:export :demo :different-p))
(in-package :csp08)

;; A 与 B 颜色不同。Two adjacent regions must differ.
(defun different-p (a b)
  (not (eq a b)))

(defun demo ()
  (list (different-p :red :green) (different-p :red :red)))
;; => (T NIL)
