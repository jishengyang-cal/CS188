;;;; 穷举法 / Brute force
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp02-brute-force.lisp")
;;;; (csp02:demo)
(defpackage :csp02
  (:use :cl)
  (:export :demo :solve))
(in-package :csp02)

;; 三层循环生成所有完整赋值。Test all 3 x 3 x 3 assignments.
(defun solve (&optional (domain '(1 2 3)))
  (let ((answers nil) (checks 0))
    (dolist (a domain)
      (dolist (b domain)
        (dolist (c domain)
          (incf checks)
          (when (< a b c) (push (list a b c) answers)))))
    ;; 返回解列表与检查次数。Return solutions and count.
    (values (reverse answers) checks)))

(defun demo ()
  (multiple-value-bind (answers checks) (solve)
    (format t "~&Solutions ~a, checked ~d~%" answers checks)
    answers))
;; => ((1 2 3)), checked 27
