;;;; rahman41i/Logistics-ILP-Optimization, company_projects.dat + company_projects.mod
;;;; 原模型为整数规划。用同一组约束对比完整枚举与部分赋值剪枝。
(defpackage :capital-budget
  (:use :cl) (:export :solve :check :totals))
(in-package :capital-budget)

;; 项目编号、人手、资本、预期回报。Project ID, operators, capital, return.
(defparameter *projects*
  '((1 7 2500 6500) (2 6 1750 5500) (3 9 3000 6000) (4 5 1500 4500)
    (5 6 1450 3750) (6 4 1600 5250) (7 8 3250 7500)))

(defun totals (ids)
  (loop for id in ids for row = (assoc id *projects*)
        sum (second row) into staff sum (third row) into capital
        sum (fourth row) into gain
        finally (return (list staff capital gain))))

(defun feasible-p (ids)
  ;; 选中 2、4、6 中任意两个都允许，三个同时入选才违反约束。
  ;; At most two linked projects can be funded.
  (destructuring-bind (staff capital gain) (totals ids)
    (declare (ignore gain))
    (and (<= staff 20) (<= capital 9500)
         (<= (length (intersection ids '(2 4 6))) 2))))

(defun solve (&key (prune t))
  ;; 两种遍历都对每个项目做一次取舍。只在叶节点比较回报。
  ;; All resource demands are positive, so an over-budget prefix cannot recover.
  (let ((best nil) (value -1) (leaves 0) (feasible 0))
    (labels ((visit (remaining chosen)
               (cond ((and prune (not (feasible-p chosen))) nil)
                     ((null remaining)
                      (incf leaves)
                      (when (feasible-p chosen)
                        (incf feasible)
                        (let ((gain (third (totals chosen))))
                          (when (> gain value)
                            (setf value gain best (reverse chosen))))))
                     (t (visit (rest remaining) (cons (caar remaining) chosen))
                        (visit (rest remaining) chosen)))))
      (visit *projects* nil))
    (values best value leaves feasible)))

(defun check ()
  (dolist (prune '(nil t))
    (multiple-value-bind (ids gain leaves valid) (solve :prune prune)
      (assert (equal ids '(1 6 7)))
      (assert (equal (totals ids) '(19 7350 19250)))
      (assert (= gain 19250))
      (assert (= leaves (if prune valid 128)))
      (format t "~&prune=~A projects=~A gain=~D leaves=~D feasible=~D~%"
              prune ids gain leaves valid))))
