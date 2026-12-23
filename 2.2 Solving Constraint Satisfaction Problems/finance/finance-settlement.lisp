;;;; LeetCode 465. 两个公开输入和回溯实现的链接见 README.md。
;;;; Based on walkccc's Python DFS for Optimal Account Balancing.
(defpackage :settle (:use :cl) (:export :minimum-transfers :check))
(in-package :settle)

(defun minimum-transfers (transactions)
  ;; 原题的账户编号从 0 到 11，净额为零的账户可直接跳过。
  ;; Accumulate net flows before searching. Only outstanding balances matter.
  (let ((net (make-array 12 :initial-element 0)))
    (loop for (payer recipient amount) in transactions do
      (decf (aref net payer) amount)
      (incf (aref net recipient) amount))
    (let ((debts (remove 0 net)))
      (labels ((visit (i)
                 ;; 每一层固定第一个尚未结清的账户，减少重复的结算顺序。
                 ;; The prefix before i has been settled. Skip any newly cleared accounts.
                 (loop while (and (< i (length debts)) (zerop (aref debts i))) do (incf i))
                 (when (= i (length debts)) (return-from visit 0))
                 (let ((amount (aref debts i)) (best most-positive-fixnum))
                   (loop for j from (1+ i) below (length debts)
                         when (minusp (* amount (aref debts j))) do
                           ;; 用一笔转账清掉 i，余额差记在 j。递归后撤销，再试另一个 j。
                           ;; Restore j after recursion so sibling branches see the original balances.
                           (incf (aref debts j) amount)
                           (setf best (min best (1+ (visit (1+ i)))))
                           (decf (aref debts j) amount))
                   best)))
        (visit 0)))))

(defun check ()
  (let ((first (minimum-transfers '((0 1 10) (2 0 5))))
        (second (minimum-transfers '((0 1 10) (1 0 1) (1 2 5) (2 0 5)))))
    (assert (= first 2))
    (assert (= second 1))
    (list first second)))
