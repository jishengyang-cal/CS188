;;;; 来源与原始测试见 README.md。金额和硬币数分别作为状态和路径成本。
;;;; Source: anagh555i/Coin_Change, EdgeTestCases.txt, cases 3 and 5.
(defpackage :cash-search
  (:use :cl) (:export :coins :deepen :exchange :check))
(in-package :cash-search)

;; 搜索节点存剩余金额和倒序硬币列表。DFS 遍历整棵树，保留最少枚数。
;; DFS checks every feasible sequence. BFS marks a remainder when it enters the queue.
(defun coins (method &optional (amount 6) (units '(1 3 4)))
  (check-type amount (integer 0 *))
  (assert (every #'plusp units))
  (let ((pending (list (list amount nil)))
        (seen (make-hash-table))
        (best nil))
    (setf (gethash amount seen) t)
    (loop while pending do
      (destructuring-bind (left path) (pop pending)
        (if (zerop left)
            (when (or (null best) (< (length path) (length best)))
              (setf best (reverse path))
              (when (eq method :bfs) (return)))
            (dolist (coin units)
              (let ((next (- left coin)))
                (when (>= next 0)
                  (let ((entry (list next (cons coin path))))
                    (ecase method
                      (:dfs (push entry pending))
                      (:bfs (unless (gethash next seen)
                              (setf (gethash next seen) t
                                    pending (nconc pending (list entry)))))))))))))
    (values (if (and (plusp amount) (null best)) -1 (length best)) best)))

;; idfs.cpp 的深度限制等于最多能用的枚数。Increase the coin limit one at a time.
(defun deepen (&optional (amount 6) (units '(1 3 4)))
  (check-type amount (integer 0 *))
  (let ((positive (remove-if-not #'plusp units)))
    (labels ((reachable (left limit)
               (or (zerop left)
                   (and (plusp limit)
                        (loop for coin in positive
                              thereis (and (<= coin left)
                                           (reachable (- left coin) (1- limit))))))))
      (cond ((zerop amount) 0)
            ((null positive) -1)
            (t (loop for limit from 0 to (floor amount (reduce #'min positive))
                     when (reachable amount limit) return limit
                     finally (return -1)))))))

;; 公开程序 main.py 的完整有向汇率表。这里只重放源程序的静态报价。
;; Directed rates from intelligent-currency-agent, not a live feed.
(defparameter *rates*
  '((:pkr (:usd .0036d0) (:aed .013d0) (:sar .013d0) (:cny .026d0))
    (:usd (:pkr 278.5d0) (:eur .92d0) (:gbp .79d0) (:aed 3.67d0)
          (:jpy 149.5d0) (:cny 7.24d0) (:sar 3.75d0) (:cad 1.36d0))
    (:eur (:usd 1.09d0) (:gbp .86d0) (:pkr 303.8d0) (:jpy 162.5d0)
          (:cad 1.48d0) (:aed 3.99d0) (:cny 7.88d0))
    (:gbp (:usd 1.27d0) (:eur 1.16d0) (:pkr 353.2d0) (:jpy 189.3d0)
          (:aed 4.65d0) (:cad 1.73d0))
    (:aed (:usd .272d0) (:pkr 75.9d0) (:eur .251d0) (:sar 1.02d0)
          (:cny 1.97d0) (:gbp .215d0))
    (:jpy (:usd .0067d0) (:eur .0062d0) (:gbp .0053d0) (:cny .048d0))
    (:cny (:usd .138d0) (:eur .127d0) (:pkr 38.5d0) (:jpy 20.7d0) (:aed .508d0))
    (:sar (:usd .267d0) (:pkr 74.3d0) (:aed .98d0) (:eur .245d0))
    (:cad (:usd .735d0) (:eur .676d0) (:gbp .578d0) (:jpy 109.8d0))))

;; UCS 按累计 -log(rate) 排队。可能有负边，不能据此断言首次出队即最优。
;; Reproduce the source's visited-on-pop rule, including its negative-edge limitation.
(defun exchange (&optional (start :pkr) (goal :usd) (amount 1000))
  (let ((queue (list (list 0d0 (list start) amount)))
        (closed (make-hash-table)))
    (loop while queue do
      (setf queue (stable-sort queue #'< :key #'first))
      (destructuring-bind (cost path balance) (pop queue)
        (let ((here (first path)))
          (unless (gethash here closed)
            (setf (gethash here closed) t)
            (when (eq here goal) (return (values (reverse path) balance)))
            (loop for (next rate) in (rest (assoc here *rates*))
                  unless (gethash next closed)
                    do (push (list (- cost (log rate)) (cons next path)
                                   (* balance rate)) queue))))))))

(defun check ()
  (dolist (method '(:dfs :bfs))
    (assert (= 2 (coins method)))
    (assert (= -1 (coins method 7 '(5 10)))))
  (assert (= 2 (deepen)))
  (assert (= -1 (deepen 7 '(5 10))))
  (multiple-value-bind (path amount) (exchange)
    (assert (equal path '(:pkr :cny :jpy :usd)))
    (assert (< (abs (- amount 3.60594d0)) 1d-12))
    (list path amount)))
