;;;; anagh555i/Coin_Change — best_first_search/ai_proj.py 与 A_star/Astar.cpp
(defpackage :cash-informed
  (:use :cl) (:export :solve :bounds :check))
(in-package :cash-informed)

;; 复制原题第 5 组面额和目标。余款 r 至少还要 ceiling(r/4) 枚。
;; The largest coin gives a lower bound on the number of additional coins.
(defun solve (method &optional (amount 6) (units '(1 3 4)))
  (let ((queue (list (list amount 0 nil)))
        (depth (make-hash-table))
        (largest (reduce #'max units)))
    (setf (gethash amount depth) 0)
    (labels ((priority (node)
               (destructuring-bind (r g path) node
                 (declare (ignore path))
                 (ecase method
                   (:greedy r)
                   (:a-star (+ g (ceiling r largest))))))
             (earlier (a b)
               ;; 原版 A* 在 f 相等时先取 g+r 小的节点。
               ;; Break A* ties by depth plus remaining amount.
               (if (= (priority a) (priority b))
                   (< (+ (first a) (second a)) (+ (first b) (second b)))
                   (< (priority a) (priority b)))))
      (loop while queue do
        (setf queue (stable-sort queue #'earlier))
        (destructuring-bind (r g path) (pop queue)
          (when (zerop r) (return-from solve (values g (reverse path))))
          (when (= g (gethash r depth))
            (dolist (unit units)
              (let* ((next (- r unit)) (old (gethash next depth)))
                ;; 贪心首次发现即登记，A* 允许更短的路径替换记录。
                ;; A* relaxes a previous entry only when the path gets shorter.
                (when (and (>= next 0)
                           (or (null old) (and (eq method :a-star) (< (1+ g) old))))
                  (setf (gethash next depth) (1+ g))
                  (push (list next (1+ g) (cons unit path)) queue)))))))
      -1)))

;; 用公开实现中的动态规划基准逐项核对下界。每行是 (余款 零估计 下界 真实最少枚数)。
;; Compute exact costs with the source's DP recurrence, independent of A*.
(defun bounds ()
  (let ((cost (make-array 7 :initial-element 0)))
    (loop for r from 1 to 6 do
      (setf (aref cost r)
            (1+ (loop for c in '(1 3 4) when (<= c r) minimize (aref cost (- r c))))))
    (loop for r from 0 to 6 collect (list r 0 (ceiling r 4) (aref cost r)))))

(defun check ()
  (assert (= 3 (solve :greedy)))
  (assert (= 2 (solve :a-star)))
  (assert (loop for (r zero lower actual) in (bounds)
                always (and (<= zero lower actual)
                            (loop for c in '(1 3 4) always
                                  (or (> c r) (<= lower (1+ (ceiling (- r c) 4))))))))
  (bounds))
