;;;; informed-search.lisp — Common Lisp / SBCL
;;;; 在 REPL 中逐行输入 / Try in the REPL
;;;; (load "informed-search.lisp")
;;;; (demo)
(in-package :cl-user)

;;; 1.4.1 启发式函数 / Heuristics
;;; 每步只能横走或竖走一格，忽略墙壁。Ignore walls, move one square at a time.
(defun manhattan (x1 y1 x2 y2)
  (+ (abs (- x1 x2)) (abs (- y1 y2))))
;; (manhattan 2 3 7 6) => 8

;;; 每行开头是当前位置，后面是 (目的地 单步成本)。
;;; Each row lists a state followed by (destination cost) pairs.
(defparameter *lesson-map*
  '((s (a 1) (b 2) (c 5))
    (a (g 9))
    (b (g 2))
    (c (g 1))
    (g)))

;;; 从各位置到 G 的估计剩余成本。Estimated remaining cost to G.
;;; A 实际还要 9，估计为 6。At A the estimate is 6, the true cost is 9.
(defparameter *lesson-h* '((s 3) (a 6) (b 2) (c 1) (g 0)))

;;; 1.4.2–3 三种排序规则 / Three priority rules
;;; g 是已经花掉的成本，h 是预计还要花的成本。Lower priority score goes first.
(defun score (method g h)
  (ecase method
    (:ucs    g)
    (:greedy h)
    (:a-star (+ g h))))

;;; (score :a-star 2 2) => 4
;;; (second (assoc 'a *lesson-h*)) => 6

;;; 搜索从 S 到 G 的路径。Search from S to G.
;;; 候选项的格式是 (位置 累计成本 路径)。Entry = (state g path).
(defun walk-map (method &key (graph *lesson-map*) (estimates *lesson-h*)
                             (reopen t))
  (let ((frontier (list (list 's 0 '(s))))
        (reached (make-hash-table)))
    ;; 局部函数。Local helpers.
    (flet ((h (state) (second (assoc state estimates)))
           (edges (state) (rest (assoc state graph))))
      (loop while frontier do
        ;; 1. 按分数从小到大排列，平分时先加入的排前面。
        ;; Sort the small queue, keeping insertion order on ties.
        (setf frontier
              (stable-sort frontier #'<
                :key (lambda (entry)
                       (score method (second entry) (h (first entry))))))
        ;; 2. 取出最优先的候选项。Pop the first entry.
        (destructuring-bind (state g path) (pop frontier)
          (let ((old (gethash state reached)))
            ;; 3. 首次到达，或发现更便宜的路径。Reopen on improvement.
            (when (or (null old) (and reopen (< g old)))
              (setf (gethash state reached) g)
              (format t "~&~a  g=~d  h=~d  score=~d~%"
                      state g (h state) (score method g (h state)))
              ;; 4. 取出目标时，返回路径和成本。Return path and cost.
              (when (eq state 'g)
                (format t "Path ~a   Cost ~d~%" path g)
                (return (values path g)))
              ;; 5. 生成下一步。只把边的成本加到 g 上。
              ;; Extend each path. Never include h in the new g.
              (dolist (edge (edges state))
                (destructuring-bind (next cost) edge
                  (let ((child (list next (+ g cost) (append path (list next)))))
                    (setf frontier (append frontier (list child)))))))))))))

;;; 1.4.4 可采纳性 / Admissibility
;;; 小地图可以手算每个点的真实最低剩余成本。Exact costs for this tiny map.
(defparameter *true-costs* '((s 4) (a 9) (b 2) (c 1) (g 0)))
(defun admissible-p (estimates)
  (loop for (state actual) in *true-costs*
        always (<= 0 (second (assoc state estimates)) actual)))

;;; 把 B 的剩余成本从 2 高估为 8。Overestimate B, so A* misses the best path.
(defparameter *bad-h* '((s 3) (a 6) (b 8) (c 1) (g 0)))
;; (admissible-p *lesson-h*) => T
;; (admissible-p *bad-h*)    => NIL
;; (walk-map :a-star :estimates *bad-h*) => (S C G), 6

;;; 课文的第二个小例子。A cheaper route reaches C after it was expanded.
;;; 经 B 到 C 花 3，经 A 到 C 只花 2。重新展开 C 才能把改进传给 G。
(defun reopen-demo (allow)
  (walk-map :a-star :reopen allow
            :graph '((s (a 1) (b 1)) (a (c 1)) (b (c 2)) (c (g 3)) (g))
            :estimates '((s 0) (a 4) (b 0) (c 0) (g 0))))
;; (reopen-demo nil) => (S B C G), 6
;; (reopen-demo t)   => (S A C G), 5

;;; 1.4.5 支配性 / Dominance
;;; 两个可采纳估计逐点取最大值。Take the larger lower bound at each state.
(defparameter *zero-h* '((s 0) (a 0) (b 0) (c 0) (g 0)))
(defun max-h (table1 table2)
  (loop for (state h1) in table1
        collect (list state (max h1 (second (assoc state table2))))))
;; (max-h *lesson-h* *zero-h*) => ((S 3) (A 6) (B 2) (C 1) (G 0))
;; (walk-map :a-star :estimates *zero-h*) 与 UCS 顺序相同 / Same order as UCS.

(defun demo ()
  (format t "~&Manhattan = ~d~%" (manhattan 2 3 7 6))
  (dolist (method '(:ucs :greedy :a-star))
    (format t "~%--- ~a ---~%" method)
    (walk-map method))
  (values))
