;;;; CS188 3.2 — Minimax, Alpha-Beta, depth limits (Common Lisp / SBCL)
;;;;
;;;; 如果已经打开 rlwrap sbcl，在 * 提示符下逐行输入：
;;;;   (load "minimax.lisp")
;;;;   (mm:demo)
;;;;
;;;; Adapted from the adversarial search algorithms in AIMA Python:
;;;; https://github.com/aimacode/aima-python/blob/98a0908fc574e3ecdc8760fedbc1807135976ad8/aima/games.py
;;;; 教材与本地实验的对应关系见 minimax.md。

(defpackage :cs188-minimax
  (:nicknames :mm)
  (:use :cl)
  (:export :*choice-tree* :*pruning-tree* :*ordered-tree*
           :tree-value :make-game :solve :solve-tree
           :material-score :take-away :demo))
(in-package :cs188-minimax)

;;; 1. 手算树。数字是叶子分数，内部节点是 (行动方 (动作 子树) ...)。
;;; 所有分数都从 MAX 看。关键字符号只是名字，不会自动执行。
(defparameter *choice-tree*
  '(:max (:left  (:min (:a -8)  (:b -5)))
         (:right (:min (:a -10) (:b 8)))))

(defparameter *pruning-tree*
  '(:max (:left   (:min (:a 3)  (:b 12) (:c 8)))
         (:middle (:min (:a 2)  (:b 4)  (:c 6)))
         (:right  (:min (:a 14) (:b 5)  (:c 2)))))

;; 仅调整右支的访问顺序。动作 :C 仍然对应 2。
(defparameter *ordered-tree*
  '(:max (:left   (:min (:a 3) (:b 12) (:c 8)))
         (:middle (:min (:a 2) (:b 4)  (:c 6)))
         (:right  (:min (:c 2) (:a 14) (:b 5)))))

;; 先在 SBCL 输入 mm:*choice-tree* 查看整棵树，再分别计算左支和根节点。
;;   (second mm:*choice-tree*)                         => 左边的 (动作 子树)
;;   (mm:tree-value (second (second mm:*choice-tree*))) => -8
;;   (mm:tree-value mm:*choice-tree*)                   => -8
;; MAPCAR 先算完每个孩子，再由 REDUCE 取最大或最小值。这里只求分数。
(defun tree-value (tree)
  "最小实现。先得到每个孩子的分数，再按节点类型取最大值或最小值。"
  (if (realp tree)
      tree
      (let ((scores (mapcar (lambda (edge) (tree-value (second edge)))
                            (rest tree))))
        (ecase (first tree)
          (:max (reduce #'max scores))
          (:min (reduce #'min scores))))))

;;; 2. 把具体规则与搜索分开。每个槽保存一个函数。
;;; ACTIONS 按尝试顺序返回动作列表，RESULT 接受状态和动作并返回新状态。
;;; 其余函数只接受状态。UTILITY 用于终局，EVALUATE 只用于非终局截断。
(defstruct game player actions result terminal-p utility evaluate)

;; SOLVE 的选项也适用于下面的 SOLVE-TREE 和 TAKE-AWAY。
;;   :prune nil        关闭剪枝，逐个检查孩子。默认 T。
;;   :prune-equal nil  只在 alpha > beta 时剪枝。默认相等时也剪。
;;   :trace t          打印每步。缩进表示深度，try 是尝试，return 是回传。
;;   :depth 2          最多向下走两步，每方行动一次各算一步。默认 NIL 搜到终局。
;; 手算树只给了叶子分数。要练习提前截断，请用带评估函数的 TAKE-AWAY。
(defun solve (game state &key depth (prune t) (prune-equal t) trace)
  "返回三个值：根动作、MAX 视角的分数、统计表。DEPTH 为 NIL 时搜索到终局。"
  (check-type depth (or null (integer 0 *)))
  (let ((nodes 0) (terminals 0) (estimates 0) (cuts 0))
    ;; LABELS 允许局部函数递归。计数器由本次搜索的所有递归调用共享。
    (labels ((note (level fmt &rest args)
               (when trace
                 (format t "~&~v@T" (* 2 level))
                 (apply #'format t fmt args)
                 (terpri)))
             (visit (s level alpha beta)
               ;; 内部约定为 (分数, 动作)，上层通常只需要第一个值。
               (incf nodes)
               (cond
                 ;; 即使刚好到深度上限，也优先采用真实的终局收益。
                 ((funcall (game-terminal-p game) s)
                  (incf terminals)
                  (let ((score (funcall (game-utility game) s)))
                    (note level "terminal => ~D" score)
                    (values score nil)))
                 ((and depth (= level depth))
                  (incf estimates)
                  (unless (game-evaluate game)
                    (error "Need an evaluation function at depth ~D." level))
                  (let ((score (funcall (game-evaluate game) s)))
                    (note level "estimate => ~D" score)
                    (values score nil)))
                 (t
                  (let* ((player (funcall (game-player game) s))
                         (max-p (ecase player (:max t) (:min nil)))
                         (actions (funcall (game-actions game) s))
                         (best nil)
                         (move nil))
                    (unless actions
                      (error "Nonterminal state has no actions: ~S" s))
                    ;; 每次只生成一个后继，剪枝时后面的 RESULT 根本不会执行。
                    (loop for tail on actions
                          for action = (first tail) do
                      (note level "~A try ~S" player action)
                      (let* ((child (funcall (game-result game) s action))
                             (score (visit child (1+ level) alpha beta)))
                        ;; 首个分数必收下。严格比较让同分时保留较早的动作。
                        (when (or (null best)
                                  (if max-p (> score best) (< score best)))
                          (setf best score move action)))
                      (when prune
                        ;; NIL 表示相应界限尚未建立，不拿固定大数冒充无穷大。
                        (if max-p
                            (setf alpha (if alpha (max alpha best) best))
                            (setf beta  (if beta  (min beta best) best)))
                        ;; 只把确实省下兄弟分支的提前退出计为一次剪枝。
                        (when (and (rest tail) alpha beta
                                   (if prune-equal (>= alpha beta) (> alpha beta)))
                          (incf cuts)
                          (note level "cut alpha=~A beta=~A skip ~S"
                                alpha beta (rest tail))
                          (return))))
                    (note level "~A return ~A via ~S" player best move)
                    (values best move))))))
      ;; 对外把动作放在首位，便于直接把结果交给行动方。
      (multiple-value-bind (score move) (visit state 0 nil nil)
        (values move score
                (list :nodes nodes :leaves (+ terminals estimates)
                      :terminals terminals :estimates estimates :cuts cuts))))))

;;; 3. 适配上面的手算树。每个节点内的动作名必须唯一。
;; 在 SBCL 逐行对照。三个结果都选 :LEFT，根值为 3。
;;   (mm:solve-tree mm:*pruning-tree* :prune nil)   ; 完整搜索，读 9 个叶子
;;   (mm:solve-tree mm:*pruning-tree* :trace t)     ; 中支跳过 4、6，读 7 个
;;   (mm:solve-tree mm:*ordered-tree* :trace t)     ; 右支再跳过 14、5，读 5 个
;; 看到 cut alpha=3 beta=2 skip (:B :C)，表示这一层剩下的两个动作都跳过了。
;; 用 MULTIPLE-VALUE-LIST 把动作、分数、统计表这三个返回值收进一个列表：
;;   (multiple-value-list (mm:solve-tree mm:*pruning-tree*))
;;   => (:LEFT 3 (:NODES 11 :LEAVES 7 :TERMINALS 7 :ESTIMATES 0 :CUTS 1))
;; NODES 是访问的总节点数。LEAVES = TERMINALS 终局数 + ESTIMATES 估值次数。
;; CUTS 数提前退出的次数。一次退出可能省下多个叶子。
(defun solve-tree (tree &rest options)
  "例如 (mm:solve-tree mm:*pruning-tree* :trace t)。"
  (apply #'solve
         (make-game :player #'first
                    :actions (lambda (s) (mapcar #'first (rest s)))
                    :result (lambda (s a) (second (assoc a (rest s))))
                    :terminal-p #'realp
                    :utility #'identity)
         tree options))

;;; 4. 评估函数。只衡量子力，不能替代终局胜负判断。
;; 按我方王棋、我方普通棋、对方王棋、对方普通棋的顺序输入数量。
;;   (mm:material-score 2 3 1 4)  => 1
;;   (mm:material-score 3 2 1 4)  => 2，我方一枚普通棋升为王棋
(defun material-score (max-kings max-pieces min-kings min-pieces)
  (- (+ (* 2 max-kings) max-pieces)
     (+ (* 2 min-kings) min-pieces)))

;;; 5. 动态生成后继。双方轮流拿 1 或 2 枚，拿走最后一枚的人赢。
;;; 状态是 (剩余数量 下一位行动方)。剩 0 时，当前行动方的对手刚获胜。
;; 前两个返回值依次是第一步拿几枚、从 MAX 视角得到的分数。
;;   (mm:take-away 5 :depth 1)           ; 拿 1，估值 0，两种动作同分
;;   (mm:take-away 5 :depth 2 :trace t)  ; 拿 2，估值 1，对手只剩 3 枚
;;   (mm:take-away 5)                    ; 拿 2，终局得分 10
;;   (mm:take-away 1 :depth 1)           ; 拿 1，恰好结束，直接得 10
(defun take-away (stones &rest options)
  "MAX 先手。终局给 ±10，非终局只看当前行动方能否一步拿完。"
  (check-type stones (integer 0 *))
  (apply #'solve
         (make-game
          :player #'second
          :actions (lambda (s) (if (= (first s) 1) '(1) '(1 2)))
          :result (lambda (s a)
                    (list (- (first s) a)
                          (if (eq (second s) :max) :min :max)))
          :terminal-p (lambda (s) (zerop (first s)))
          :utility (lambda (s) (if (eq (second s) :max) -10 10))
          :evaluate (lambda (s)
                      (cond ((> (first s) 2) 0)
                            ((eq (second s) :max) 1)
                            (t -1))))
         (list stones :max) options))

(defun demo ()
  (flet ((show (name result)
           (format t "~&~A: ~S~%" name result)))
    (show "Choice" (multiple-value-list (solve-tree *choice-tree* :prune nil)))
    (show "Minimax" (multiple-value-list (solve-tree *pruning-tree* :prune nil)))
    (show "Alpha-beta" (multiple-value-list (solve-tree *pruning-tree*)))
    (show "Ordered" (multiple-value-list (solve-tree *ordered-tree*)))
    (show "Material" (material-score 2 3 1 4))
    (dolist (d '(1 2 nil))
      (show (format nil "5 stones, depth ~A" (or d "full"))
            (multiple-value-list (take-away 5 :depth d))))))
