;;;; CS188 3.5 | 蒙特卡洛树搜索 MCTS 与 UCT | UTF-8 | 无第三方依赖
;;;; sbcl --script CS188-3.5-MCTS-UCT.lisp
;;;; (load "CS188-3.5-MCTS-UCT.lisp") 后可执行 (cs188-uct:play 20 :seed 7 :verbose t)
;;;; 若只加载定义，注释最后一行。所有胜场均按根玩家记录，游戏无平局。
;;;; 教材 https://inst.eecs.berkeley.edu/~cs188/textbook/games/monte-carlo.html
;;;; 算法参考 https://mcts.ai/code/python.html 的 UCT、UCTSelectChild
;;;; https://aimacode.github.io/aima-python/_modules/aima/games.html#monte_carlo_tree_search
;;;; 用 Common Lisp 独立改写，按课文每轮至多新增一个节点。使用教材的 C，不额外乘 sqrt(2)。

(defpackage :cs188-uct
  (:use :cl)
  (:export :play :demo :self-test :ucb :figures :replay))
(in-package :cs188-uct)

(defvar *verbose* t)
(defun say (fmt &rest args)
  (when *verbose* (apply #'format t fmt args) (terpri)))

;;; 1. 教材三幅图各自独立，每行按左、中、右给出 (根玩家胜场 访问数)。
(defparameter *figures*
  '(((57 100) (39 100) (65 100))
    ((77 140) (0 10) (90 150))
    ((61 100) (6 10) (48 100))))

(defun ucb (wins visits parent-visits &key (c 0.5d0) opponent)
  "依次返回总分、利用项、探索项。未访问的行动由扩展阶段优先处理。"
  (assert (and (<= 0 wins visits parent-visits) (plusp visits) (>= c 0)))
  (let* ((w (if opponent (- visits wins) wins))
         (q (/ w visits))
         (bonus (* c (sqrt (/ (log (float parent-visits 1d0)) visits)))))
    (values (+ q bonus) q bonus)))

(defun score (name w n parent c opponent)
  (multiple-value-bind (s q b) (ucb w n parent :c c :opponent opponent)
    (say "  ~A：~D/~D + ~,4F × √(ln(~D)/~D) = ~,6F + ~,6F = ~,6F"
         name (if opponent (- n w) w) n c parent n q b s)
    s))

(defun figures (&optional (c 0.5d0))
  (loop for rows in *figures* for i from 1
        for total = (reduce #'+ rows :key #'second)
        for best = nil for chosen = nil do
    (say "~%图 ~D：父访问数 = ~{~D~^ + ~} = ~D" i (mapcar #'second rows) total)
    (loop for (w n) in rows for name in '("左" "中" "右") do
      (say "~A：~D/~D × 100% = ~,2F%" name w n (* 100 (/ w n)))
      (let ((s (score name w n total c nil)))
        (when (or (null best) (> s best)) (setf best s chosen name))))
    (say "按当前 UCB 下一次试~A。这里比较的是模拟优先级。" chosen)
    (when (= i 2) (say "相对每支 100 次：左 +40，中 −90，右 +50。"))))

;;; 2. 教材只给出统计，未提供合法走法、终局规则或逐局记录。
;;; 以下补充一个有限双人游戏。列表首项是位置名，后续元素是行动到达的位置。
;;; 末端 (名称 0或1) 表示输或赢。此表相当于游戏规则，搜索树按需创建。
(defparameter *game*
  '(:a (:b (:b1 (:p 1) (:q 0)) (:b2 (:r 1) (:s 0)))
       (:c (:e (:e1 1) (:e2 0))
           (:f (:g (:g1 1) (:g2 0)) (:h 0)))
       (:d (:d1 (:u 0) (:v 0)) (:d2 (:x 1) (:y 0)))))
(defun terminal-p (pos) (numberp (second pos)))
(defstruct node pos (w 0) (n 0) children pending)
(defun fresh (pos)
  (make-node :pos pos :pending (unless (terminal-p pos) (copy-list (rest pos)))))
(defun label-of (x) (first (node-pos x)))

;;; 为便于复查，演示使用固定种子的伪随机序列。每走一步更新一次种子。
(defun picker (seed)
  (assert (typep seed '(integer 1 2147483646)))
  (lambda (size)
    (setf seed (mod (* 16807 seed) 2147483647))
    (mod seed size)))

;;; 3. 选择：子节点全部展开后才比较 UCB。深度为奇数时轮到对手选。
(defun select-child (x depth c)
  (let ((best nil) (high nil) (opp (oddp depth)))
    (say "选择 ~A：~A，父访问数 ~D" (label-of x)
         (if opp "对手用 N−W 计算胜场" "我方使用 W") (node-n x))
    (dolist (y (node-children x))
      (let ((s (score (label-of y) (node-w y) (node-n y) (node-n x) c opp)))
        (when (or (null best) (> s high)) (setf best y high s))))
    (say "  最大 UCB → ~A" (label-of best))
    best))

;;; 4. 扩展：按列表顺序取一个未试行动。下一步立即模拟，不计算 0/0。
(defun expand-one (x)
  (let ((child (fresh (pop (node-pending x)))))
    (setf (node-children x) (append (node-children x) (list child)))
    (say "扩展 ~A → ~A，初始 W=0，N=0" (label-of x) (label-of child))
    child))

;;; 5. 模拟：离开已建树，只沿一条随机路径走到终局。
(defun rollout (pos pick)
  (loop until (terminal-p pos) do
    (let* ((options (rest pos)) (k (funcall pick (length options)))
           (next (nth k options)))
      (say "模拟 ~A：从 ~D 个行动抽到第 ~D 个 → ~A"
           (first pos) (length options) (1+ k) (first next))
      (setf pos next)))
  (say "终局 ~A，根玩家奖励 r=~D" (first pos) (second pos))
  (second pos))

;;; 6. 回传：路径用 PUSH 保存，遍历顺序天然从叶到根。
(defun backup (path reward)
  (dolist (x path)
    (let ((w (node-w x)) (n (node-n x)))
      (incf (node-w x) reward) (incf (node-n x))
      (say "回传 ~A：W=~D+~D=~D，N=~D+1=~D，胜率=~,4F"
           (label-of x) w reward (node-w x) n (node-n x) (/ (node-w x) (node-n x))))))

(defun iteration (root pick c)
  (let ((x root) (path (list root)) (depth 0))
    (loop while (and (null (node-pending x)) (node-children x)) do
      (setf x (select-child x depth c))
      (incf depth) (push x path))
    (if (node-pending x)
        (progn (setf x (expand-one x)) (push x path))
        (say "已达终局，跳过扩展。"))
    (backup path (rollout (node-pos x) pick))))

;;; 7. 复现讲解中的单轮计算。图三以下的统计为手工补例，不声称是冷启动历史。
(defun replay ()
  (let ((root (fresh *game*)))
    (flet ((restore-row (x rows)
             (loop for (w n) in rows for y = (expand-one x) do
               (setf (node-w y) w (node-n y) n)
               (incf (node-w x) w) (incf (node-n x) n))))
      (let ((*verbose* nil))
        (restore-row root (third *figures*))
        (let ((middle (second (node-children root))))
          (setf (node-w middle) 0 (node-n middle) 0)
          (restore-row middle '((5 6) (1 4))))))
    (say "~%图三单轮续算：A=115/210，C=6/10，E=5/6，F=1/4。")
    (iteration root (picker 2) 0.5d0)
    root))

;;; 8. 最终按访问次数而非 UCB 选行动；并列时保留先扩展者。
(defun final-child (root)
  (reduce (lambda (a b) (if (> (node-n b) (node-n a)) b a))
          (node-children root)))
(defun play (budget &key (c 0.5d0) (seed 7) (verbose t))
  "从空树运行 BUDGET 轮，返回行动、根节点、各分支统计。"
  (assert (and (integerp budget) (plusp budget) (realp c) (>= c 0)))
  (let ((root (fresh *game*)) (pick (picker seed)) (*verbose* verbose))
    (dotimes (i budget)
      (say "~%第 ~D 轮" (1+ i))
      (iteration root pick c))
    (let ((stats (loop for x in (node-children root)
                       collect (list (label-of x) (node-w x) (node-n x))))
          (move (label-of (final-child root))))
      (say "最终统计 (行动 胜场 访问数) ~S，按最大 N 选 ~A。" stats move)
      (values move root stats))))

(defun self-test ()
  (let* ((*verbose* nil) (a (replay)) (m (second (node-children a)))
         (f (second (node-children m))) (g (first (node-children f))))
    (assert (equal (mapcar (lambda (x) (list (label-of x) (node-w x) (node-n x)))
                           (list a m f g))
                   '((:a 116 211) (:c 7 11) (:f 2 5) (:g 1 1))))
    (assert (= (second (multiple-value-list (ucb 1 4 10 :opponent t))) 3/4))
    (assert (< (abs (- (ucb 6 10 210) 0.9656d0)) 0.0001d0))
    (assert (equal (mapcar (lambda (rows) (reduce #'+ rows :key #'second)) *figures*)
                   '(300 300 210)))
    (multiple-value-bind (move root stats) (play 300 :verbose nil)
      (assert (eq move :b))
      (assert (= 300 (node-n root) (reduce #'+ stats :key #'third)))
      (assert (= (node-w root) (reduce #'+ stats :key #'second)))
      (assert (equal stats (nth-value 2 (play 300 :verbose nil)))))
    t))

(defun demo ()
  (self-test)
  (say "自测通过。以下 UCB 使用 C=0.5，显示值四舍五入，比较使用原始值。")
  (figures)
  (replay)
  (say "~%独立补例：从空树开始运行 6 轮，B/C/D 分别代表左/中/右。")
  (play 6)
  (say "~%独立补例：重新从空树运行 300 轮，省略逐轮输出。")
  (multiple-value-bind (move root stats) (play 300 :verbose nil)
    (declare (ignore root))
    (say "统计 ~S，最终选择 ~A。" stats move)))

(demo)
