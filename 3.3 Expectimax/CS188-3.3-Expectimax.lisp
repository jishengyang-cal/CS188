;;;; CS188 3.3 Expectimax 与 3.3.1 混合节点层 | UTF-8 | ANSI Common Lisp
;;;; 运行：sbcl --script CS188-3.3-Expectimax.lisp
;;;; 交互：(load "CS188-3.3-Expectimax.lisp") 然后 (in-package :cs188-expectimax)
;;;; 再试：(solve *textbook* :explain t) 或 (solve (ghost-game 9/10))
;;;; 文件末尾自动执行自测与演示。仅加载函数时可注释掉末行。
;;;;
;;;; 算法参考：Russell 与 Norvig 的 AIMA Python 教学实现 expect_minmax
;;;; https://aimacode.github.io/aima-python/_modules/aima/games.html#expect_minmax
;;;; 课程背景：https://inst.eecs.berkeley.edu/~cs188/archive/sp23/projects/proj3/
;;;; 根据递归规则重新编写。用显式树代替游戏引擎，允许任意层序。
;;;; 课文原题是 *textbook*。概率变化、混合层数字和剪枝对照为教学补例。

(defpackage :cs188-expectimax
  (:use :cl)
  (:export :solve :run-demo :self-test :ghost-game :*textbook* :*mixed*))
(in-package :cs188-expectimax)

;;; 一、用列表直接表示博弈树。所有分数从 MAX 的角度计算。
;;; 终止节点：一个实数
;;; 决策节点：(:max (行动 子树) ...) 或 (:min (行动 子树) ...)
;;; 机会节点：(:chance (概率 子树) ...)，用精确分数，概率总和必须为 1。
;;; 概率写成 1/3、9/10 等，不用 0.3333 或 0.9。

(defparameter *textbook*
  '(:max
    (:left   (:chance (1/3 3)  (1/3 12) (1/3 9)))
    (:middle (:chance (1/3 2)  (1/3 4)  (1/3 6)))
    (:right  (:chance (1/3 15) (1/3 6)  (1/3 0)))))

(defun ghost-game (p)
  "右侧得到 -10 的概率是 P，左侧两种结果保持等概率。"
  `(:max
    (:left  (:chance (1/2 -8) (1/2 -5)))
    (:right (:chance (,p -10) (,(- 1 p) 8)))))

(defparameter *minimax*
  '(:max (:left  (:min (:a -8) (:b -5)))
         (:right (:min (:a -10) (:b 8)))))

;;; 混合层由外向内排列：MAX → CHANCE → MIN → 终止。
;;; 计算时由内向外：先取最小值，再求期望，最后取最大值。
(defparameter *mixed*
  '(:max
    (:left  (:chance (1/2 (:min (:a 2) (:b 9)))
                     (1/2 (:min (:a 8) (:b 10)))))
    (:right (:chance (1/2 (:min (:a 4) (:b 6)))
                     (1/2 (:min (:a 4) (:b 12)))))))

;;; 二、递归搜索。AIMA 的 max_value 和 min_value 合并到 decision，
;;; chance_node 对应 expectation。visit 分辨节点类型，允许连续的 MIN。
(defun solve (tree &key explain upper-bound)
  "返回三个值：根节点价值、根行动、实际求值的叶子数。
根为机会节点或数字时没有行动。并列保留先出现的行动。
UPPER-BOUND 必须是由规则保证的所有叶子效用上界。
仅在根 MAX 的直接机会子节点做有界剪枝。默认完整计算。"
  (when (and upper-bound (not (realp upper-bound)))
    (error "上界必须是实数。"))
  (let ((leaves 0))
    (labels
        ((note (depth control &rest args)
           (when explain
             (write-string (make-string (* 2 depth) :initial-element #\Space))
             (apply #'format t control args)
             (terpri)))
         (visit (node depth &optional incumbent)
           (cond
             ((realp node)
              (incf leaves)
              (when (and upper-bound (> node upper-bound))
                (error "已读效用 ~A 超过声明上界 ~A。" node upper-bound))
              (note depth "叶子 ~A" node)
              (values node nil))
             ((not (and (consp node) (cdr node)))
              (error "节点缺少分支或格式错误：~S" node))
             (t
              (ecase (car node)
                ((:max :min) (decision (car node) (cdr node) depth))
                (:chance (expectation (cdr node) depth incumbent))))))
         (decision (kind edges depth)
           (let ((best nil) (action nil)
                 (better (if (eq kind :max) #'> #'<)))
             (dolist (edge edges)
               (destructuring-bind (name child) edge
                 (note depth "~A 尝试 ~A" kind name)
                 ;; 只把根节点已经找到的最好值传给直接相邻的机会节点。
                 (let ((score (visit child (1+ depth)
                                     (and (zerop depth) (eq kind :max) best))))
                   ;; 被剪掉的分支返回 NIL，不能把上界当作真实期望。
                   (when (and score (or (null best) (funcall better score best)))
                     (setf best score action name)))))
             (note depth "~A 选 ~A，价值 ~A" kind action best)
             (values best action)))
         (expectation (edges depth incumbent)
           ;; 先检查整组概率，不对未访问的子树求值。
           (unless (and (every (lambda (edge)
                                 (let ((p (first edge)))
                                   (and (rationalp p) (<= 0 p 1))))
                               edges)
                        (= 1 (reduce #'+ edges :key #'first)))
             (error "概率必须是非负有理数且总和为 1：~S" edges))
           (let ((sum 0) (remaining 1))
             (dolist (edge edges)
               (destructuring-bind (p child) edge
                 (when (plusp p)
                   (let ((v (visit child (1+ depth))))
                     (incf sum (* p v))
                     (decf remaining p)
                     (note depth "概率 ~A × 价值 ~A，累计 ~A" p v sum))
                   ;; 即便剩余概率全部取得最高分，也无法超过已有行动。
                   (when (and upper-bound incumbent (plusp remaining)
                              (<= (+ sum (* remaining upper-bound)) incumbent))
                     (note depth "剪枝：期望上界 ~A ≤ 已有值 ~A"
                           (+ sum (* remaining upper-bound)) incumbent)
                     (return-from expectation (values nil nil))))))
             (note depth "期望 = ~A" sum)
             (values sum nil))))
      (multiple-value-bind (score action) (visit tree 0)
        (values score action leaves)))))

;;; 三、自动验证。每条用例同时检查得分、行动和访问的叶子数。
(defun self-test ()
  (flet ((check (tree expected &rest options)
           (let ((actual (multiple-value-list (apply #'solve tree options))))
             (assert (equal actual expected) () "得到 ~S，预期 ~S" actual expected))))
    (check *textbook* '(8 :left 9))
    (check *textbook* '(8 :left 8) :upper-bound 15)
    (check *minimax* '(-8 :left 4))
    (check (ghost-game 1/2) '(-1 :right 4))
    (check (ghost-game 9/10) '(-13/2 :left 4))
    (check *mixed* '(5 :left 8))
    (check '(:chance (1 3) (0 12) (0 9)) '(3 nil 1))
    (check '(:max (:a 0) (:b 0)) '(0 :a 2))
    (check '(:min (:x (:min (:a 5) (:b 2))) (:y 4)) '(2 :x 3))
    (check 0 '(0 nil 1))
    (assert (handler-case (progn (solve '(:chance (1/3 3) (1/3 9))) nil)
              (error () t)))
    (format t "11 项自测通过。~%")))

(defun run-demo ()
  (self-test)
  (flet ((show (title tree &rest options)
           (format t "~%【~A】~%" title)
           (multiple-value-bind (score action leaves) (apply #'solve tree options)
             (format t "行动 ~A，价值 ~A，求值叶子 ~D 个。~%" action score leaves))))
    (show "课文：三个期望依次为 8、4、7" *textbook* :explain t)
    (show "对照：幽灵总选最不利结果" *minimax*)
    (show "幽灵等概率行动" (ghost-game 1/2))
    (show "右侧得到 -10 的概率升至 90%" (ghost-game 9/10))
    (show "混合层：随机幽灵先走，最优幽灵后走" *mixed* :explain t)
    (show "已知效用上界为 15，跳过中间分支的 6"
          *textbook* :upper-bound 15 :explain t)))

(run-demo)
