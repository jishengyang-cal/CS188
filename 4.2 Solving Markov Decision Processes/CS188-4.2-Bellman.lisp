;;;; CS188 4.2 / 4.2.1  五格 MDP 与贝尔曼最优方程
;;;; https://inst.eecs.berkeley.edu/~cs188/textbook/mdp/solve.html
;;;; UTF-8，无外部依赖。运行 sbcl --script CS188-4.2-Bellman.lisp
;;;; REPL 中加载后试 (bellman:follow :d 2) 或 (bellman:verify-policy-2)
;;;; 只需定义时注释文件末尾的 (demo)。分数精确计算，小数只用于显示。
(defpackage :bellman
  (:use :cl)
  (:export :follow :compare-exits :verify-policy-2 :counterexample
           :racecar :self-test :demo))
(in-package :bellman)

(defvar *verbose* t)
(defun say (fmt &rest args)
  (when *verbose* (apply #'format t fmt args) (terpri)))

;;; 一、每行是 (状态 (行动 (概率 奖励 后继) ...) ...)。
;;; 两端可以继续移动。只有执行 EXIT 才领分，:end 的后续价值为 0。
(defparameter *grid*
  '((:a (:exit (1 10 :end)) (:east (1 0 :b)))
    (:b (:west (1 0 :a)) (:east (1 0 :c)))
    (:c (:west (1 0 :b)) (:east (1 0 :d)))
    (:d (:west (1 0 :c)) (:east (1 0 :e)))
    (:e (:west (1 0 :d)) (:exit (1 1 :end)))))
(defparameter *gamma* 1/10)
(defparameter *p1* '((:a :exit) (:b :west) (:c :east) (:d :west) (:e :exit)))
(defparameter *p2* '((:a :exit) (:b :west) (:c :west) (:d :east) (:e :exit)))

(defun lookup (key table)
  (second (or (assoc key table) (error "查不到 ~A 的记录" key))))
(defun moves (s)
  (or (rest (assoc s *grid*)) (error "非法起点 ~A" s)))

;;; 二、给定策略，沿路径求和。此题为确定性转移，非退出边奖励全为 0。
;;; 所以同一状态重现意味着永远循环，余下收益为 0。一般带奖循环不能这样处理。
(defun follow (start policy-id)
  "返回指定起点的折扣收益和结束原因。策略编号为 1 或 2。"
  (let ((policy (ecase policy-id (1 *p1*) (2 *p2*)))
        (s start) (seen nil) (total 0))
    (say "~%策略 ~D，从 ~A 开始" policy-id start)
    (loop for k from 0 do
      (when (eq s :end)
        (say "  已退出，累计 ~A（~,4F）" total total)
        (return (values total :exit)))
      (when (member s seen)
        (say "  再次到达 ~A；后续循环奖励全为 0，累计 ~A。" s total)
        (return (values total :cycle)))
      (push s seen)
      (let* ((a (lookup s policy))
             (edge (lookup a (moves s)))
             (weight (expt *gamma* k)))
        (destructuring-bind (p r next) edge
          (assert (= p 1))
          (say "  t=~D：~A --~A--> ~A，γ^~D=~A；~A + ~A×~A = ~A"
               k s a next k weight total weight r (+ total (* weight r)))
          (incf total (* weight r))
          (setf s next))))))

;;; 三、独立求解五格题。往返绕路只会推迟正奖励，因此只需比较两侧直达路线。
;;; 这个简化仅用于本题；一般的 MDP 可通过贝尔曼条件检查候选价值。
(defun compare-exits ()
  "返回每个起点的最佳直达价值，按 a 至 e 排列。"
  (loop for row in *grid* for i from 0
        for left = (* 10 (expt *gamma* i))
        for right = (expt *gamma* (- 4 i)) collect
        (progn
          (say "~A：左 10×γ^~D=~,4F，右 1×γ^~D=~,4F，较大值 ~A"
               (first row) i left (- 4 i) right (max left right))
          (list (first row) (max left right)))))

;;; 四、用同一份候选价值表算每个行动的 Q。不能在遍历中改写原表。
(defun q-value (move table gamma)
  (let ((sum 0) (mass 0))
    (say "  行动 ~A" (first move))
    (loop for (p r next) in (rest move) do
      (let* ((v (if (eq next :end) 0 (lookup next table)))
             (future (* gamma v))
             (branch (+ r future))
             (part (* p branch)))
        (assert (<= 0 p 1))
        (incf mass p)
        (incf sum part)
        (say "    到 ~A：γV=~A×~A=~A，R+γV=~A+~A=~A" next gamma v future r future branch)
        (say "    T×(R+γV)=~A×~A=~A，累计 ~A" p branch part sum)))
    (assert (= mass 1))
    (say "    Q=~A（~,4F）" sum sum)
    sum))

(defun best (row table gamma)
  "MAX 返回价值，ARGMAX 返回行动。并列时取表中第一个。"
  (let ((value nil) (action nil) (scores nil))
    (say "状态 ~A" (first row))
    (dolist (move (rest row))
      (let ((q (q-value move table gamma)))
        (push q scores)
        (when (or (null value) (> q value))
          (setf value q action (first move)))))
    (say "  max(~{~A~^, ~})=~A；argmax=~A" (reverse scores) value action)
    (values value action (reverse scores))))

(defun verify-policy-2 ()
  "先由两端距离算候选表，再验证每个状态的贝尔曼方程与策略 2。"
  (let ((table (compare-exits)) (policy nil))
    (dolist (row *grid*)
      (let ((s (first row)))
        (multiple-value-bind (v action) (best row table *gamma*)
          (let ((gap (abs (- v (lookup s table)))))
            (say "  检验 |~A − ~A| = ~A" (lookup s table) v gap)
            (assert (zerop gap))
            (assert (eq action (lookup s *p2*)))
            (push (list s action) policy)))))
    (values table (reverse policy))))

(defun counterexample ()
  "验证错误候选表中的 b，说明某一行不相等即可否定整张表。"
  (let ((bad '((:a 10) (:b 5) (:c 3) (:d 2) (:e 1))))
    (let ((v (best (assoc :b *grid*) bad *gamma*)))
      (say "  候选 b=5，重算 b=~A，不一致。" v)
      v)))

;;; 五、上一节赛车的补充演算。只演示一次计算，10 和 6 是假设值。
(defun racecar ()
  (say "赛车：假设 V(Cool)=10，V(Warm)=6，γ=9/10。")
  (best '(:cool (:slow (1 1 :cool)) (:fast (1/2 2 :cool) (1/2 2 :warm)))
        '((:cool 10) (:warm 6)) 9/10))

(defun self-test ()
  (let ((*verbose* nil))
    (assert (equal (loop for (s) in *grid* collect (follow s 1)) '(10 1 0 0 1)))
    (assert (equal (loop for (s) in *grid* collect (follow s 2)) '(10 1 1/10 1/10 1)))
    (assert (eq :cycle (nth-value 1 (follow :c 1))))
    (assert (eq :cycle (nth-value 1 (follow :d 1))))
    (multiple-value-bind (table policy) (verify-policy-2)
      (assert (equal policy *p2*))
      (assert (equal (loop for row in *grid* collect (nth-value 2 (best row table *gamma*)))
                     '((10 1/10) (1 1/100) (1/10 1/100) (1/100 1/10) (1/100 1)))))
    (assert (= 1 (counterexample)))
    (assert (equal (multiple-value-list (racecar)) '(10 :slow (10 46/5))))
    t))

(defun demo ()
  (self-test)
  (say "自测通过。五格题 γ=1/10，EXIT 之后的价值为 0。")
  (dolist (id '(1 2))
    (dolist (row *grid*) (follow (first row) id)))
  (say "~%比较两个出口，然后逐状态检验贝尔曼方程。")
  (multiple-value-bind (table policy) (verify-policy-2)
    (say "最优价值 ~S" table)
    (say "最优策略 ~S" policy))
  (say "~%反例：候选价值为 (10 5 3 2 1)。")
  (counterexample)
  (say "~%补例：概率加权。")
  (racecar))
(demo)
