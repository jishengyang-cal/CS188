;;;; Berkeley CS188 §4.1 马尔可夫决策过程 | 赛车例子 | Common Lisp / UTF-8
;;;; sbcl --script CS188-4.1-Racecar-MDP.lisp
;;;; 交互环境加载后可调用 (racecar:demo)；只加载定义时注释末行。
;;;; 教材 https://inst.eecs.berkeley.edu/~cs188/textbook/mdp/markov-decision-processes.html
;;;; 参考 https://aimacode.github.io/aima-python/_modules/aima/mdp.html
;;;; 借鉴 MDP.actions / T / R 的接口思想，独立改写。奖励按课文挂在转移边上。
;;;; 演示使用有理数 1/2、9/10 精确运算；小数仅用于显示。
(defpackage :racecar
  (:use :cl)
  (:export :actions :outcomes :transition :reward :immediate :tree
           :drive :replay :slow-limit :markov-demo :self-test :demo))
(in-package :racecar)

;;; 1. 每行是 (当前状态 行动 (后继状态 概率 奖励) ...)。
;;; 终止态无出边，-10 在进入终止态的那一步只计一次。
(defparameter *model*
  '((:cool :slow (:cool 1 1))
    (:cool :fast (:cool 1/2 2) (:warm 1/2 2))
    (:warm :slow (:cool 1/2 1) (:warm 1/2 1))
    (:warm :fast (:overheated 1 -10))))
(defvar *verbose* t)
(defun note (fmt &rest args)
  (when *verbose* (apply #'format t fmt args) (terpri)))
(defun actions (s)
  (check-type s (member :cool :warm :overheated))
  (loop for row in *model* when (eq s (first row)) collect (second row)))
(defun outcomes (s a)
  "给定 Q-state (s,a)，返回全部可能的 (后继 概率 奖励)。"
  (or (loop for (state act . edges) in *model*
            when (and (eq s state) (eq a act)) return edges)
      (error "状态 ~A 不能执行 ~A。" s a)))
(defun transition (s a next)
  (or (second (assoc next (outcomes s a))) 0))
(defun reward (s a next)
  (or (third (assoc next (outcomes s a)))
      (error "不可能的转移：~A / ~A → ~A" s a next)))

;;; 2. 对固定行动求期望。每一项乘以概率，再把所有可能的结果相加。
(defun immediate (s a)
  (let ((total 0) (mass 0))
    (note "行动状态 (~A, ~A)" s a)
    (loop for (next p r) in (outcomes s a) do
      (incf mass p)
      (incf total (* p r))
      (note "  → ~A：T=~A，R=~A，T×R=~A，累计=~A" next p r (* p r) total))
    (assert (= mass 1))
    (note "  概率和=~A，期望即时奖励=~A" mass total)
    total))

;;; 3. 展开搜索树。每经过一次完整的 s → (s,a) → s' 才增加一个时间步。
;;; 返回末端路径数量；只展开，不假设驾驶员随机挑选行动。
(defun tree (&optional (depth 2) (start :cool))
  (check-type depth (integer 0 *))
  (labels ((walk (s k)
             (let ((pad (make-string (* 4 k) :initial-element #\Space)))
               (if (or (eq s :overheated) (= k depth))
                   (progn (note "~At=~D ~A [~A]" pad k s
                                (if (eq s :overheated) "终止" "达到深度")) 1)
                   (loop for a in (actions s) sum
                     (progn
                       (note "~At=~D ~A → Q-state (~A,~A)" pad k s s a)
                       (loop for (next p r) in (outcomes s a) sum
                         (progn (note "~A  T=~A，R=~A → ~A" pad p r next)
                                (walk next (1+ k))))))))))
    (walk start 0)))

;;; 4. 按累计概率抽取一个结果。u 在 [0,1) 内，落在哪段就采用哪条边。
(defun draw (edges u)
  (assert (and (<= 0 u) (< u 1)))
  (loop with high = 0 for edge in edges
        do (incf high (second edge))
        when (< u high) return edge
        finally (error "概率未覆盖抽样值 ~A。" u)))

;;; 5. 行动序列长度就是有限时域。到达过热状态则提前停止。
;;; 指定 :results 可重放固定轨迹；不指定时按转移概率抽样。
;;; 返回四个值：未折扣总分、折扣总分、最后状态、给定行动序列下的路径概率。
(defun drive (moves &key (start :cool) (gamma 9/10) (results nil replay-p))
  (assert (<= 0 gamma 1))
  (actions start)
  (let ((s start) (total 0) (utility 0) (prob 1))
    (loop for a in moves for k from 0 until (eq s :overheated) do
      (let* ((edges (outcomes s a))
             (u (unless replay-p (random 1d0)))
             (edge (if replay-p
                       (or (assoc (pop results) edges)
                           (error "第 ~D 步指定的后继缺失或不合法。" k))
                       (draw edges u))))
        (destructuring-bind (next p r) edge
          (let* ((weight (expt gamma k)) (term (* weight r)))
            (note "t=~D  ~A → (~A,~A) → ~A，T=~A，R=~A" k s s a next p r)
            (unless replay-p (note "  抽样 u=~,6F" u))
            (note "  路径概率 ~A × ~A = ~A；原始累计 ~A + (~A) = ~A"
                  prob p (* prob p) total r (+ total r))
            (note "  γ^~D = ~A；~A × (~A) = ~A；折扣累计 ~A + (~A) = ~A（~,6F）"
                  k weight weight r term utility term (+ utility term) (+ utility term))
            (incf total r) (incf utility term) (setf s next) (setf prob (* prob p))))))
    (when results (error "轨迹中还有多余的后继状态。"))
    (note "结束：~A，累计=~A，折扣累计=~A（~,6F），路径概率=~A"
          s total utility utility prob)
    (values total utility s prob)))

(defun replay (&optional (gamma 9/10))
  "复现上一条讲解中的五步，显式指定四次随机转移的实际结果。"
  (drive '(:fast :slow :slow :fast :fast) :gamma gamma
         :results '(:warm :warm :cool :warm :overheated)))

;;; 6. 从 Cool 一直慢行，每一步都是 +1，极限为等比级数之和。
(defun slow-limit (gamma)
  (assert (and (<= 0 gamma) (< gamma 1)))
  (/ (reward :cool :slow :cool) (- 1 gamma)))

;;; 7. 历史不同但当前状态相同。下一步的分布仅查询当前状态与行动。
(defun markov-demo ()
  (let ((a (nth-value 2 (drive '(:fast :slow :slow)
                              :results '(:warm :warm :cool))))
        (b (nth-value 2 (drive '(:slow :slow :slow)
                              :results '(:cool :cool :cool)))))
    (note "历史 A 与 B 最后分别处在 ~A、~A。下一步同选 FAST。" a b)
    (dolist (next '(:cool :warm :overheated))
      (note "  到 ~A：历史 A 为 ~A，历史 B 为 ~A" next
            (transition a :fast next) (transition b :fast next)))
    (equal (outcomes a :fast) (outcomes b :fast))))

(defun self-test ()
  (let ((*verbose* nil))
    (assert (null (actions :overheated)))
    (assert (equal (loop for (s a) in *model* collect (immediate s a)) '(1 2 1 -10)))
    (assert (= 6 (loop for (s a) in *model* sum (length (outcomes s a)))))
    (assert (= 0 (transition :cool :fast :overheated)))
    (assert (= 9 (tree 2)))
    (assert (equal (multiple-value-list (replay)) '(-4 -1393/1000 :overheated 1/16)))
    (assert (= -4 (nth-value 1 (replay 1))))
    (assert (= 2 (nth-value 1 (replay 0))))
    (assert (= 40951/10000 (nth-value 1 (drive (make-list 5 :initial-element :slow)))))
    (assert (= -10 (drive '(:fast :slow) :start :warm)))
    (assert (= 10 (slow-limit 9/10)))
    (assert (eq :cool (first (draw (outcomes :cool :fast) 0))))
    (assert (eq :warm (first (draw (outcomes :cool :fast) 1/2))))
    (assert (markov-demo))
    t))

(defun demo ()
  (self-test)
  (note "自测通过。第一部分：六条转移与四个期望")
  (loop for (s a) in *model* do (immediate s a))
  (note "~%第二部分：从 Cool 展开两个时间步")
  (note "共 ~D 条末端路径。" (tree 2))
  (note "~%第三部分：五步轨迹，γ=9/10")
  (replay)
  (note "~%第四部分：五步慢行与无限慢行")
  (drive (make-list 5 :initial-element :slow) :results (make-list 5 :initial-element :cool))
  (dolist (g '(0 1/10 1/2 4/5 9/10 19/20 99/100 999/1000))
    (note "γ=~A，1/(1−γ)=~A，第 10 步权重=~,10F" g (slow-limit g) (expt g 10)))
  (note "~%第五部分：比较两条不同历史")
  (markov-demo))

(demo)
