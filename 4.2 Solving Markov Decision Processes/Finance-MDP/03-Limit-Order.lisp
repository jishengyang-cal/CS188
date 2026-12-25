;;;; 限价订单管理：挂单、保留、撤单、主动成交  |  Common Lisp · UTF-8 · 无外部依赖
;;;; 运行：sbcl --script 03-Limit-Order.lisp
;;;; 交互：加载后调用 (mdp3:demo)，只加载定义可注释末行 (demo)。
;;;; 公开研究背景：https://arxiv.org/abs/1803.05690
;;;; 本文件为自编的有限时域教学模型。参数均为假设，未使用真实行情或校准。
;;;; 时间单位为决策步。价差、成本按 tick 计，数量按单位订单计。
;;;; 金额以 1 单位订单 × 1 tick 为单位。用有理数精确计算，近似小数只供阅读。
;;;; 所有目标统一为最大化净奖励。成本写成负奖励。有限时域默认 γ=1。
(defpackage :mdp3
  (:use :cl)
  (:export :demo :solve :self-test :actions :edges :settle :*initial* :*horizon* :*gamma*))
(in-package :mdp3)

(defparameter *gamma* 1)
(defparameter *horizon* 3)
(defparameter *initial* '(:live :toxic))

;;; 转移分支存放四个量：事件名、条件概率、当步奖励、后继状态。
;;; :done 表示该分支立即结束，奖励已结清。剩余步数归零的未结清状态调用 settle。
(defun branch (event p reward next) (list event p reward next))


;;; 一、买入一单位，状态 (订单状态 市况)。:live 已挂，:flat 未挂。
;;; :calm 平稳，:toxic 逆向选择较强。奖励为基准价相对执行质量。
;;; 成交后若价格向下跳，被动赚取的价差可能抵不过成交后的不利变化。
(defun actions (s k)
  (declare (ignore k))
  (if (eq (first s) :live) '(:keep :cancel :market) '(:post :wait :market)))
(defun settle (s)
  (declare (ignore s)) -2) ; 未完成时到期被迫买入，成本为 2
(defun edges (s a)
  (let ((bad (eq (second s) :toxic)))
    (ecase a
      ;; 主动买入立即完成；如有挂单，假设先原子撤掉，避免重复成交。
      (:market (list (branch :cross 1 -1 :done)))
      ((:wait :cancel)
       ;; 假设撤单立即生效。这一轮不参与成交，承担等待和撤单代价。
       (let ((r (if (eq a :cancel) -1/10 -1/20)))
         (list (branch :calm 3/4 r '(:flat :calm))
               (branch :toxic 1/4 r '(:flat :toxic)))))
      ((:keep :post)
       ;; 新挂排在队尾，成交概率较低。成交后分正常和逆向两种结果。
       (let* ((p (if (eq a :keep) 4/5 3/5))
              (loss (if bad 4/5 1/10)) (miss (- 1 p)))
         (list (branch :good-fill (* p (- 1 loss)) 1 :done)
               (branch :adverse-fill (* p loss) -2 :done)
               (branch :miss-calm (* miss 1/2) -1/20 '(:live :calm))
               (branch :miss-toxic (* miss 1/2) -1/20 '(:live :toxic))))))))

(defun describe-step (s a)
  (when (member a (list :post :keep)) (format t "  成交概率 ~A，成交后逆向概率 ~A；联合概率取两者乘积。~%" (if (eq a :post) 3/5 4/5) (if (eq (second s) :toxic) 4/5 1/10))))

;;; ===== 贝尔曼递推：把模型的四个接口与求解过程分开 =====
;;; solve 默认展示全部可达状态。可用 :verbose nil 只取返回值。
;;; 缓存的键必须含剩余步数。同样的盘口在最后一轮和开头可能有不同策略。
(defun solve (&key (state *initial*) (steps *horizon*) (gamma *gamma*) (verbose t))
  "依次返回 V、最优行动、所有 (行动 Q) 对和本次计算的策略表。"
  (check-type steps (integer 0 *))
  (assert (and (rationalp gamma) (<= 0 gamma 1)))
  (let ((table (make-hash-table :test #'equal)))
    (labels
        ((say (fmt &rest args)
           (when verbose (apply #'format t fmt args) (terpri)))
         (backup (s k)
           ;; 终止条件优先，防止已经成交或退出后再次结算。
           (let* ((key (list k s)) (old (gethash key table)))
             (when old (return-from backup old))
             (when (or (zerop k) (eq s :done))
               (let ((v (if (eq s :done) 0 (settle s))))
                 (say "终点 ~S，剩余 ~D 步，终值 ~A" s k v)
                 (return-from backup (setf (gethash key table) (list v nil nil)))))
             (let ((best nil) (choice nil) (scores nil))
               (dolist (a (actions s k))
                 (let ((paths (edges s a)) (q 0))
                   ;; 概率必须非负且合计为 1；后继价值先递归算好，再连续打印本行动。
                   (assert (= 1 (reduce #'+ paths :key #'second)))
                   (loop for (event p r next) in paths do
                     (assert (and (rationalp p) (<= 0 p 1)))
                     (when (plusp p) (backup next (1- k))))
                   (say "~%剩 ~D 步，状态 ~S，尝试 ~S" k s a)
                   (when verbose (describe-step s a))
                   (loop for (event p r next) in paths when (plusp p) do
                     (let* ((v (first (backup next (1- k))))
                            (future (* gamma v)) (gain (+ r future))
                            (term (* p gain)))
                       (incf q term)
                       (say "  ~A → ~S：R=~A，γV=~A×~A=~A，合计 ~A"
                            event next r gamma v future gain)
                       (say "    概率 × 合计 = ~A × ~A = ~A；Q 累计 ~A" p gain term q)))
                   (say "  Q(~S)=~A（~,5F）" a q q)
                   (push (list a q) scores)
                   ;; 不能初始化为 0，否则所有行动都亏损时会错误选择空行动。
                   ;; 严格大于才替换，平局保留先列出的合法行动。
                   (when (or (null best) (> q best)) (setf best q choice a))))
               (assert best)
               (say "  状态 ~S，剩 ~D 步：max=~A，argmax=~S" s k best choice)
               (setf (gethash key table) (list best choice (nreverse scores)))))))
      (destructuring-bind (value action qs) (backup state steps)
        (say "~%起点 ~S，时域 ~D，γ=~A" state steps gamma)
        (say "各行动 Q = ~S" qs)
        (say "最优行动 ~S，V=~A（~,6F）" action value value)
        (values value action qs table)))))

;;; ===== 独立核算：沿已选策略从起点向前枚举全部可能路径 =====
;;; 与上面的逆向求值不同，这里不读取任何缓存价值，只读取行动。
;;; 每条路径按概率加权。小例子可穷举，长时域不建议展开所有路径。
(defun forward-check (s k table gamma)
  (let ((amount 0) (mass 0))
    (labels ((walk (x left prob discount)
               (if (or (eq x :done) (zerop left))
                   (progn (incf mass prob)
                          (unless (eq x :done)
                            (incf amount (* prob discount (settle x)))))
                   (let ((a (second (gethash (list left x) table))))
                     (assert (member a (actions x left) :test #'equal))
                     (loop for (event p reward next) in (edges x a)
                           when (plusp p) do
                       (incf amount (* prob p discount reward))
                       (walk next (1- left) (* prob p) (* discount gamma)))))))
      (walk s k 1 1))
    (assert (= mass 1))
    amount))

(declaim (ftype function model-tests))
(defun self-test ()
  ;; 先验证模型特有的手算样例，再检查不同时间范围与折扣条件。
  (model-tests)
  (dolist (g '(0 9/10 1))
    (loop for k from 0 to *horizon* do
      (multiple-value-bind (v a qs policy)
          (solve :steps k :gamma g :verbose nil)
        (when (plusp k)
          (assert (= v (second (assoc a qs :test #'equal))
                       (reduce #'max qs :key #'second))))
        (assert (= v (forward-check *initial* k policy g))))))
  t)

(defun model-tests ()
  (assert (= (second (second (edges *initial* :keep))) 16/25))
  (assert (eq :market (nth-value 1 (solve :steps 1 :verbose nil))))
  (assert (eq :keep (nth-value 1 (solve :state '(:live :calm) :steps 1 :verbose nil))))
  t)
(defun comparison ()
  (dolist (s '((:live :calm) (:live :toxic) (:flat :calm) (:flat :toxic)))
    (loop for k from 1 to 3 do
      (multiple-value-bind (v a) (solve :state s :steps k :verbose nil)
        (format t "~S 剩 ~D 步 → ~A，V=~,5F~%" s k a v)))))
(defun demo ()
  (self-test)
  (format t "~&自测通过。下列 V 和 Q 均为模型内的期望净奖励。~%")
  (solve) (comparison))

(demo)
