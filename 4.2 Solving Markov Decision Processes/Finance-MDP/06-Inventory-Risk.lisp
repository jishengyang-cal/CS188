;;;; 库存风险管理：主动减仓与等待抵消订单  |  Common Lisp · UTF-8 · 无外部依赖
;;;; 运行：sbcl --script 06-Inventory-Risk.lisp
;;;; 交互：加载后调用 (mdp6:demo)，只加载定义可注释末行 (demo)。
;;;; 公开研究背景：https://arxiv.org/abs/1105.3115
;;;; 本文件为自编的有限时域教学模型。参数均为假设，未使用真实行情或校准。
;;;; 时间单位为决策步。价差、成本按 tick 计，数量按单位订单计。
;;;; 金额以 1 单位订单 × 1 tick 为单位。用有理数精确计算，近似小数只供阅读。
;;;; 所有目标统一为最大化净奖励。成本写成负奖励。有限时域默认 γ=1。
(defpackage :mdp6
  (:use :cl)
  (:export :demo :solve :self-test :actions :edges :settle :*initial* :*horizon* :*gamma*))
(in-package :mdp6)

(defparameter *gamma* 1)
(defparameter *horizon* 3)
(defparameter *initial* 3)

;;; 转移分支存放四个量：事件名、条件概率、当步奖励、后继状态。
;;; :done 表示该分支立即结束，奖励已结清。剩余步数归零的未结清状态调用 settle。
(defun branch (event p reward next) (list event p reward next))


;;; 一、这里固定对外报价，只决定主动减仓量，并非重新优化双边报价。
;;; 状态 q 为净库存，可正可负。只允许向零靠近，不能借平仓反向开仓。
;;; 假设存在一张与库存方向相反的被动单，若库存清零则取消它。
(defun actions (q k)
  (declare (ignore k))
  (loop for n from 0 to (abs q) collect n))
(defun settle (q)
  ;; 截止时按更陡的冲击成本强平，绝对数量 m 的成本 m + m²/2。
  (- (+ (abs q) (* 1/2 q q))))
(defun edges (q n)
  (assert (<= 0 n (abs q)))
  (let* ((left (- q (* (signum q) n)))
         ;; 主动减仓 n 的成本 n/2+n²/4；持有一轮承担剩余库存平方风险。
         (cost (+ (* 1/2 n) (* 1/4 n n)))
         (risk (* 1/5 left left))
         (r (- (+ cost risk))))
    (if (zerop left)
        (list (branch :flat 1 r :done))
        ;; 期末以一半概率被动减一单位，假设被动执行无额外成本。
        (list (branch :offset 1/2 r (- left (signum left)))
              (branch :unchanged 1/2 r left)))))

(defun describe-step (s a)
  (format t "  减仓成本 ~A/2 + ~A/4，风险惩罚 ~A/5~%" a (* a a) (expt (- (abs s) a) 2)))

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
  (assert (= (settle -2) -4))
  (assert (= (solve :state 0 :verbose nil) 0))
  (assert (= (solve :state -3 :verbose nil) (solve :state 3 :verbose nil)))
  ;; 剩一步时持有 1 的成本 1/5 + (1/2)(3/2) = 0.95，高于立即平仓 0.75。
  (assert (= (solve :state 1 :steps 1 :verbose nil) -3/4))
  t)
(defun comparison ()
  (dolist (q '(-3 -1 0 1 3))
    (loop for k from 1 to 3 do
      (multiple-value-bind (v n) (solve :state q :steps k :verbose nil)
        (format t "库存 ~D，剩 ~D 步：主动减 ~D，交易后库存 ~D，期望总代价 ~,4F~%"
                q k n (- q (* n (signum q))) (- v))))))
(defun demo ()
  (self-test)
  (format t "~&自测通过。下列 V 和 Q 均为模型内的期望净奖励。~%")
  (solve) (comparison))

(demo)
