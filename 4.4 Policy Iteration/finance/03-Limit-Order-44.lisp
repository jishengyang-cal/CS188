;;;; CS188 4.4 | 限价订单管理 | sbcl --script 03-Limit-Order-44.lisp
;;;; 研究背景 Optimal liquidity-based trading tactics
;;;; https://arxiv.org/abs/1803.05690
;;;; 买入一单位时比较挂单、保留、撤单、等待和主动买入。将订单簿压缩成两种市况，忽略延迟与部分成交。
;;;; 自编离散教学例，参数是假设。每步为一次决策，金额按一单位订单 × 一 tick 计。
;;;; 无限时域，γ=0.8。无第三方依赖。仅需加载定义时可注释最后一行 (demo)。
(defpackage :fin44-3 (:use :cl)
  (:export :demo :initial-policy :policy-evaluation :policy-improvement :policy-iteration :self-test))
(in-package :fin44-3)
;;; 一、金融模型
;;; 状态 (挂单状态 市况)。:live 已挂，:flat 未挂，:toxic 代表逆向选择较强。
;;; 主动买入成本 1。被动成交分为正常赚 1 和成交后价格下跌净亏 3。
;;; 未成交时等待成本 0.3，市况转平稳的概率分别为 0.8 和 0.35。
(defun build ()
  (loop for live in '(:live :flat) append
    (loop for market in '(:calm :toxic) collect
      (let* ((bad (eq market :toxic)) (p (if bad 7/20 4/5))
             (posted (eq live :live))
             ;; 新挂单靠后，正常成交机会低于原单。
             (good (if bad 1/10 (if posted 1/2 3/10)))
             (loss (if bad 1/2 1/20)))
        (flet ((miss (mass status cost)
                 (list (list (* mass p) (- cost) (list status :calm))
                       (list (* mass (- 1 p)) (- cost) (list status :toxic)))))
          (list (list live market)
                (list :market '(1 -1 :done))
                (cons (if posted :cancel :wait)
                      (miss 1 :flat (if posted 7/20 3/10)))
                (append (list (if posted :keep :post)
                              (list good 1 :done) (list loss -3 :done))
                        (miss (- 1 good loss) :live 3/10))))))))
(defparameter *start* '(:live :toxic))
;;; 二、表与模型检查。终点无需放进表，进入终点时奖励已经结清。
;;; 模型每行是 (状态 (动作 (概率 奖励 后继状态) ...) ...)。
;;; 使用 equal 查找列表型状态。0、负数和列表都可以作为动作或状态。
(defparameter *model* (build))
(defparameter *gamma* 4/5)
(defvar *trace-steps* t)
(defun entry (key table)
  (cdr (or (assoc key table :test #'equal) (error "未找到 ~S" key))))
(defun validate ()
  (assert (< 0 *gamma* 1))
  (entry *start* *model*)
  (dolist (row *model*)
    (assert (cdr row))
    (dolist (a (cdr row))
      (assert (= 1 (loop for (p r next) in (cdr a) do
                     (assert (and (<= 0 p 1) (realp r)))
                     (unless (eq next :done) (entry next *model*))
                     sum p))))))
(defun log-step (fmt &rest args)
  ;; 保持内部精确分数。仅打印时将非整数分数转为双精度小数。
  (when *trace-steps*
    (let ((*print-pretty* nil)) (apply #'format t fmt
      (mapcar (lambda (x) (if (typep x 'ratio) (float x 1d0) x)) args)))))
;;; 三、策略表。每项用 (cons 状态 动作) 表示，entry 取动作。
;;; 初始策略采用每行第一个合法动作，平局保留旧动作。
(defun initial-policy ()
  (loop for (s first-action) in *model* collect (cons s (car first-action))))
(defun reward-sum (s a v)
  ;; Q^π(s,a)：只把眼前动作换成 a，后续收益仍使用旧策略价值。
  (let ((q 0))
    (loop for (p r next) in (entry a (entry s *model*)) do
      (let* ((x (if (eq next :done) 0 (entry next v)))
             (discount (* *gamma* x)) (part (* p (+ r discount))))
        (incf q part)
        (log-step "    → ~S，γV=~,2F×~,10F=~,10F；~,5F×(~,5F + ~,10F)=~,10F，累计 ~,10F~%"
                  next *gamma* x discount p r discount part q)))
    q))
(defun fixed-step (policy v)
  ;; 内层始终读取同一张旧表，每个状态只评估指定动作。
  (loop for (s) in *model* for a = (entry s policy) collect
    (progn (log-step "  ~S 固定动作 ~S~%" s a)
           (cons s (reward-sum s a v)))))
(defun gap (x y)
  (loop for (s . v) in x maximize (abs (- v (entry s y)))))
(defun iterative-eval (policy eps limit)
  (let ((v (loop for (s) in *model* collect (cons s 0))))
    (log-step "  初值全为 0，最大变化量阈值 ~,12F~%" eps)
    (loop for k from 1 to limit do
      (log-step "  内层第 ~D 轮~%" k)
      (let* ((new (fixed-step policy v)) (delta (gap new v)))
        (log-step "  Δ = ~,12F~%" delta)
        (when (< delta eps) (return-from iterative-eval (values new k delta)))
        (setf v new)))
    (error "固定策略评估尚未达到阈值。")))

;;; 四、精确评估。构造 n 行 n+1 列的增广矩阵 [I−γP | r]。
;;; 第 i 个未知数就是第 i 个状态的价值。终点价值为 0，无需占列。
(defun linear-eval (policy)
  (let* ((states (mapcar #'car *model*)) (n (length states))
         (m (make-array (list n (1+ n)) :initial-element 0))
         (x (make-array n :initial-element 0)))
    (labels ((row (i)
               (when *trace-steps*
                 (format t "    行 ~D  ~S | ~S~%" i
                         (loop for j below n collect (aref m i j)) (aref m i n)))))
      (log-step "  未知数顺序（从 0 编号）~S~%" states)
      (loop for s in states for i from 0 for a = (entry s policy) do
        (setf (aref m i i) 1)
        (log-step "  状态 ~S，固定 ~S，从单位矩阵开始~%" s a)
        (loop for (p r next) in (entry a (entry s *model*)) do
          (incf (aref m i n) (* p r))
          (log-step "    → ~S，右端加 pR = ~,5F × ~,5F = ~,7F~%" next p r (* p r))
          (if (eq next :done)
              (log-step "    终点未来价值为零，仅计奖励。~%")
              (let ((j (position next states :test #'equal)))
                (decf (aref m i j) (* *gamma* p))
                (log-step "    第 ~D 列减 γp = ~,3F × ~,5F = ~,7F~%" j *gamma* p (* *gamma* p))))
          (row i)))
      ;; γ<1 且转移概率非负、行和至多为 1，系数矩阵严格行对角占优。
      ;; 精确有理数高斯消元，不做浮点舍入。
      (loop for j below n do
        (assert (not (zerop (aref m j j))))
        (loop for i from (1+ j) below n unless (zerop (aref m i j)) do
          (let ((ratio (/ (aref m i j) (aref m j j))))
            (when *trace-steps*
              (format t "  消元 R~D ← R~D − (~S) × R~D~%" i i ratio j))
            (loop for k from j to n do (decf (aref m i k) (* ratio (aref m j k))))
            (row i))))
      ;; 从最后一行向上回代。
      (loop for i downfrom (1- n) to 0 do
        (let ((rhs (aref m i n)))
          (loop for j from (1+ i) below n unless (zerop (aref m i j)) do
            (decf rhs (* (aref m i j) (aref x j)))
            (when *trace-steps*
              (format t "  行 ~D 右端减 (~S)×(~S)，余 ~S~%" i (aref m i j) (aref x j) rhs)))
          (setf (aref x i) (/ rhs (aref m i i)))
          (when *trace-steps*
            (format t "  回代 V(~S) = (~S)/(~S) = ~S ≈ ~,9F~%"
                    (nth i states) rhs (aref m i i) (aref x i) (float (aref x i) 1d0)))))
      (mapcar #'cons states (coerce x 'list)))))
(defun policy-evaluation (policy &key (method :exact) (eps 1/1000000) (limit 1000) (verbose t))
  "固定策略。精确法返回价值表，迭代法另返回内层轮数和最后的变化量。"
  (validate)
  (assert (and (plusp eps) (integerp limit) (plusp limit)))
  (let ((*trace-steps* verbose))
    (log-step "【策略评估 ~A】~%" method)
    (ecase method
      (:exact (linear-eval policy))
      (:iterative (iterative-eval policy eps limit)))))

;;; 五、策略改进。先计算旧动作分数，再逐一尝试替代动作。
;;; 所有状态共享冻结的 V^π，不把刚改进的动作写入旧表。
(defun policy-improvement (policy v &key (verbose t))
  (let ((*trace-steps* verbose))
    (log-step "【策略改进】~%")
    (loop for (s . choices) in *model* for old = (entry s policy) collect
      (let ((winner old) (top nil))
        (dolist (a (cons old (remove old (mapcar #'car choices) :test #'equal)))
          (log-step "  状态 ~S，试行动作 ~S~%" s a)
          (let ((q (reward-sum s a v)))
            (log-step "    Q = ~,10F~%" q)
            (when (or (null top) (> q top)) (setf top q winner a))))
        (log-step "  选择 ~S：旧动作 ~S → 新动作 ~S，最高 Q=~,10F~%" s old winner top)
        (cons s winner)))))
(defun policy-iteration (&key (initial (initial-policy)) (method :exact)
                              (eps 1/1000000) (verbose t))
  "外层循环。返回稳定策略、对应价值、轮数。迭代式方法的价值为近似值。"
  (let ((p initial) (*trace-steps* verbose) (seen nil))
    (loop for i from 1 do
      (when (member p seen :test #'equal) (error "策略形成循环，请提高评估精度。"))
      (push p seen)
      (log-step "~%外层第 ~D 轮，策略 ~S~%" i p)
      (let* ((v (policy-evaluation p :method method :eps eps :verbose verbose))
             (next (policy-improvement p v :verbose verbose)))
        (log-step "  起点 ~S，当前 V=~,9F，动作 ~S → ~S~%"
                  *start* (entry *start* v) (entry *start* p) (entry *start* next))
        (when (equal p next)
          ;; 近似法可能在价值精度不足时提前稳定，所以用精确值再做一次改进。
          (let* ((*trace-steps* nil) (exact (linear-eval p)))
            (assert (equal p (policy-improvement p exact :verbose nil)))
            (assert (zerop (gap exact (fixed-step p exact)))))
          (log-step "  策略稳定，精确复核通过。~%")
          (return (values p v i)))
        (setf p next)))))
(defun self-test ()
  ;; 从每行首动作及末动作开始，检查两套初值的精确解和近似解。
  (let ((*trace-steps* nil) (reference nil))
    (dolist (start (list (initial-policy)
                         (loop for (s . actions) in *model* collect (cons s (caar (last actions))))))
      (multiple-value-bind (p v) (policy-iteration :initial start :verbose nil)
        (when reference (assert (zerop (gap reference v))))
        (setf reference v)
        (multiple-value-bind (q w)
            (policy-iteration :initial start :method :iterative :verbose nil)
          (assert (equal p q))
          (assert (<= (gap v w) (* 1/1000000 (/ *gamma* (- 1 *gamma*))))))))
    t))
(defun demo (&key (verbose t))
  (self-test)
  (multiple-value-bind (p v n) (policy-iteration :verbose verbose)
    (multiple-value-bind (q w k) (policy-iteration :method :iterative :verbose verbose)
      (assert (equal p q))
      (let ((*print-pretty* nil))
        (format t "~%【核对】精确法 ~D 轮，迭代法 ~D 轮，最大价值差 ~,10F~%" n k (float (gap v w) 1d0))
        (loop for (s . a) in p do
          (format t "  ~S  动作 ~S  V=~S ≈ ~,9F~%" s a (entry s v) (float (entry s v) 1d0)))
        
        (format t "起点 ~S  动作 ~S  V≈~,9F~%" *start* (entry *start* p) (float (entry *start* v) 1d0))))))
(demo)
