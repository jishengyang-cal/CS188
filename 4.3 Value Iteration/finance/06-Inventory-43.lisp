;;;; CS188 4.3 | 库存风险管理 | sbcl --script 06-Inventory-43.lisp
;;;; 研究背景 Dealing with the Inventory Risk. A solution to the market making problem
;;;; https://arxiv.org/abs/1105.3115
;;;; 固定被动报价，只优化主动减仓量。以二次风险成本近似库存风险，原论文研究的是库存约束下的做市报价。
;;;; 自编离散教学例，参数是假设。每步为一次决策，金额按一单位订单 × 一 tick 计。
;;;; 无限时域，γ=0.8。无第三方依赖。仅需加载定义时可注释最后一行 (demo)。
(defpackage :fin43-6 (:use :cl)
  (:export :demo :value-iteration :q-iteration :extract-policy :self-test))
(in-package :fin43-6)
;;; 一、金融模型
;;; 净库存 q 可正可负，0 表示完成。每步主动减少 n 单位，不能反手。
;;; 主动冲击 0.4 n²，主动交易后的敞口风险 0.2 m²，m 是剩余绝对库存。
;;; 若仍有库存，概率 0.4 被动成交一单位并赚 0.25，概率 0.6 无成交。
(defun build ()
  (loop for q from -3 to 3 unless (zerop q) collect
    (cons q
      (loop for n from 0 to (min 2 (abs q)) collect
        (let* ((m (- (abs q) n)) (r (- (+ (* 2/5 n n) (* 1/5 m m)))))
          (if (zerop m) (list n (list 1 r :done))
              (list n (list 2/5 (+ r 1/4)
                            (if (= m 1) :done (* (signum q) (1- m))))
                      (list 3/5 r (* (signum q) m)))))))))
(defparameter *start* 3)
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
(defun best (pairs)
  ;; 每行是 ((动作 . 分数) ...)。用首项初始化，避免所有分数为负时误选 0。
  ;; 若完全并列，按模型里的动作顺序取第一项。
  (let ((top (car pairs)))
    (dolist (item (cdr pairs))
      (when (> (cdr item) (cdr top)) (setf top item)))
    (values (cdr top) (car top))))
(defun future (next table mode)
  ;; V 模式直接查表。Q 模式先观察实际后继状态，再选择该状态的最佳动作。
  (if (eq next :done) 0
      (ecase mode
        (:v (entry next table))
        (:q (let ((row (entry next table)))
              (log-step "    后继 ~S 的旧 Q：" next)
              (dolist (pair row) (log-step " ~S=~,9F" (car pair) (cdr pair)))
              (log-step "，最大值 ~,9F~%" (best row))
              (best row))))))
(defun scores (state old mode)
  ;; 按动作汇总。即使两条分支都到 :done，也要分别计算各自的奖励。
  (loop for (a . branches) in (entry state *model*) collect
    (let ((q 0))
      (log-step "  状态 ~S，试行动作 ~S~%" state a)
      (loop for (p r next) in branches do
        (let* ((v (future next old mode)) (discount (* *gamma* v))
               (total (+ r discount)) (part (* p total)))
          (incf q part)
          (log-step "    → ~S，γV = ~,4F × ~,9F = ~,9F~%" next *gamma* v discount)
          (log-step "    R + γV = ~,6F + ~,9F = ~,9F~%" r discount total)
          (log-step "    p × 合计 = ~,6F × ~,9F = ~,9F，累计 Q = ~,9F~%"
                    p total part q)))
      (cons a q))))

;;; 三、同步迭代。V 只保留每个状态的最大值，Q 保留所有动作的分数。
(defun zeros (mode)
  (loop for (s . actions) in *model* collect
    (cons s (ecase mode (:v 0) (:q (loop for a in actions collect (cons (car a) 0)))))))
(defun backup (old mode)
  (loop for (s) in *model* collect
    (let ((row (scores s old mode)))
      (multiple-value-bind (v a) (best row)
        (log-step "  ~S 本轮最大值 ~,9F，对应动作 ~S~%" s v a)
        (cons s (if (eq mode :v) v row))))))
(defun gap (x y mode)
  ;; Q 的最大变化量要检查所有动作，包括没有被选中的动作。
  (loop for (s . item) in x maximize
    (let ((other (entry s y)))
      (if (eq mode :v) (abs (- item other))
          (loop for (a . v) in item maximize (abs (- v (entry a other))))))))
(defun iterate-values (mode eps limit verbose)
  (validate)
  (assert (and (plusp eps) (integerp limit) (plusp limit)))
  (let ((old (zeros mode)) (*trace-steps* verbose))
    (log-step "~%【~A】第 0 轮，全部初始化为 0。~%" mode)
    (loop for k from 1 to limit do
      (log-step "~%【~A】第 ~D 轮，读取第 ~D 轮~%" mode k (1- k))
      (let* ((new (backup old mode)) (delta (gap new old mode)))
        (log-step "最大变化量 ~,12F，阈值 ~,12F~%" delta eps)
        (when (or (< delta eps) (= k limit))
          (log-step "~A~%" (if (< delta eps) "达到阈值" "达到轮数上限"))
          (return (values new k delta (< delta eps))))
        (setf old new)))))
(defun value-iteration (&key (eps 1/1000000) (limit 500) (verbose t))
  (iterate-values :v eps limit verbose))
(defun q-iteration (&key (eps 1/1000000) (limit 500) (verbose t))
  (iterate-values :q eps limit verbose))

;;; 四、策略提取。给 V 表做一次前瞻，或从 Q 表逐行找 argmax。
(defun extract-policy (table mode &key (verbose t))
  (let ((*trace-steps* verbose))
    (log-step "~%【从 ~A 提取策略】~%" mode)
    (loop for (s . item) in table collect
      (let ((row (ecase mode (:v (scores s table :v)) (:q item))))
        (log-step "  状态 ~S，比较" s)
        (dolist (pair row) (log-step " ~S=~,9F" (car pair) (cdr pair)))
        (log-step "，选择 ~S~%" (nth-value 1 (best row)))
        (cons s (nth-value 1 (best row)))))))
(defun project (q)
  (loop for (s . row) in q collect (cons s (best row))))
(defun self-test ()
  ;; 用同一初值同步迭代，精确检查 V_k(s) = max_a Q_k(s,a)。
  (validate)
  (let ((*trace-steps* nil) (v (zeros :v)) (q (zeros :q)))
    (dotimes (i 80)
      (setf v (backup v :v) q (backup q :q))
      (assert (equal v (project q)))))
  t)
(defun demo (&key (verbose t))
  (self-test)
  (multiple-value-bind (v kv dv cv) (value-iteration :verbose verbose)
    (let ((pv (extract-policy v :v :verbose verbose)))
      (multiple-value-bind (q kq dq cq) (q-iteration :verbose verbose)
        (let ((pq (extract-policy q :q :verbose verbose)) (*trace-steps* nil))
          (assert (and cv cq (equal pv pq)))
          ;; 在返回的两张表上各多算一轮，检查贝尔曼残差。
          (assert (< (gap (backup v :v) v :v) 1/1000000))
          (assert (< (gap (backup q :q) q :q) 1/1000000))
          (format t "~%【汇总】V ~D 轮 Δ=~,10F，Q ~D 轮 Δ=~,10F~%"
                  kv (float dv 1d0) kq (float dq 1d0))
          (loop for (s . val) in v do
            (format t "~S  V≈~,8F  最佳动作 ~S~%" s (float val 1d0) (entry s pv)))
          ;; Q 的误差不超过 γΔ/(1−γ)。最佳与次佳分差大于两倍误差，
          ;; 即可确认近似求解的舍入前结果足以判定动作。单动作状态无需比较。
          (let ((bound (/ (* *gamma* dq) (- 1 *gamma*))))
            (loop for (s . row) in q when (cdr row) do
              (let* ((ranked (sort (mapcar #'cdr row) #'>))
                     (margin (- (first ranked) (second ranked))))
                (assert (> margin (* 2 bound)))
                (format t "状态 ~S  最佳与次佳之差 ~,9F > 两倍误差上界 ~,9F~%"
                        s (float margin 1d0) (float (* 2 bound) 1d0)))))
          
          (format t "起点 ~S  动作 ~S  V≈~,8F~%" *start* (entry *start* pv)
                  (float (entry *start* v) 1d0)))))))
(demo)
