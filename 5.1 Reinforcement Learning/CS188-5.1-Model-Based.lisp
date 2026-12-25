;;;; CS188 5.1 | Model-Based | Common Lisp UTF-8 | sbcl --script CS188-5.1-Model-Based.lisp
;;;; 独立文件，无第三方依赖。只加载定义时请注释末行 (demo)。
(defpackage :mb51 (:use :cl) (:export :demo :learn :samples :explore :episode-demo :self-test))
(in-package :mb51)
(defparameter *gamma* 4/5)
(defparameter *keys* '((:cool :slow) (:cool :fast) (:warm :slow) (:warm :fast)))
(defvar *verbose* t)
(defun show (fmt &rest args)
  (when *verbose* (let ((*print-pretty* nil)) (apply #'format t fmt args))))
(defun decimal (x) (float x 1d0))
(defun value-at (v s) (ecase s (:cool (first v)) (:warm (second v)) (:overheated 0)))
(defun samples ()
  ;; 教学数据发生器。复现讲义的六组观测次数，生成分组转移记录。
  ;; 这些记录从多个起点取得，不能拼成一个连续回合。学习器只接收四元组。
  (loop for (n s a next r) in '((100 :cool :slow :cool 1)
                                (48 :cool :fast :cool 2)
                                (52 :cool :fast :warm 2)
                                (55 :warm :slow :cool 1)
                                (45 :warm :slow :warm 1)
                                (10 :warm :fast :overheated -10))
        append (loop repeat n collect (list s a next r))))
(defun episode-demo ()
  ;; 与批量数据分开。实际回报只计算这条轨迹，不能预先对分支求平均。
  (let ((g 0) (plain 0) (factor 1) (current :cool))
    (loop for (s a next r) in '((:cool :fast :warm 2) (:warm :slow :cool 1)
                                 (:cool :fast :cool 2) (:cool :fast :warm 2)
                                 (:warm :fast :overheated -10))
          for k from 0 do
      (assert (eq current s))
      (incf plain r) (incf g (* factor r))
      (show "t=~D ~S，γ^t×r=~,4F×~D=~,4F，累计 ~,4F~%"
            k (list s a next r) (decimal factor) r (decimal (* factor r)) (decimal g))
      (setf current next) (setf factor (* factor *gamma*)))
    (assert (and (= plain -3) (= g 126/125) (eq current :overheated)))
    (show "未折扣 ~D，折扣后 ~,3F~%" plain (decimal g)) g))
(defun check-data (data)
  (dolist (row data)
    (destructuring-bind (s a next r) row
      (assert (and (member (list s a) *keys* :test #'equal)
                   (member next '(:cool :warm :overheated)) (realp r)))))
  (dolist (key *keys*)
    (unless (find key data :key (lambda (x) (subseq x 0 2)) :test #'equal)
      (error "缺少 ~S 的样本，请继续探索。" key))))
(defun maxima (q)
  ;; 四项依次为冷慢、冷快、温慢、温快。终点无动作，未来价值始终为 0。
  (destructuring-bind (cs cf ws wf) q
    (values (list (max cs cf) (max ws wf) 0)
            (list (if (>= cs cf) :slow :fast) (if (>= ws wf) :slow :fast)))))
(defun distance (x y) (loop for a in x for b in y maximize (abs (- a b))))

;;; 可选的在线采样实验。环境私有的随机转移规则只用于产生反馈。
;;; 学习器 learn 只看到返回的四元组。每个回合从 Cool 开始。
(defun explore (&key (episodes 100) (max-steps 40) (verbose nil))
  "等概率探索，返回按时间顺序收集的样本。过热或达到步数上限时重置。"
  (let ((data nil) (*verbose* verbose))
    (dotimes (ep episodes)
      (let ((s :cool))
        (loop for k below max-steps do
          (let* ((a (if (zerop (random 2)) :slow :fast))
                 (next (cond ((and (eq s :warm) (eq a :fast)) :overheated)
                             ((and (eq s :cool) (eq a :slow)) :cool)
                             ((zerop (random 2)) :cool) (t :warm)))
                 (r (cond ((eq next :overheated) -10) ((eq a :slow) 1) (t 2))))
            (push (list s a next r) data)
            (show "回合 ~D，步 ~D：~S~%" (1+ ep) k (car data))
            (when (eq next :overheated) (return))
            (setf s next)))))
    (nreverse data)))
;;; 一、先估计模型。统计时不读取数据发生器中的次数或真实转移概率。
(defun estimate (data)
  (let ((visits (make-hash-table :test 'equal)) ; N(s,a)
        (counts (make-hash-table :test 'equal)) ; N(s,a,s')
        (sums (make-hash-table :test 'equal)))  ; 对应分支的奖励和
    (loop for (s a next r) in data for i from 1
          for key = (list s a) for edge = (list s a next) do
      (incf (gethash key visits 0))
      (incf (gethash edge counts 0))
      (incf (gethash edge sums 0) r)
      (show "样本 ~D ~S，动作次数 ~D，分支次数 ~D，奖励和 ~A~%"
            i (list s a next r) (gethash key visits) (gethash edge counts) (gethash edge sums)))
    ;; 返回关联表，每行的键是 (s a)，每条分支为 (概率 平均奖励 后继状态)。
    (loop for key in *keys* for n = (gethash key visits) collect
      (let ((branches
              (loop for next in '(:cool :warm :overheated)
                    for edge = (append key (list next))
                    for m = (gethash edge counts 0) when (plusp m) collect
                (let* ((sum (gethash edge sums)) (p (/ m n)) (r (/ sum m)))
                  (show "~S → ~A，T̂=~D/~D=~,5F，R̂=~A/~D=~,5F~%"
                        key next m n (decimal p) sum m (decimal r))
                  (list p r next)))))
        (assert (= 1 (loop for b in branches sum (first b))))
        (cons key branches)))))
;;; 二、只用估计出的模型做规划。每次完整计算后才替换旧表。
(defun backup (model v)
  (loop for (key . branches) in model collect
    (let ((q 0))
      (show "  动作 ~S~%" key)
      (loop for (p r next) in branches do
        (let* ((x (value-at v next)) (part (* p (+ r (* *gamma* x)))))
          (incf q part)
          (show "    → ~A：~,4F × (~,4F + 0.8 × ~,10F) = ~,10F，累计 ~,10F~%"
                next (decimal p) (decimal r) (decimal x) (decimal part) (decimal q))))
      q)))
(defun learn (&key (data (samples)) (verbose t) (eps 1/1000000) (limit 500))
  "返回 V、策略、最后一轮 Q、轮数、估计模型。"
  (check-data data) (assert (and (plusp eps) (integerp limit) (plusp limit)))
  (let* ((*verbose* verbose) (model (estimate data)) (old '(0 0 0)))
    (loop for k from 1 to limit do
      (show "~%【价值迭代】第 ~D 轮~%" k)
      (let ((q (backup model old)))
        (multiple-value-bind (v policy) (maxima q)
          (let ((delta (distance v old)))
            (show "逐状态取最大值 V=~S，动作 ~S，ΔV=~,12F~%"
                  (mapcar #'decimal v) policy (decimal delta))
            (when (< delta eps) (return-from learn (values v policy q k model)))
            (setf old v)))))
    (error "达到轮数上限，尚未收敛。")))
(defun example ()
  (let* ((*verbose* nil) (model (estimate (samples)))
         (q1 (backup model '(0 0 0))) (q2 (backup model (maxima q1))))
    (assert (equal q1 '(1 2 1 -10)))
    (assert (= (second q2) 398/125))))
;;; 三、测试只在求解后对比已知答案，学习器无法读取答案。
(defun self-test ()
  (let ((*verbose* nil))
    (episode-demo) (example)
    (multiple-value-bind (v policy q) (learn :verbose nil)
      (assert (equal policy '(:fast :slow)))
      (assert (equal v (maxima q)))
      ;; 由样本手算，C−W=1/(1+0.8×0.07)，W=5+2.2(C−W)。
      (let* ((diff 125/132) (w (+ 5 (* 11/5 diff))))
        (assert (< (distance v (list (+ w diff) w 0)) 1/250000)))
      ;; 改变样本排列顺序后结果应保持不变。
      (assert (equal v (learn :data (reverse (samples)) :verbose nil))))
    t))
(defun demo (&key (verbose t))
  (self-test)
  (let ((*verbose* verbose) (*print-pretty* nil))
    (show "【五步回合】~%") (episode-demo) (example)
    (show "~%【完整学习】310 条分组转移记录，初始价值全为 0。~%")
    (multiple-value-bind (v policy q k) (learn :verbose verbose)
      (format t "~%【汇总】自测通过，~D 轮达到阈值。~%" k)
      (loop for key in *keys* for score in q do
        (format t "Q~S ≈ ~,9F~%" key (decimal score)))
      (format t "V(Cool)≈~,9F，V(Warm)≈~,9F，V(Overheated)=0~%策略 ~S~%"
              (decimal (first v)) (decimal (second v)) policy))))
(demo)
