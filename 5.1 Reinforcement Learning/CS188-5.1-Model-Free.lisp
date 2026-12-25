;;;; CS188 5.1 | Model-Free | Common Lisp UTF-8 | sbcl --script CS188-5.1-Model-Free.lisp
;;;; 独立文件，无第三方依赖。只加载定义时请注释末行 (demo)。
(defpackage :mf51 (:use :cl) (:export :demo :learn :samples :explore :episode-demo :self-test))
(in-package :mf51)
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
;;; 一、先复现讲义的十样本演示。只在这个小实验中给定 V=(8,7,0)。
;;; 均值更新 μ新 = μ旧 + (目标−μ旧)/n，完全不需要转移概率。
(defun example ()
  (let ((mean 0))
    (loop for next in '(:cool :warm :cool :cool :warm :warm :cool :warm :cool :warm)
          for i from 1 for v = (value-at '(8 7 0) next)
          for target = (+ 2 (* *gamma* v)) do
      (incf mean (/ (- target mean) i))
      (show "演示 ~D：→ ~A，2 + 0.8 × ~D = ~,2F，运行均值 ~,8F~%"
            i next v (decimal target) (decimal mean)))
    (assert (= mean 8))))
;;; 二、完整学习从全零 Q 开始。表格型批量拟合 Q 迭代是本节原理的一种实现。
;;; 每轮固定旧 Q，重读同一批样本。每个状态动作只记录目标均值和样本量。
;;; 不按后继状态建立频数表，也不构造 T 或 R。每轮重置均值和计数。
(defun backup (data old)
  (let ((means (make-array 4 :initial-element 0))
        (counts (make-array 4 :initial-element 0)))
    (loop for (s a next r) in data for i from 1
          for j = (position (list s a) *keys* :test #'equal) do
      (let* ((future
               (if (eq next :overheated)
                   (progn (show "  终点后续价值 0。") 0)
                   (let* ((offset (ecase next (:cool 0) (:warm 2)))
                          (slow (nth offset old)) (fast (nth (1+ offset) old)))
                     (show "  max(~,9F, ~,9F)=~,9F。"
                           (decimal slow) (decimal fast) (decimal (max slow fast)))
                     (max slow fast))))
             (target (+ r (* *gamma* future)))
             (n (incf (aref counts j))) (before (aref means j)))
        (incf (aref means j) (/ (- target before) n))
        (show "样本 ~D ~S，目标=~A+0.8×~,9F=~,9F；均值=~,9F+(~,9F−~,9F)/~D=~,9F~%"
              i (list s a next r) r (decimal future) (decimal target) (decimal before)
              (decimal target) (decimal before) n (decimal (aref means j)))))
    (coerce means 'list)))
(defun learn (&key (data (samples)) (verbose t) (eps 1/1000000) (limit 500))
  "返回 V、策略、Q、轮数。迭代过程中不调用十样本演示。"
  (check-data data) (assert (and (plusp eps) (integerp limit) (plusp limit)))
  (let ((*verbose* verbose) (old '(0 0 0 0)))
    (loop for k from 1 to limit do
      (show "~%【样本目标平均】第 ~D 轮~%" k)
      (let* ((q (backup data old)) (delta (distance q old)))
        (multiple-value-bind (v policy) (maxima q)
          (show "本轮 Q=~S，动作 ~S，ΔQ=~,12F~%" (mapcar #'decimal q) policy (decimal delta))
          (when (< delta eps) (return-from learn (values v policy q k))))
        (setf old q)))
    (error "达到轮数上限，尚未收敛。")))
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
