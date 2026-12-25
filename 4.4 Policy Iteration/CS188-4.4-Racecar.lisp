;;;; CS188 4.4 | 赛车的策略迭代 | Common Lisp，UTF-8，无第三方依赖
;;;; 运行 sbcl --script CS188-4.4-Racecar.lisp
;;;; 若仅加载定义，注释文件最后一行 (demo)。所有分数均为精确有理数。
(defpackage :race44
  (:use :cl)
  (:export :policy-evaluation :policy-improvement :policy-iteration :demo :self-test))
(in-package :race44)

;;; 1. 状态顺序固定。策略 (Cool 的动作 Warm 的动作)，价值 (Cool Warm Overheated)。
;;; 每条分支是 (概率 奖励 后继状态)。进入终点时扣 10，终点未来价值为 0。
(defparameter *gamma* 4/5)
(defparameter *states* '(:cool :warm :overheated))
(defparameter *model*
  '((:cool (:slow (1 1 :cool))
           (:fast (1/2 2 :cool) (1/2 2 :warm)))
    (:warm (:slow (1/2 1 :cool) (1/2 1 :warm))
           (:fast (1 -10 :overheated)))))
(defvar *details* t)
(defun show (fmt &rest args)
  (when *details* (apply #'format t fmt args)))
(defun dec (x) (float x 1d0)) ; 仅用于显示，不参与决策
(defun branches (s a)
  (or (cdr (assoc a (cdr (assoc s *model*))))
      (error "非法动作 ~S / ~S" s a)))
(defun check-policy (pi-list)
  ;; Common Lisp 中 PI 是圆周率常量，策略变量用 pi-list 命名。
  (assert (= 2 (length pi-list)))
  (loop for s in *states* for a in pi-list do (branches s a)))

;;; 2. 计算 Q^π(s,a)。先做一次 a，然后用旧策略的价值表预测后续收益。
;;; 在迭代式评估中 a 被固定，在改进中依次尝试所有合法动作。
(defun action-value (s a v)
  (let ((sum 0))
    (show "  ~A 选择 ~A~%" s a)
    (loop for (p r next) in (branches s a) do
      (let* ((future (nth (position next *states*) v))
             (discount (* *gamma* future))
             (part (* p (+ r discount))))
        (incf sum part)
        (show "    → ~A，γV = 0.8 × ~,10F = ~,10F~%"
              next (dec future) (dec discount))
        (show "    ~A × (~A + ~,10F) = ~,10F，累计 ~,10F~%"
              p r (dec discount) (dec part) (dec sum))))
    sum))

;;; 3. 精确策略评估。令 x=V(Cool)，y=V(Warm)。
;;; 从单位矩阵的一行开始，每个非终点分支在对应列减 γp，右端加 pR。
;;; 输出 (a b r) 代表 a*x + b*y = r。终点即使不占一列也要计入其奖励。
(defun equation (s action)
  (let ((a (if (eq s :cool) 1 0)) (b (if (eq s :warm) 1 0)) (r 0))
    (show "  ~A 固定 ~A，初始行 (~A ~A | 0)~%" s action a b)
    (loop for (p reward next) in (branches s action) do
      (incf r (* p reward))
      (ecase next
        (:cool (decf a (* *gamma* p)))
        (:warm (decf b (* *gamma* p)))
        (:overheated nil))
      (show "    → ~A，pR = ~A × ~A = ~A，γp = ~A，行变为 (~A ~A | ~A)~%"
            next p reward (* p reward) (* *gamma* p) a b r))
    (list a b r)))
(defun exact-evaluation (pi-list)
  ;; 赛车只有两个非终点，直接展示二元高斯消元。γ<1 保证首主元 1−γPcc>0。
  (destructuring-bind (a b r) (equation :cool (first pi-list))
    (destructuring-bind (c d u) (equation :warm (second pi-list))
      (let* ((m (/ c a)) (new-d (- d (* m b))) (new-u (- u (* m r)))
             (y (/ new-u new-d)) (x (/ (- r (* b y)) a)))
        (show "  方程① ~A x + (~A)y = ~A~%  方程② ~A x + (~A)y = ~A~%" a b r c d u)
        (show "  消元倍数 m = (~A) / (~A) = ~A，第二行减 m 倍第一行~%" c a m)
        (show "  y 系数 = ~A − (~A) × (~A) = ~A~%" d m b new-d)
        (show "  右端 = ~A − (~A) × ~A = ~A~%" u m r new-u)
        (show "  y = (~A) / (~A) = ~A~%  x = (~A − (~A) × ~A) / (~A) = ~A~%"
              new-u new-d y r b y a x)
        (list x y 0)))))

;;; 4. 迭代式评估。策略始终固定，两个状态同步读 old，无 max 操作。
(defun sweeps (pi-list eps limit)
  (assert (and (plusp eps) (integerp limit) (plusp limit)))
  (let ((old '(0 0 0)))
    (show "  k=0，初始表 ~S~%" old)
    (loop for k from 1 to limit do
      (show "  内层第 ~D 轮~%" k)
      (let* ((new (list (action-value :cool (first pi-list) old)
                        (action-value :warm (second pi-list) old) 0))
             (delta (loop for x in new for y in old maximize (abs (- x y)))))
        (show "  新表 (~,10F ~,10F 0)，最大绝对变化 ~,12F~%"
              (dec (first new)) (dec (second new)) (dec delta))
        (when (< delta eps)
          (show "  变化量低于阈值 ~A，内层结束。~%" eps)
          (return-from sweeps (values new k delta)))
        (setf old new)))
    (error "内层达到 ~D 轮上限，尚未达到阈值。" limit)))
(defun policy-evaluation (pi-list &key (method :exact) (eps 1/1000000)
                                       (limit 1000) (verbose t))
  "固定策略求价值。:iterative 另返回内层轮数和最后变化量。"
  (check-policy pi-list)
  (let ((*details* verbose))
    (show "【策略评估】~S，方法 ~A~%" pi-list method)
    (ecase method
      (:exact (exact-evaluation pi-list))
      (:iterative (sweeps pi-list eps limit)))))

;;; 5. 改进前先冻结整张旧价值表。即使 Cool 改了，Warm 仍然使用旧表。
(defun policy-improvement (pi-list v &key (verbose t))
  "按旧策略价值做一次前瞻，返回新策略。平局保留原动作。"
  (check-policy pi-list)
  (assert (and (= (length v) 3) (zerop (third v))))
  (let ((*details* verbose))
    (show "【策略改进】~%")
    (loop for s in *states* for old in pi-list collect
      (let* ((slow (action-value s :slow v)) (fast (action-value s :fast v))
             (choice (cond ((> fast slow) :fast) ((> slow fast) :slow) (t old))))
        (show "  ~A 比较 Slow=~,10F 与 Fast=~,10F，旧动作 ~A，新动作 ~A~%"
              s (dec slow) (dec fast) old choice)
        choice))))

;;; 6. 外层循环。先评估，再改进。新旧策略相同才停止。
(defun policy-iteration (&key (initial '(:slow :slow)) (method :exact)
                              (eps 1/1000000) (verbose t))
  "依次返回稳定策略、对应的价值表、外层轮数。"
  (let ((current initial) (*details* verbose))
    (loop for i from 0 below 8 do
      (show "~%第 ~D 轮，π~D = ~S~%" (1+ i) i current)
      (let* ((v (policy-evaluation current :method method :eps eps :verbose verbose))
             (next (policy-improvement current v :verbose verbose)))
        (show "π~D = ~S，策略~A。~%" (1+ i) next
              (if (equal current next) "保持不变" "已改变，重新评估"))
        (when (equal current next)
          ;; 近似评估下，策略暂时稳定可能是假象。用精确评估复核一次。
          (when (eq method :iterative)
            (let ((exact (policy-evaluation current :verbose nil)))
              (unless (equal current (policy-improvement current exact :verbose nil))
                (error "近似策略未通过精确复核，请减小 eps。"))
              (show "精确复核通过，精确价值 ~S。~%" exact)))
          (show "最终策略 ~S，返回价值 (~,10F ~,10F 0)~%"
                current (dec (first v)) (dec (second v)))
          (return-from policy-iteration (values current v (1+ i))))
        (setf current next)))
    (error "外层迭代未稳定。")))

;;; 7. 对四种可能的初始策略分别验证方程残差、误差界和最终策略。
(defun self-test ()
  (let ((*details* nil))
    (assert (equal (policy-evaluation '(:slow :slow) :verbose nil) '(5 5 0)))
    (assert (= 6 (action-value :cool :fast '(5 5 0))))
    (dolist (p '((:slow :slow) (:slow :fast) (:fast :slow) (:fast :fast)))
      (let ((v (policy-evaluation p :verbose nil)))
        (loop for s in *states* for a in p for val in v do
          (assert (= 1 (loop for e in (branches s a) sum (first e))))
          (assert (= val (action-value s a v))))
        (multiple-value-bind (approx k delta)
            (policy-evaluation p :method :iterative :verbose nil)
          (declare (ignore k))
          (loop for x in v for y in approx do
            (assert (<= (abs (- x y)) (* 4 delta))))))
      (dolist (method '(:exact :iterative))
        (multiple-value-bind (policy v n)
            (policy-iteration :initial p :method method :verbose nil)
          (assert (equal policy '(:fast :slow)))
          (when (equal p '(:slow :slow)) (assert (= n 2)))
          (if (eq method :exact) (assert (equal v '(8 7 0)))
              (assert (every (lambda (x y) (< (abs (- x y)) 1/250000)) v '(8 7 0)))))))
    t))
(defun demo ()
  (self-test)
  (format t "自测通过。策略按 Cool、Warm 排列，价值第三项为过热终点。~%方法一：精确消元~%")
  (policy-iteration)
  (format t "~%方法二：固定策略反复更新，阈值 10^-6~%")
  (policy-iteration :method :iterative))
(demo)
