;;;; CS188 4.3 赛车 MDP | Common Lisp，UTF-8，无第三方依赖
;;;; sbcl --script CS188-4.3-Racecar.lisp
;;;; 加载时自动执行最后一行。若只想定义函数，可注释最后一行。
(defpackage :race43
  (:use :cl)
  (:export :demo :value-iteration :extract-policy :q-iteration :self-test))
(in-package :race43)

;;; 一、模型。每个动作后面列出若干 (概率 即时奖励 后继状态)。
;;; 过热惩罚在进入终点时收取，终点本身没有动作，未来价值为零。
(defparameter *model*
  '((:cool (:slow (1 1 :cool))
           (:fast (1/2 2 :cool) (1/2 2 :warm)))
    (:warm (:slow (1/2 1 :cool) (1/2 1 :warm))
           (:fast (1 -10 :overheated)))
    (:overheated)))
(defparameter *states* (mapcar #'first *model*))
(defparameter *gamma* 4/5) ; 精确表示 0.8。所有运算保留分数，只在打印时舍入。
(defvar *details* t)
(defun decimal (x) (if (typep x 'ratio) (coerce x 'double-float) x))
(defun say (fmt &rest args)
  (when *details* (apply #'format t fmt (mapcar #'decimal args))))
(defun actions (s) (rest (assoc s *model*)))
;;; 表采用关联表，例如 ((:cool . 2) (:warm . 1) (:overheated . 0))。
(defun at (table key)
  (cdr (or (assoc key table) (error "表中没有键 ~S" key))))
(defun tabulate (keys fn)
  (loop for key in keys collect (cons key (funcall fn key))))
(defun best (row)
  "输入一行 (动作 . Q值)，返回两个值，即最大分数和对应动作。平局取首项。"
  ;; 从首个合法动作开始比较，避免全是负数时错误地返回 0。
  (if (null row) (values 0 nil)
      (let ((winner (first row)))
        (dolist (pair (rest row))
          (when (> (cdr pair) (cdr winner)) (setf winner pair)))
        (values (cdr winner) (car winner)))))

;;; 二、共用的期望运算。mode 为 :v 时读取旧 V，为 :q 时从旧 Q 行取最大值。
;;; 只有在已知后继状态后，才能在该状态的动作中取最大值。
(defun continuation (old s mode)
  (ecase mode
    (:v (at old s))
    (:q (let ((row (at old s)))
          (if row
              (progn
                (say "    ~A 的旧 Q：" s)
                (dolist (pair row) (say " ~A=~,10F" (car pair) (cdr pair)))
                (say "，最大值 ~,10F~%" (best row)))
              (say "    ~A 已终止，后续价值为 0~%" s))
          (best row)))))
(defun expected (s action old mode)
  "根据当前动作的全部分支计算一个 Q 值。"
  (say "  ~A / ~A~%" s (first action))
  (let ((total 0))
    (loop for (p r next) in (rest action) do
      (let* ((v (continuation old next mode))
             (future (* *gamma* v))
             (subtotal (+ r future))
             (weighted (* p subtotal)))
        (incf total weighted)
        (say "    → ~A，γV = ~,1F × ~,10F = ~,10F~%" next *gamma* v future)
        (say "    R + γV = ~D + ~,10F = ~,10F~%" r future subtotal)
        (say "    p × 合计 = ~,1F × ~,10F = ~,10F，累计 Q = ~,10F~%"
             p subtotal weighted total)))
    total))
(defun score-row (s old mode)
  (loop for action in (actions s)
        collect (cons (first action) (expected s action old mode))))
(defun choose (s row)
  "显示 max 和 argmax，并返回价值、动作两个值。"
  (multiple-value-bind (v a) (best row)
    (if a
        (progn (say "  ~A 比较" s)
               (dolist (pair row) (say " ~A=~,10F" (car pair) (cdr pair)))
               (say "，max = ~,10F，argmax = ~A~%" v a))
        (say "  ~A 无动作，V = 0~%" s))
    (values v a)))

;;; 三、同步更新。每轮都新建整张表，不能把新算出的 Cool 用于本轮 Warm。
(defun initial (mode)
  (tabulate *states*
    (lambda (s)
      (ecase mode
        (:v 0)
        (:q (loop for a in (actions s) collect (cons (first a) 0)))))))
(defun backup (old mode)
  (tabulate *states*
    (lambda (s)
      (let ((row (score-row s old mode)))
        (ecase mode
          (:v (choose s row)) ; 只存最优分数
          (:q (unless row (say "  ~A 没有 Q 项。~%" s))
              row))))))       ; 保留每个动作的分数
(defun distance (new old mode)
  "计算相邻两轮的最大绝对差。Q 表要遍历每个合法的状态动作对。"
  (loop for s in *states* maximize
    (let ((x (at new s)) (y (at old s)))
      (ecase mode
        (:v (abs (- x y)))
        (:q (loop with d = 0 for (a . v) in x
                  do (setf d (max d (abs (- v (at y a)))))
                  finally (return d)))))))
(defun iterate-table (mode tolerance limit)
  ;; 返回最终表、轮数、最大变化量和是否达到阈值。limit 可用于只看前几轮。
  (assert (and (plusp tolerance) (integerp limit) (plusp limit)))
  (let ((old (initial mode)))
    (say "~%【~A 迭代】第 0 轮 ~S~%" mode old)
    (loop for k from 1 to limit do
      (say "~%【~A 迭代】第 ~D 轮，只读取第 ~D 轮~%" mode k (1- k))
      (let* ((new (backup old mode)) (delta (distance new old mode)))
        (say "  最大绝对变化量 = ~,12F，阈值 = ~,12F~%" delta tolerance)
        (when (or (< delta tolerance) (= k limit))
          (say "  ~A~%" (if (< delta tolerance) "已达到阈值" "已达到轮数上限"))
          (return (values new k delta (< delta tolerance))))
        (setf old new)))))
(defun value-iteration (&key (tolerance 1/1000000) (limit 1000) (verbose t))
  (let ((*details* verbose)) (iterate-table :v tolerance limit)))
(defun q-iteration (&key (tolerance 1/1000000) (limit 1000) (verbose t))
  (let ((*details* verbose)) (iterate-table :q tolerance limit)))

;;; 四、策略提取。V 表需要先做一次前瞻，Q 表可直接逐行取 argmax。
(defun extract-policy (table &key (mode :v) (verbose t))
  (let ((*details* verbose))
    (say "~%【策略提取】从 ~A 表出发~%" mode)
    (tabulate *states*
      (lambda (s)
        (let ((row (ecase mode (:v (score-row s table :v)) (:q (at table s)))))
          (nth-value 1 (choose s row)))))))
(defun project-q (q)
  (tabulate *states* (lambda (s) (best (at q s)))))

;;; 五、检验课文中的中间值、精确不动点和两种算法的逐轮一致性。
(defun self-test ()
  (let ((*details* nil) (v (initial :v)) (q (initial :q))
        (target '((:cool . 8) (:warm . 7) (:overheated . 0)))
        (policy '((:cool . :fast) (:warm . :slow) (:overheated . nil))))
    (dolist (s *states*)
      (dolist (a (actions s))
        (assert (= 1 (loop for e in (rest a) sum (first e))))))
    (loop for k from 1 to 80 do
      (setf v (backup v :v) q (backup q :q))
      (assert (equal v (project-q q)))
      (when (<= k 3)
        (assert (equal (mapcar #'cdr v)
                       (nth (1- k) '((2 1 0) (16/5 11/5 0) (104/25 79/25 0)))))))
    (assert (equal target (backup target :v)))
    (assert (equal policy (extract-policy target :verbose nil)))
    (let ((exact-q '((:cool (:slow . 37/5) (:fast . 8))
                     (:warm (:slow . 7) (:fast . -10)) (:overheated))))
      (assert (equal exact-q (backup exact-q :q)))
      (assert (equal policy (extract-policy exact-q :mode :q :verbose nil))))
    t))
(defun demo (&key (verbose t))
  (self-test)
  (multiple-value-bind (v kv dv okv) (value-iteration :verbose verbose)
    (let ((pv (extract-policy v :verbose verbose)))
      (multiple-value-bind (q kq dq okq) (q-iteration :verbose verbose)
        (let ((pq (extract-policy q :mode :q :verbose verbose)))
          (assert (and okv okq (equal pv pq)))
          (format t "~%【汇总】V 迭代 ~D 轮，Δ=~,10F。Q 迭代 ~D 轮，Δ=~,10F。~%"
                  kv (decimal dv) kq (decimal dq))
          (dolist (s *states*)
            (format t "~A  V≈~,8F" s (decimal (at v s)))
            (dolist (pair (at q s))
              (format t "  Q(~A)≈~,8F" (car pair) (decimal (cdr pair))))
            (format t "  策略 ~A~%" (or (at pv s) "终止")))
          (format t "自测通过。两种方法提取的策略相同。~%"))))))
(demo)
