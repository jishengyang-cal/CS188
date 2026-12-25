;;;; CS188 5.2 | 基于模型的学习 | Common Lisp，UTF-8，无外部依赖
;;;; sbcl --script CS188-5.2-Model-Based.lisp
;;;; 课文 https://inst.eecs.berkeley.edu/~cs188/textbook/rl/mbl.html
;;;; 样本 https://inst.eecs.berkeley.edu/~cs188/textbook/assets/images/example-1-episodes.png
;;;; 加载时自动执行演示。只想加载定义时，注释末行 (demo)。
(defpackage :cs188-52
  (:use :cl)
  (:export :demo :self-test :*episodes* :collect-samples :estimate-model
           :plan :transition :reward :action-count :branch-count))
(in-package :cs188-52)

;;; 一、唯一的观测输入。每行四元组依次表示 (当前状态 动作 后继状态 即时奖励)。
;;; 第 1 和第 2 回合确实相同。它们是两次观测，都要计数。
(defparameter *episodes*
  '(((:b :east :c -1) (:c :east :d -1) (:d :exit :x 10))
    ((:b :east :c -1) (:c :east :d -1) (:d :exit :x 10))
    ((:e :north :c -1) (:c :east :d -1) (:d :exit :x 10))
    ((:e :north :c -1) (:c :east :a -1) (:a :exit :x -10))))
(defparameter *states* '(:a :b :c :d :e :x))
(defconstant +gamma+ 1)
(defvar *verbose* t)
(defun note (fmt &rest args)
  (when *verbose* (let ((*print-pretty* nil)) (apply #'format t fmt args))))

;;; 二、按状态动作对、完整分支分别计数。每次重新学习都创建新表。
(defun empty-table () (make-hash-table :test #'equal))
(defstruct stats
  (visits (empty-table))          ; (s a) → 动作总次数
  (counts (empty-table))          ; (s a s') → 分支次数
  (sums (empty-table))            ; (s a s') → 分支奖励总和
  (actions (empty-table)))        ; 状态 → 见过的动作列表
(defun action-count (st s a) (gethash (list s a) (stats-visits st) 0))
(defun branch-count (st s a next) (gethash (list s a next) (stats-counts st) 0))

(defun transition (st s a next)
  "已观察动作下的经验频率。动作从未出现时返回 NIL，未见分支则为 0。"
  (let ((n (action-count st s a)))
    (when (plusp n) (/ (branch-count st s a next) n))))
(defun reward (st s a next)
  "同一分支的平均奖励。分支从未出现时返回 NIL，不把未知当成零。"
  (let ((m (branch-count st s a next)))
    (when (plusp m) (/ (gethash (list s a next) (stats-sums st)) m))))

(defun observe (st s a next r)
  (let* ((key (list s a)) (edge (list s a next))
         (n (incf (gethash key (stats-visits st) 0)))
         (m (incf (gethash edge (stats-counts st) 0)))
         (sum (incf (gethash edge (stats-sums st) 0) r)))
    (pushnew a (gethash s (stats-actions st)))
    (note "  N~S：~D+1=~D，N~S：~D+1=~D~%" key (1- n) n edge (1- m) m)
    (note "  奖励和：~A+(~A)=~A，平均奖励：~A/~D=~A~%" (- sum r) r sum sum m (/ sum m))
    ;; 分母增加后，已见的其他分支的概率也会变化，必须一并更新显示。
    (dolist (dest *states*)
      (let ((k (branch-count st s a dest)))
        (when (plusp k)
          (note "  当前频率 ~S → ~A：~D/~D=~,4F~%" key dest k n (float (/ k n) 1d0)))))))

(defun collect-samples (&optional (episodes *episodes*))
  "按时间顺序处理各回合，返回统计表和逐回合回报。"
  (let ((st (make-stats)) (id 0) (returns nil) (by-start (empty-table)))
    (loop for ep in episodes for i from 1 do
      (assert ep)
      (let* ((start (caar ep)) (current start) (g 0) (factor 1))
        (note "~%【回合 ~D】起点 ~A~%" i start)
        (loop for sample in ep for time from 0 do
          (destructuring-bind (s a next r) sample
            (assert (and (eq s current) (not (eq s :x)) (member s *states*)
                         (member next *states*) (realp r)))
            (note "样本 ~D，t=~D，~S~%" (incf id) time sample)
            (observe st s a next r)
            (note "  累计回报：~A + ~A × (~A) = ~A~%" g factor r (+ g (* factor r)))
            (incf g (* factor r))
            (setf factor (* +gamma+ factor) current next)))
        (assert (eq current :x))
        (push g returns) (push g (gethash start by-start))
        (note "回合 ~D 结束，G=~A~%" i g)))
    (note "~%共 ~D 条样本。~%" id)
    (dolist (s *states*)
      (let ((gs (gethash s by-start)))
        (when gs
          (note "从 ~A 出发：~S，样本均值=~A/~D=~A~%"
                s (reverse gs) (reduce #'+ gs) (length gs) (/ (reduce #'+ gs) (length gs))))))
    (when returns (note "全部回合平均回报=~A/~D=~A~%"
                        (reduce #'+ returns) (length returns) (/ (reduce #'+ returns) (length returns))))
    (values st (nreverse returns))))

;;; 三、由频数构造稀疏经验模型。只纳入有观测支持的动作和分支。
;;; 每行形如 (:C (:EAST (1/4 -1 :A) (3/4 -1 :D)))。
(defun estimate-model (st)
  (note "~%【归一化】每个 (s,a) 都有自己的分母。~%")
  (loop for s in *states* unless (eq s :x) collect
    (let ((actions (reverse (gethash s (stats-actions st)))))
      (unless actions (error "状态 ~A 没有动作样本，不能直接规划。" s))
      (cons s
        (loop for a in actions collect
          (let ((row nil) (total 0))
            (dolist (next *states*)
              (let ((m (branch-count st s a next)))
                (when (plusp m)
                  (let ((p (transition st s a next)) (r (reward st s a next)))
                    (incf total p)
                    (push (list p r next) row)
                    (note "~S：T̂=~D/~D=~,4F，R̂=~A/~D=~A~%"
                          (list s a next) m (action-count st s a) (float p 1d0) (* r m) m r)))))
            (assert (= total 1))
            (note "  ~S 概率和=~A~%" (list s a) total)
            (cons a (nreverse row))))))))

;;; 四、规划。所有状态同步读取旧表，终点价值固定为零。
(defun q-value (s action old)
  (let ((q 0))
    (loop for (p r next) in (cdr action) do
      (let* ((v (nth (position next *states*) old))
             (part (* p (+ r (* +gamma+ v)))))
        (incf q part)
        (note "  ~A / ~A → ~A：~A × (~A + ~A × ~A) = ~A，累计 Q=~A~%"
              s (car action) next p r +gamma+ v part q)))
    q))
(defun plan (model &key (limit 100))
  "返回价值向量、已观察动作下的策略及轮数。γ=1 时不假设任意模型都会收敛。"
  (let ((old (make-list (length *states*) :initial-element 0)))
    (note "~%【同步价值迭代】状态顺序 ~S，V0=~S~%" *states* old)
    (loop for k from 1 to limit do
      (let ((policy nil) (new nil))
        (note "~%第 ~D 轮，读旧表 ~S~%" k old)
        (dolist (s *states*)
          (if (eq s :x)
              (progn (push 0 new) (note "  X 已终止，V=0~%"))
              (let ((best nil) (choice nil))
                (dolist (action (cdr (assoc s model)))
                  (let ((q (q-value s action old)))
                    ;; 初值 NIL，确保全为负分时也正确选择合法动作。
                    (when (or (null best) (> q best))
                      (setf best q choice (car action)))))
                (unless best (error "缺少 ~A 的可用动作" s))
                (push best new) (push (cons s choice) policy)
                (note "  V(~A)=~A，选 ~A~%" s best choice))))
        (setf new (nreverse new) policy (nreverse policy))
        (note "V~D=~S，最大变化=~A~%" k new
              (loop for x in old for y in new maximize (abs (- x y))))
        (when (equal new old) (return-from plan (values new policy k)))
        (setf old new)))
    (error "达到迭代上限，未确认价值稳定。")))

;;; 五、独立核对原图、经验概率、奖励、未知动作和规划结果。
(defun self-test ()
  (let ((*verbose* nil))
    (multiple-value-bind (st gs) (collect-samples)
      (assert (equal gs '(8 8 8 -12)))
      (assert (= (action-count st :c :east) 4))
      (loop for (s a next m p r) in '((:a :exit :x 1 1 -10) (:b :east :c 2 1 -1)
                                     (:c :east :a 1 1/4 -1) (:c :east :d 3 3/4 -1)
                                     (:d :exit :x 3 1 10) (:e :north :c 2 1 -1)) do
        (assert (= m (branch-count st s a next)))
        (assert (= p (transition st s a next)))
        (assert (= r (reward st s a next))))
      (assert (null (transition st :c :west :a)))
      (assert (zerop (transition st :c :east :e)))
      (assert (null (reward st :c :east :e)))
      (multiple-value-bind (v policy k) (plan (estimate-model st))
        (assert (equal v '(-10 3 4 10 3 0)))
        (assert (equal (mapcar #'cdr policy) '(:exit :east :east :exit :north)))
        (assert (= k 4))))
    t))
(defun demo (&key (verbose t))
  (self-test)
  (let ((*verbose* verbose) (*print-pretty* nil))
    (multiple-value-bind (st returns) (collect-samples)
      (multiple-value-bind (v policy k) (plan (estimate-model st))
        (format t "~%【自测通过】各回合回报 ~S~%第 ~D 轮确认稳定，~S 对应 ~S~%"
                returns k *states* v)
        (format t "观测范围内的策略 ~S~%未尝试的动作没有比较依据。~%" policy)
        (values v policy k)))))
(demo)
