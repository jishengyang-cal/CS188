;;;; 弧一致性与 AC-3 / Arc consistency and propagation
;;;; (load "ac3.lisp")
;;;; (filtering:ac3-demo)
(load (merge-pathnames "forward-checking.lisp" *load-truename*))
(in-package :filtering)

;;; 支持值 / Support
;; 试着运行 (filtering:supported-p :blue '(:red :green :blue))。
;; 左边想选蓝，右边只要能选红就已经足够。SOME 遇到第一个满足条件的颜色就返回真。
;; 把右边改成 '(:blue) 后，没有任何颜色能与左边的蓝搭配，结果为 NIL。

;; 右侧存在一个不同色就够了。SOME stops at the first supporting color.
(defun supported-p (color right)
  (some (lambda (other) (not (eq color other))) right))

(defun support-demo ()
  (let ((d (after-q)))
    (list (supported-p :blue (domain :v d))    ; T，V 有红或绿
          (supported-p :blue (domain :sa d))   ; NIL，SA 只有蓝
          (supported-p :red (domain :sa d))))) ; T，红可以配蓝

;;; 有向弧与弧一致性 / Arc consistency
;; 弧 X → Y 的方向决定检查谁。EVERY 要求 X 的每个值都能在 Y 找到支持。
;; SA 只剩蓝，V 有三色。SA → V 通过，因为 V 可选红。V → SA 失败，因为 V 的蓝没有支持。
;; (filtering:arc-demo) 返回 (:SA->V T :V->SA NIL)。此处只判断，不修改数据。

;; EVERY 对应“每个左值”，SUPPORTED-P 对应“存在一个右值”。
;; This predicate inspects one direction without changing the domains.
(defun arc-consistent-p (x y domains)
  (every (lambda (v) (supported-p v (domain y domains))) (domain x domains)))

(defun arc-demo ()
  (let ((d (after-q)))
    (list :sa->v (arc-consistent-p :sa :v d)
          :v->sa (arc-consistent-p :v :sa d))))

;;; 修订单条弧 / REVISE
;; REVISE 把上面的判断变成实际删除操作。先收集所有有支持的值，再一次替换左侧的表尾。
;; 例如 V → SA 检查完后，V 的行从 (:V :RED :GREEN :BLUE) 变成 (:V :RED :GREEN)。
;; 函数返回两个值：是否删过值，以及实际比较了多少对颜色。NIL 表示本轮没变，是否无解要另查空域。
;; 本函数会修改传入的表，因此 AC3 在入口处复制它。

;; 只更新左侧。第二个返回值统计实际比较次数，供复杂度练习使用。
;; Change only X. Return a change flag and the number of color comparisons.
(defun revise (x y domains)
  (let* ((row (assoc x domains))
         (left (domain x domains))
         (right (domain y domains))
         (checks 0)
         (kept (loop for color in left
                     when (some (lambda (other)
                                  (incf checks)
                                  (not (eq color other))) right)
                       collect color))
         (changed (not (equal kept left))))
    (when changed (setf (rest row) kept))
    (values changed checks)))

(defun revise-demo ()
  (let ((d (after-q)))
    (format t "~&SA -> V changed: ~S~%" (revise :sa :v d))
    (format t "V -> SA changed: ~S~%" (revise :v :sa d))
    (domain :v d)))

;;; 弧队列与重新入队 / Arc queue and propagation
;; 四条无向边拆成八条弧。POP 从队首取任务，APPEND 在队尾补回受影响的任务。
;; 第 2 步 V 丢了蓝色，所有依赖 V 的检查都可能过期。NSW → V 还在队列，SA → V 已取出。
;; 运行 (filtering:queue-demo)，看最后一项是否为 (:SA :V)。用 EQUAL 比较弧内的地区名。

;; 依笔记顺序列出前向检查后仍存在的边。Order determines the trace.
(defparameter *remaining-edges* '((:sa :v) (:sa :nsw) (:sa :nt) (:v :nsw)))

(defun arcs (edges)
  (loop for (x y) in edges append (list (list x y) (list y x))))

(defun requeue (queue changed all-arcs)
  ;; 重新检查所有指向 changed 的弧，队列中已有的弧只保留一次。
  ;; Follow the notes, including the reverse arc.
  (dolist (arc all-arcs queue)
    (when (and (eq (second arc) changed) (not (member arc queue :test #'equal)))
      (setf queue (append queue (list arc))))))

(defun queue-demo ()
  (let* ((all (arcs *remaining-edges*))
         (queue (copy-list all))
         (d (after-q)))
    (dotimes (step 2)
      (destructuring-bind (x y) (pop queue)
        (when (revise x y d) (setf queue (requeue queue x all)))))
    queue))

;;; AC-3 传播与两种停止条件 / AC-3 and termination
;; 运行 (filtering:ac3-demo)，沿着日志读每一轮的左侧值域，箭头右侧只提供支持。
;; 第 2 步 V 删蓝，第 4 步 NSW 删蓝。第 5 步 SA → NT 时两地都只剩蓝，SA 的值域变空。
;; 此时返回 NIL，当前分支失败。若队列先清空则返回 T，表示所有弧都通过，完整解仍需另行判断。
;; 用 (multiple-value-list (filtering:ac3-demo)) 同时查看状态、域表、出队次数和比较次数。

;; 返回成功标志、过滤后的值域、取弧次数和颜色比较次数。
;; Work on a copy so failure leaves the caller's domains intact.
(defun ac3 (domains edges &key (trace nil))
  (let* ((d (copy-tree domains)) (all (arcs edges)) (queue (copy-list all))
         (steps 0) (checks 0))
    (when (some (lambda (row) (null (rest row))) d)
      (return-from ac3 (values nil d 0 0)))
    (loop while queue do
      (destructuring-bind (x y) (pop queue)
        (let ((before (domain x d)))
          (multiple-value-bind (changed comparisons) (revise x y d)
            (incf steps)
            (incf checks comparisons)
            (when trace
              (format t "~&~D. ~A -> ~A: ~S => ~S~%" steps x y before (domain x d)))
            (when changed
              ;; 空值域意味着当前分支失败。An empty domain proves failure.
              (unless (domain x d) (return-from ac3 (values nil d steps checks)))
              (setf queue (requeue queue x all)))))))
    ;; 队列耗尽意味着弧一致，仍可能没有全局解。See the triangle example.
    (values t d steps checks)))

(defun ac3-demo ()
  (ac3 (after-q) *remaining-edges* :trace t))

;;; 回溯与值域恢复 / Restoring domains
;; 回溯要恢复被删的候选。保存 WA 选红之后的表，再试 Q 选绿。失败时丢弃这个分支的副本。
;; 此时 NT 和 SA 都恢复为绿、蓝，因为 WA 选红的限制仍然有效。Q 与 WA 不相邻，所以可改选红。
;; (filtering:restore-demo) 逐个验证笔记中的六地着色。这里用已知答案练习恢复，不枚举所有解。

(defun restore-demo ()
  ;; 保留 WA 已选红时的快照。Both branches start from the same snapshot.
  (let ((saved (after-wa)))
    (assert (not (ac3 (forward saved :q :green) *remaining-edges*)))
    (format t "~&Restored after Q=GREEN failed: ~S~%" saved)
    (let ((remaining (forward saved :q :red)))
      ;; 按笔记的解逐个赋值，每次检查颜色还在当前值域内。
      ;; Replay the published coloring and check each choice before committing it.
      (dolist (choice '((:nt :green) (:sa :blue) (:nsw :green) (:v :red)))
        (setf remaining (forward remaining (first choice) (second choice))))
      (assert (null remaining))
      '((:wa :red) (:q :red) (:nt :green) (:sa :blue) (:nsw :green) (:v :red)))))

;;; AC-3 的复杂度 / Counting comparisons
;; 一次修订最多对比 d² 对颜色。每条弧初查一次，右端每缩小一次最多再入队一次，共至多 d+1 次。
;; 因此颜色比较次数的宽松上界是 e(d+1)d²，量级 O(e·d³)。本例 e=8、d=3，上界 288。
;; (filtering:complexity-demo) 实际只取出 5 条弧、比较 8 次，因为支持一旦找到就停止，而且提前发现空域。
;; 这里仅统计约束判断。列表查找、复制和排队也需要时间。

(defun complexity-demo ()
  ;; e 条有向弧，每条初查一次，右侧至多删 d 次，每次至多对比 d² 对颜色。
  ;; Count constraint checks only. Linear list operations add queue overhead.
  (let* ((domains (after-q)) (edges *remaining-edges*)
         (e (length (arcs edges)))
         (d (loop for row in domains maximize (length (rest row)))))
    (multiple-value-bind (ok filtered steps checks) (ac3 domains edges)
      (declare (ignore ok filtered))
      (list :arcs e :max-domain d :pops steps :checks checks
            :loose-upper-bound (* e (1+ d) d d)))))

;;; 自测 X 与 Y / Two directed arcs
;; 先预测再运行 (filtering:exercise-demo)。X 有红、蓝，Y 只有红。
;; X → Y 时红找不到支持，被删除。Y → X 时红仍能与蓝搭配，因此不再删值。
;; 每行 CHANGED 说明本轮是否真的改动了表，最后返回 ((:X :BLUE) (:Y :RED))。

(defun exercise-demo ()
  ;; 依次检查两个方向。X loses red; Y still has support from blue.
  (let ((d (copy-tree '((:x :red :blue) (:y :red)))))
    (dolist (arc '((:x :y) (:y :x)))
      (destructuring-bind (x y) arc
        (let ((changed (revise x y d)))
          (format t "~&~A -> ~A changed=~A domains=~S~%" x y changed d))))
    d))
