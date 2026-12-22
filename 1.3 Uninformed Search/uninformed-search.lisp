;;;; 无信息搜索：用同一份 TREE-SEARCH 比较 DFS、BFS、UCS
;;;; 直接在 SBCL 中输入 (load "uninformed-search.lisp")
;;;; 加载后自动演示。所有定义都在自己的包中，不影响 CL-USER 中的函数。
;;;; (uninf:demo :trace t)                      ; 查看每次取出的路径与剩余边界
;;;; (uninf:dfs)  (uninf:bfs)  (uninf:ucs)      ; 分别运行，返回路径、总成本、动作列表

(defpackage :uninformed-search
  (:use :cl) (:nicknames :uninf)
  (:export :dfs :bfs :ucs :demo :*graph* :tree-search :expand :solution))
(in-package :uninformed-search)

;;; 1. 邻接表。每行的第一个符号是当前状态，其后每项为 (动作 后继状态 单步成本)。
;;; 使用关键字符号 :s、:g 等，从其他包调用也能匹配。
(defparameter *graph*
  '((:s (:to-a :a 2) (:to-b :b 1) (:to-c :c 1))
    (:a (:to-d :d 2))
    (:d (:to-e :e 2))
    (:e (:to-g :g 2))
    (:b (:to-g :g 9))
    (:c (:to-f :f 1))
    (:f (:to-g :g 1))
    (:g)))

;;; 2. 状态只描述当前位置。搜索节点还要记住从哪里来、如何来、花了多少。
;;; serial 只用于 UCS 在成本相同时按生成顺序取出节点。
(defstruct node state parent action (depth 0) (cost 0) (serial 0))

(defun expand (graph parent)
  "一次生成所有子节点，等价于收集伪代码中 yield 的结果。"
  (loop for (action next step) in (rest (assoc (node-state parent) graph :test #'equal))
        collect (make-node :state next :parent parent :action action
                           :depth (1+ (node-depth parent))
                           :cost (+ (node-cost parent) step))))

(defun solution (node)
  ;; 从目标沿 parent 倒着走，push 到表头，结果自然是从起点到目标。
  (let (path actions)
    (loop for n = node then (node-parent n) while n do
      (push (node-state n) path)
      (when (node-parent n) (push (node-action n) actions)))
    (values path (and node (node-cost node)) actions)))

;;; 3. Frontier 有三种实现。先读下面的 TREE-SEARCH，再回来读数据结构也可以。
;;; DFS 用栈。BFS 用两个列表实现队列。UCS 用二叉最小堆。
(defstruct frontier strategy items rear (serial 0)
  (heap (make-array 8 :adjustable t :fill-pointer 0)))

(defun cheaper-p (a b)
  (or (< (node-cost a) (node-cost b))
      (and (= (node-cost a) (node-cost b))
           (< (node-serial a) (node-serial b)))))

(defun heap-add (heap node)
  ;; 新节点追加到数组尾部。如果比父节点便宜，就向上交换。
  (let ((i (vector-push-extend node heap)))
    (loop while (plusp i) do
      (let ((p (floor (1- i) 2)))
        (unless (cheaper-p (aref heap i) (aref heap p)) (return))
        (rotatef (aref heap i) (aref heap p))
        (setf i p)))))

(defun heap-take (heap)
  ;; 取出堆顶，用最后一个元素填空，再沿较小的子节点向下调整。
  (when (plusp (length heap))
    (let ((best (aref heap 0)) (last-node (vector-pop heap)) (i 0))
      (setf (aref heap (length heap)) nil) ; 释放旧引用
      (when (plusp (length heap))
        (setf (aref heap 0) last-node)
        (loop
          (let* ((left (1+ (* 2 i))) (right (1+ left)))
            (when (>= left (length heap)) (return))
            (let ((child (if (and (< right (length heap))
                                  (cheaper-p (aref heap right) (aref heap left)))
                             right left)))
              (unless (cheaper-p (aref heap child) (aref heap i)) (return))
              (rotatef (aref heap child) (aref heap i))
              (setf i child)))))
      best)))

(defun insert-children (f children)
  (ecase (frontier-strategy f)
    (:dfs
     ;; 栈后进先出。逆序压栈才能让图中最左侧的孩子先出来。
     (dolist (n (reverse children)) (push n (frontier-items f))))
    (:bfs
     ;; 新节点先压入后队列。等前队列为空时，一次翻转过来。
     (dolist (n children) (push n (frontier-rear f))))
    (:ucs
     (dolist (n children)
       (setf (node-serial n) (incf (frontier-serial f)))
       (heap-add (frontier-heap f) n)))))

(defun take-next (f)
  (ecase (frontier-strategy f)
    (:dfs (pop (frontier-items f)))
    (:bfs (unless (frontier-items f)
            (setf (frontier-items f) (nreverse (frontier-rear f))
                  (frontier-rear f) nil))
          (pop (frontier-items f)))
    (:ucs (heap-take (frontier-heap f)))))

(defun display-frontier (f)
  ;; 只在跟踪时复制堆并排序，不影响真正的出队顺序。
  (let ((nodes (ecase (frontier-strategy f)
                 (:dfs (frontier-items f))
                 (:bfs (append (frontier-items f) (reverse (frontier-rear f))))
                 (:ucs (sort (coerce (frontier-heap f) 'list) #'cheaper-p)))))
    (format t "    Frontier [状态/累计成本] ~{~A~^  ~}~%"
            (loop for n in nodes collect (format nil "~A/~A" (node-state n) (node-cost n))))))

;;; 4. 三种策略共享同一套搜索流程。默认使用教材的树搜索，不做全局去重。
(defun tree-search (graph start goal strategy &key trace)
  ;; UCS 需要非负边权。树搜索若存在零成本环，仍可能永远无法取出目标。
  (when (eq strategy :ucs)
    (dolist (row graph)
      (dolist (edge (rest row))
        (when (minusp (third edge)) (error "Negative edge: ~S" edge)))))
  (let ((f (make-frontier :strategy strategy)))
    (insert-children f (list (make-node :state start)))
    (when trace (display-frontier f))
    (loop for n = (take-next f) while n do
      (when trace
        (format t "POP ~A  路径 ~S  深度 ~D  成本 ~D~%"
                (node-state n) (solution n) (node-depth n) (node-cost n)))
      ;; 取出时才检查目标。生成目标就停止，可能让 UCS 错过更便宜的路径。
      (when (equal (node-state n) goal) (return n))
      (insert-children f (expand graph n))
      (when trace (display-frontier f))
      finally (return nil))))

;;; 5. 对外调用。每次搜索使用新的 frontier，三个返回值可用 multiple-value-list 收集。
(defun dfs (&key (graph *graph*) (start :s) (goal :g) trace)
  (solution (tree-search graph start goal :dfs :trace trace)))
(defun bfs (&key (graph *graph*) (start :s) (goal :g) trace)
  (solution (tree-search graph start goal :bfs :trace trace)))
(defun ucs (&key (graph *graph*) (start :s) (goal :g) trace)
  (solution (tree-search graph start goal :ucs :trace trace)))

(defun demo (&key trace)
  (dolist (strategy '(:dfs :bfs :ucs))
    (format t "~&~%~A~%" strategy)
    (multiple-value-bind (path cost actions)
        (solution (tree-search *graph* :s :g strategy :trace trace))
      (format t "路径 ~S  步数 ~D  总成本 ~D  动作 ~S~%"
              path (length actions) cost actions))))

(demo)

;;; 6. 练习题。预测把 B 到 G 的成本改成 1 后，UCS 会选择哪条路。
;;; (uninf:ucs :graph '((:s (:via-b :b 1) (:via-c :c 1))
;;;                      (:b (:finish :g 1)) (:c (:finish :g 5)))
;;;            :trace t)
;;; 这个例子没有环。有环输入建议改用图搜索，不要直接用本例的 DFS。
