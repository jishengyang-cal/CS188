;;;; mbo-search.lisp — Common Lisp / SBCL, UTF-8
;;;; (load "mbo-search.lisp")
;;;; (mbo:demo)
;;;; 单市场模拟数据，无外部依赖。Single-venue synthetic data, no dependencies.

(defpackage :mbo
  (:use :cl)
  (:export :demo :dfs :bfs :ucs :estimate :prob :sample :states :hit-up))
(in-package :mbo)

;;; 1. 用订单号索引挂单。Index resting orders by ID.
;;; 格式 / Format: (:add id side price-in-ticks shares), (:cancel id shares)
;;; :modify 使用新的总量。Modify replaces the remaining quantity.
(defun update-book (book message)
  (destructuring-bind (action &optional id a b c) message
    (let ((old (gethash id book)))
      (ecase action
        ((:add :modify)
         (assert (if (eq action :add) (null old) old))
         (assert (and (member a '(:bid :ask)) (integerp b) (plusp c)))
         (setf (gethash id book) (list a b c)))
        (:cancel
         ;; 只减撤销量，归零才删除。Subtract canceled shares, delete at zero.
         (assert (and old (plusp a) (<= a (third old))))
         (when (zerop (decf (third old) a)) (remhash id book)))
        ;; 此处采用 Databento 普通逐单语义。Cancel carries the size reduction.
        ((:trade :fill :none) nil)
        (:clear (clrhash book))))))

;;; 扫描求最优价及同价总量。Scan for best price and aggregate tied orders.
(defun best (book side)
  (let ((price nil) (qty 0))
    (maphash
     (lambda (id order)
       (declare (ignore id))
       (destructuring-bind (s p q) order
         (when (eq s side)
           (cond ((or (null price) (if (eq side :bid) (> p price) (< p price)))
                  (setf price p qty q))
                 ((= p price) (incf qty q))))))
     book)
    (values price qty)))

;;; 2. 中间价和一档不平衡。Midpoint and best-queue imbalance.
(defun features (book)
  (multiple-value-bind (bid qb) (best book :bid)
    (multiple-value-bind (ask qa) (best book :ask)
      (assert (and bid ask (< bid ask)))
      (values (/ (+ bid ask) 2) (/ (- qb qa) (+ qb qa))))))

(defun classify (mid initial imbalance)
  ;; 价格变化优先，首次变化结束本段。Stop at the first midpoint move.
  (cond ((> mid initial) :up)
        ((< mid initial) :down)
        ((> imbalance 1/3) :buy)
        ((< imbalance -1/3) :sell)
        (t :flat)))

(defun states (episode)
  ;; 首组是完整快照，之后每组为一个事件。Snapshot first, then one group per event.
  (let ((book (make-hash-table)) (initial nil) (path nil))
    (dolist (group episode)
      (dolist (msg group) (update-book book msg))
      (multiple-value-bind (mid imbalance) (features book)
        (unless initial (setf initial mid))
        (let ((s (classify mid initial imbalance)))
          (push s path)
          (when (member s '(:up :down)) (return)))))
    (reverse path)))

;;; 3. 十段独立的教学样本。Ten separate toy episodes.
;;; 买一 100，卖一 101，各 100 股，另有买二和卖二。Backup levels on both sides.
(defun sample ()
  (let ((snapshot '((:add 1 :bid 100 100) (:add 2 :ask 101 100)
                    (:add 3 :bid 99 100)  (:add 4 :ask 102 100)))
        (sell '((:add 5 :ask 101 200)))
        (buy '((:add 6 :bid 100 200)))
        (flip '((:cancel 5 200) (:add 6 :bid 100 200)))
        (up '((:cancel 2 100)))
        (down '((:cancel 1 100) (:cancel 6 200))))
    (append
     (loop repeat 2 collect (list snapshot sell flip up))
     (loop repeat 5 collect (list snapshot buy up))
     (loop repeat 2 collect (list snapshot buy down))
     (list (list snapshot up)))))

;;; 4. 统计相邻状态，保留自环。Count adjacent pairs, including self-loops.
;;; 每段单独统计，避免跨段连接。Never join different episodes.
(defun estimate (episodes)
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (episode episodes counts)
      (loop for (i j) on (states episode) while j
            do (incf (gethash (list i j) counts 0))))))

(defparameter *order* '(:sell :buy :flat :up :down))
(defun count-ij (counts i j) (gethash (list i j) counts 0))
(defun total (counts i)
  (loop for j in *order* sum (count-ij counts i j)))
(defun prob (counts i j)
  ;; 无样本返回 NIL。An unobserved row has no estimate.
  (let ((n (total counts i)))
    (when (plusp n) (/ (count-ij counts i j) n))))

;;; 5. 共享搜索框架。Shared search with three frontier policies.
;;; 节点保存逆序路径、路径概率、累计成本。Reversed path, probability, cost.
(defstruct node path (probability 1) (cost 0d0))
(defun expand-node (node counts)
  (let* ((path (node-path node)) (i (first path)))
    (loop for j in *order*
          for p = (prob counts i j)
          ;; 本路径内去环，概率不重新归一化。Skip cycles without rescaling.
          when (and p (plusp p) (not (member j path)))
          collect (make-node :path (cons j path)
                             :probability (* (node-probability node) p)
                             :cost (- (node-cost node) (log (float p 1d0)))))))

(defun find-up (mode counts trace)
  (let ((frontier (list (make-node :path '(:flat)))))
    (loop while frontier do
      (let* ((node (pop frontier)) (path (node-path node)))
        (when trace (format t "~&POP ~a   p=~a~%" (reverse path) (node-probability node)))
        ;; 取出时检查目标。Test the goal on removal.
        (when (eq (first path) :up)
          (return (values (reverse path) (1- (length path))
                          (node-probability node) (node-cost node))))
        (let ((children (expand-node node counts)))
          (setf frontier
                (ecase mode
                  ;; DFS 新路径放前面，先探索卖侧。Stack, sell branch first.
                  (:dfs (append children frontier))
                  ;; BFS 新路径放末尾。FIFO queue, shortest depth first.
                  (:bfs (append frontier children))
                  ;; UCS 小图用排序列表。Sorted priority queue for this tiny graph.
                  (:ucs (stable-sort (append frontier children) #'<
                                     :key #'node-cost)))))))))

(defun dfs (&key (counts (estimate (sample))) trace) (find-up :dfs counts trace))
(defun bfs (&key (counts (estimate (sample))) trace) (find-up :bfs counts trace))
(defun ucs (&key (counts (estimate (sample))) trace) (find-up :ucs counts trace))

;;; 6. 可选对照，计算 H 步内先涨的总概率，包含自环。
;;; Optional: probability of hitting UP before DOWN within H events, loops included.
(defun hit-up (counts h)
  (check-type h (integer 0 *))
  (let ((v (make-hash-table)))
    (setf (gethash :up v) 1)
    (loop repeat h do
      (let ((next (make-hash-table)))
        (setf (gethash :up next) 1)
        (dolist (i '(:flat :buy :sell))
          (when (plusp (total counts i))
            (setf (gethash i next)
                  (loop for j in *order* sum
                    (* (prob counts i j) (gethash j v 0))))))
        ;; 缺少出边时按无法到达处理。Unknown rows contribute zero.
        (setf v next)))
    (gethash :flat v 0)))

(defun demo ()
  (let* ((episodes (sample)) (counts (estimate episodes)))
    (loop for e in episodes for k from 1 do (format t "~&~d  ~a~%" k (states e)))
    (dolist (i '(:flat :sell :buy))
      (dolist (j *order*)
        (when (plusp (count-ij counts i j))
          (format t "~&~a -> ~a   ~d/~d = ~,2f%~%" i j
                  (count-ij counts i j) (total counts i) (* 100 (prob counts i j))))))
    (dolist (mode '(:dfs :bfs :ucs))
      (multiple-value-bind (path depth p cost) (find-up mode counts nil)
        (format t "~&~a ~a  depth=~d  p=~,2f%  cost=~,4f~%"
                mode path depth (* 100 p) cost)))
    (format t "~&P(UP first within 3 events) = ~,2f%~%" (* 100 (hit-up counts 3)))
    (values)))
