;;;; 从局部支持到 k 一致性 / Higher-order consistency
;;;; (load "k-consistency.lisp")
;;;; (filtering:k-demo)
(load (merge-pathnames "ac3.lisp" *load-truename*))
(in-package :filtering)

;;; 弧一致但无解 / An arc-consistent unsatisfiable triangle
;; 在三角形中，A 红可由 B 绿支持，也可由 C 绿支持。但若同时选这两个支持，B 与 C 就冲突。
;; (filtering:triangle-demo) 先跑 AC-3，再逐一检查 2×2×2 种着色。注意结果里同时出现
;; :ARC-CONSISTENT T 和 :SOLUTIONS 0。下面用三一致性提前发现这个冲突。

(defun triangle ()
  (loop for x in '(:a :b :c) collect (list x :red :green)))

(defparameter *triangle-edges* '((:a :b) (:b :c) (:c :a)))

(defun triangle-demo ()
  ;; AC-3 没有删值。再穷举两色的 2³ 个完整赋值，检查所有边。
  ;; Count complete colorings independently of AC-3.
  (multiple-value-bind (ok d) (ac3 (triangle) *triangle-edges*)
    (let ((solutions
            (loop for a in (domain :a d) sum
              (loop for b in (domain :b d) sum
                (loop for c in (domain :c d)
                      count (and (not (eq a b)) (not (eq a c)) (not (eq b c))))))))
      (list :arc-consistent ok :domains d :solutions solutions))))

;;; 节点一致性 / Node consistency
;; 一元约束只涉及一个变量。把 WA 必须为红看成一元条件，逐个检查红、绿、蓝。
;; REMOVE-IF-NOT 只保留通过检查的值。EVERY 验证保留下来的每个候选都满足条件。
;; (filtering:node-demo) 中 :CONSISTENT-BEFORE 为 NIL，:AFTER 为 (:RED)。

;; 将“WA 已指定为红色”写成只约束 WA 的一元条件。
;; A unary constraint can be checked without consulting any neighbor.
(defun node-demo ()
  (let* ((colors (domain :wa (australia)))
         (allowed (lambda (color) (eq color :red)))
         (kept (remove-if-not allowed colors)))
    (list :before colors :consistent-before (every allowed colors)
          :after kept :consistent-after (every allowed kept))))

;;; 三一致性 / Three-consistency
;; 从合法的两个赋值 A 红、B 绿开始，要求给 C 找一个同时满足两条边的颜色。
;; 红与 A 冲突，绿与 B 冲突。一次扩展失败就足以否定三一致性。
;; (filtering:three-demo) 返回 :C-OPTIONS NIL。这个反例说明为什么逐条检查边还不够。

(defun three-demo ()
  ;; A 红、B 绿是一组合法赋值。找出能同时配合两者的 C 的所有颜色。
  ;; One legal pair with no extension disproves three-consistency.
  (let ((options (remove-if (lambda (color) (member color '(:red :green)))
                            (domain :c (triangle)))))
    (list :a :red :b :green :c-options options :extendable (not (null options)))))

;;; 一般 k 一致性 / k-consistency
;; (filtering:k-demo) 的结果是 ((1 T) (2 T) (3 NIL))。读代码时把 k 先固定成 3。
;; VISIT 负责选出两个不同变量并试遍它们的合法着色。NEEDED 从 2 开始，每选一个就减一。
;; ACONS 把新赋值接到表头，原表可留给下一个分支。跳过变量时它仍属于待检验的扩展目标。
;; 当 NEEDED 为 0，EXTENDABLE 逐个检查剩余变量。每个变量都必须至少有一种颜色与已有赋值相容。
;; 这里假设一元条件已先过滤，k=1 检查每个值域非空。一元条件本身的过滤见 NODE-DEMO。

;; assignment 是 (变量 . 颜色) 对的列表。只比较有边相连的变量。
;; Check compatibility with all previously assigned neighbors.
(defun compatible-p (x color assignment edges)
  (loop for (y . other) in assignment
        always (or (not (adjacent-p x y edges)) (not (eq color other)))))

(defun k-consistent-p (k domains edges)
  ;; 输入已过滤一元约束。枚举 k-1 个变量的所有合法赋值，再检查每个剩余变量。
  ;; Enumerate subsets in fixed order, retaining skipped variables as extension targets.
  (assert (<= 1 k (length domains)))
  (labels ((extendable (assignment)
             (loop for (x . colors) in domains
                   always (or (assoc x assignment)
                              (some (lambda (v) (compatible-p x v assignment edges)) colors))))
           (visit (rows needed assignment)
             (cond ((zerop needed) (extendable assignment))
                   ((< (length rows) needed) t)
                   (t (destructuring-bind (x . colors) (first rows)
                        ;; 包含 x 和跳过 x 两种情况都须成立。
                        ;; Check both subsets containing x and those excluding it.
                        (and (every (lambda (v)
                                      (or (not (compatible-p x v assignment edges))
                                          (visit (rest rows) (1- needed)
                                                 (acons x v assignment))))
                                    colors)
                             (visit (rest rows) needed assignment)))))))
    (visit domains (1- k) nil)))

(defun k-demo ()
  (loop for k from 1 to 3 collect (list k (k-consistent-p k (triangle) *triangle-edges*))))

;;; 强 k 一致性 / Strong k-consistency
;; 检查强 k 一致性时，要把各级分别验证。LOOP 的 ALWAYS 遇到第一项失败就返回 NIL。
;; 对两色三角形，前两级都成立，第三级失败。因此 (filtering:strong-demo) 返回
;; (:STRONG-2 T :STRONG-3 NIL)。可以与上面的 K-DEMO 逐级核对。

;; 同时检查第 1 到第 k 级，任一级失败就停止。Stop at the first failing level.
(defun strong-consistent-p (k domains edges)
  (assert (<= 1 k (length domains)))
  (loop for level from 1 to k always (k-consistent-p level domains edges)))

(defun strong-demo ()
  (list :strong-2 (strong-consistent-p 2 (triangle) *triangle-edges*)
        :strong-3 (strong-consistent-p 3 (triangle) *triangle-edges*)))
