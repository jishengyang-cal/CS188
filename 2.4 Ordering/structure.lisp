;;;; 2.4.1 树形 CSP 与割集条件化 / Tree CSP and cutset conditioning
;;;; (load "structure.lisp")
;;;; (ordering-tree:tree-demo)
;;;; (ordering-tree:cutset-demo)

(defpackage :ordering-tree
  (:use :cl) (:export :solve-tree :tree-demo :cutset-demo))
(in-package :ordering-tree)

;; 输入按父节点在前的顺序排列，每行是 (地区 父地区 可选颜色...)。
;; Roots have NIL parents. Each non-root has exactly one earlier parent.
(defun solve-tree (rows &key (trace t))
  (let ((domains (make-hash-table))
        (chosen (make-hash-table)))
    (loop for (x parent . colors) in rows do
      (assert (and x (not (gethash x domains))
                   (or (null parent) (gethash parent domains))))
      (unless colors (return-from solve-tree nil))
      (setf (gethash x domains) colors))

    ;; 从叶到根。D 只有蓝，B 的蓝就失去支持。接着 B 只有绿，A 的绿也失去支持。
    ;; Reverse order lets each parent see its child's already filtered domain.
    (loop for (x parent) in (reverse rows) when parent do
      (let* ((before (gethash parent domains))
             (child-colors (gethash x domains))
             (kept (loop for color in before
                         when (some (lambda (other) (not (eq color other))) child-colors)
                           collect color)))
        (when trace (format t "~&Revise ~A -> ~A: ~S => ~S~%" parent x before kept))
        (unless kept (return-from solve-tree nil))
        (setf (gethash parent domains) kept)))

    ;; 从根到叶。每个节点只需要避开父节点已选的颜色，兄弟之间没有约束边。
    ;; Each retained parent color has support in every child. No backtracking is needed.
    (loop for (x parent) in rows
          for color = (find-if (lambda (c) (not (eq c (gethash parent chosen))))
                               (gethash x domains))
          do (setf (gethash x chosen) color)
             (when trace (format t "~&Choose ~A = ~A~%" x color))
          collect (list x color))))

(defun tree-demo ()
  ;; A 是根，B 和 C 都连到 A，只有 D 连到 B。C 和 D 可以同色。
  ;; Read the trace in two passes: D,C,B for pruning and A,B,C,D for assignment.
  (solve-tree '((:a nil :red :green)
                (:b :a :green :blue)
                (:c :a :red :blue)
                (:d :b :blue))))

(defun cutset-demo (&optional (sa-colors '(:red :green :blue)))
  ;; SA 与五地都相邻。固定 SA 后，每个地区都要排除 SA 的颜色。
  ;; Removing SA leaves the chain WA—NT—Q—NSW—V. Rebuild it for each attempt.
  (dolist (sa sa-colors)
    (let* ((colors (remove sa '(:red :green :blue)))
           (chain (loop for (x parent) in '((:wa nil) (:nt :wa) (:q :nt)
                                             (:nsw :q) (:v :nsw))
                        collect (list* x parent colors))))
      (format t "~&SA=~A, remaining colors: ~S~%" sa colors)
      (let ((solution (solve-tree chain)))
        (when solution (return (cons (list :sa sa) solution)))))))
