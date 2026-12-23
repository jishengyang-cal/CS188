;;;; 2.4 选变量与选颜色 / Variable and value ordering
;;;; (load "ordering.lisp")
;;;; (ordering:demo)
;;;; (ordering:solve :use-lcv nil)  ; 关闭 LCV，观察第一次失败后如何回溯

;; 从本文件的位置找到 2.3 的前向检查，启动 SBCL 时不必先手动加载它。
;; Resolve the previous lesson relative to this file.
(load (merge-pathnames "../2.3 Filtering/forward-checking.lisp" *load-truename*))
(defpackage :ordering
  (:use :cl)
  (:export :mrv :rank-colors :solve :demo :*domains*))
(in-package :ordering)

;; 每行首项是地区，后面是过滤后仍可用的颜色。三条边要求两端异色。
;; Each row is (region . remaining-colors). All three pairs are neighbors.
(defparameter *domains* '((:a :red :green) (:b :red :blue) (:c :red :blue)))
(defparameter *edges* '((:a :b) (:a :c) (:b :c)))

(defun mrv (domains)
  ;; 比较每一行去掉地区名后的长度。相同长度时，按地区名字母顺序选择。
  ;; Compare domain sizes, breaking ties alphabetically. Keep the original table intact.
  (let ((best nil))
    (dolist (row domains (first best))
      (when (or (null best)
                (< (length (rest row)) (length (rest best)))
                (and (= (length (rest row)) (length (rest best)))
                     (string< (first row) (first best))))
        (setf best row)))))

(defun rank-colors (x domains &optional (edges *edges*))
  ;; A 已经被选中，计算损失时只数 B 和 C。两者起初一共有 4 个候选。
  ;; Every trial starts from the same table. Never count X's own removed row.
  (let* ((before (loop for (region . colors) in domains
                       unless (eq region x) sum (length colors)))
         (scores
           (loop for color in (rest (assoc x domains))
                 for trial = (filtering:forward domains x color edges)
                 for after = (loop for row in trial sum (length (rest row)))
                 collect (list color (- before after)))))
    ;; 绿删 0 个，红删 2 个。分数相同时保留原先的试色顺序。
    ;; A smaller loss goes first. Sorting the new list preserves all choices.
    (stable-sort scores #'< :key #'second)))

(defun solve (&key (domains *domains*) (edges *edges*) (use-lcv t) (trace t))
  ;; 每层重新做 MRV。递归调用拿到新表，失败时上一层仍保留原来的颜色。
  ;; An empty table means success. A row with no colors means failure.
  (labels ((visit (remaining chosen)
             (cond ((null remaining) (reverse chosen))
                   ((some (lambda (row) (null (rest row))) remaining) nil)
                   (t
                    (let* ((x (mrv remaining))
                           (colors (if use-lcv
                                       (mapcar #'first (rank-colors x remaining edges))
                                       (rest (assoc x remaining)))))
                      (dolist (color colors)
                        (let ((next (filtering:forward remaining x color edges)))
                          (when trace (format t "~&~A=~A -> ~S~%" x color next))
                          (let ((answer (visit next (cons (list x color) chosen))))
                            (when answer (return answer)))
                          (when trace (format t "~&Backtrack: ~A=~A~%" x color)))))))))
    (visit domains nil)))

(defun demo ()
  ;; 第一个表中 C 只剩蓝。第二个表中三地并列，先选 A，再比较 A 的两种颜色。
  ;; Compare a forced choice with a tie, then follow the LCV branch.
  (format t "~&MRV (3,2,1): ~A~%"
          (mrv '((:a :red :green :blue) (:b :red :blue) (:c :blue))))
  (format t "MRV (2,2,2): ~A~%LCV (color loss): ~S~%"
          (mrv *domains*) (rank-colors :a *domains*))
  (solve))
