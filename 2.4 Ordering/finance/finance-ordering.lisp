;;;; (load "finance-ordering.lisp")  (fin-order:demo)
;;;; Felfernig et al. Example 4, solved with CS188 §2.4.
(unless (find-package :fin-filter)
  (load (merge-pathnames "../../2.3 Filtering/finance/finance-filtering.lisp" *load-truename*)))
(defpackage :fin-order
  (:use :cl :fin-filter) (:shadow :demo) (:export :mrv :lcv :solve :cutset :demo))
(in-package :fin-order)

(defun mrv (table)
  ;; 首项是变量名，不计入候选数。同长时保留表中先出现的变量。
  ;; Stable ordering breaks the first tie in favor of TERM.
  (first (first (stable-sort (copy-list table) #'< :key #'length))))

(defun lcv (table x)
  ;; 只数其他变量损失的值。Each trial uses the same unmodified input.
  (let ((before (loop for (y . options) in table unless (eq x y) sum (length options))))
    (stable-sort
     (loop for v in (rest (assoc x table))
           for next = (forward table x v)
           for after = (loop for row in next sum (length (rest row)))
           collect (list v (- before after)))
     #'< :key #'second)))

(defun solve (table &key trace)
  ;; 排序决定试算次序，遇到空域才回溯。Collect all solutions to verify the cutset result.
  (labels ((visit (d chosen)
             ;; MRV 可能改变赋值顺序。输出时恢复输入字段顺序，便于按内容比较。
             (cond ((null d) (list (loop for (key) in table collect (assoc key chosen))))
                   ((some (lambda (row) (null (rest row))) d) nil)
                   (t (let* ((x (mrv d)) (ranked (lcv d x)))
                        (when trace (format t "~&~S -> ~A ~S~%" chosen x ranked))
                        (loop for (v) in ranked append
                          (visit (forward d x v) (cons (list x v) chosen))))))))
    (visit table nil)))

(defun cutset (table)
  ;; 固定期限，三角形只剩一条风险—收益边。先从收益端向风险端传递支持，
  ;; 再给每个可行的风险档列出所有收益档。Enumerate all supported pairs.
  (loop for term in (rest (assoc :term table)) append
    (let* ((d (forward table :term term))
           (bands (rest (assoc :return d)))
           (risks (loop for r in (rest (assoc :risk d))
                        when (some (lambda (b) (compatible :risk r :return b)) bands)
                          collect r)))
      (loop for risk in risks append
        (loop for b in bands when (compatible :risk risk :return b)
              collect (list (list :term term) (list :risk risk) (list :return b)))))))

(defun demo ()
  (let* ((table (domains)) (x (mrv table))
         (a (solve table)) (b (cutset table)))
    (format t "~&MRV=~A  LCV=~S~%First solution: ~S~%" x (lcv table x) (first a))
    (assert (and (= (length a) (length b))
                 (null (set-exclusive-or a b :test #'equal))))
    (assert (and (null (solve (domains t))) (null (cutset (domains t)))))
    (length a)))
