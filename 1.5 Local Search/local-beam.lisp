;;;; 1.5.3 局部束搜索 / Local beam search
;;;; (load "local-beam.lisp")
;;;; (beam:demo)
;;;; k 是同时保留的位置数。每轮合并全部邻居，再统一选择最高的 k 个。
;;;; Pool all successors before selecting the top k. One parent can take both slots.
(defpackage :beam
  (:use :cl) (:export :height-at :neighbors :advance :run :demo))
(in-package :beam)

;;; 地图的下标从 1 开始，向量下标从 0 开始。Map positions start at 1.
(defparameter *heights* #(2 5 8 6 4 7 10 15 9))
(defun height-at (x)
  (check-type x (integer 1 9))
  (aref *heights* (1- x)))

;;; 只允许左右移动一格，边界处只有一个邻居。Adjacent positions only.
(defun neighbors (x)
  (check-type x (integer 1 9))
  (remove-if-not (lambda (i) (<= 1 i 9)) (list (1- x) (1+ x))))

;;; (beam:advance '(2 6)) => (7 3)
;;; 引号让 Lisp 把列表当数据。Quote lists to pass them as data.
(defun advance (positions &key (trace t))
  (let* ((k (length positions))
         ;; mapcan 拼接各位置产生的新列表。Concatenate fresh neighbor lists.
         (pool (mapcan #'neighbors positions))
         ;; 本例允许不同路径到达同一个位置。Repeated positions are allowed.
         (ranked (stable-sort (copy-list pool) #'> :key #'height-at))
         (chosen (subseq ranked 0 k)))
    (when trace
      (format t "~&Current ~a | pool ~a | heights ~a | keep ~a~%"
              positions pool (mapcar #'height-at pool) chosen))
    chosen))

;;; 已知目标高度为15，设置轮数上限以防循环。Bound rounds to avoid cycles.
;;; 初始位置数量决定 k。The number of starting positions sets the beam width.
(defun run (positions &key (rounds 10) (trace t))
  (assert positions)
  (check-type rounds (integer 0 *))
  (let ((best (first positions)))
    (loop for i from 0 to rounds do
      (dolist (x positions)
        (when (> (height-at x) (height-at best)) (setf best x)))
      (when (or (= (height-at best) 15) (= i rounds)) (return))
      (setf positions (advance positions :trace trace)))
    (values best (height-at best))))

(defun demo ()
  (multiple-value-bind (x height) (run '(2 6))
    (format t "Best x=~d height=~d~%" x height)
    (values)))
;; 第二轮选出的 8 和 6 都来自 7。Both winners in round two come from 7.
;; (beam:advance '(7 3)) => (8 6)
