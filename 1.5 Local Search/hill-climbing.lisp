;;;; 1.5.1 爬山搜索 / Steepest-ascent hill climbing
;;;; (load "hill-climbing.lisp")
;;;; (hill:demo)
;;;; 目标是找到最高点。只要两边都不更高就停，因而可能停在局部峰顶。
;;;; Stop when neither neighbor improves the score. A local peak can trap us.
;;;; x 是状态（所在位置），height-at 是评分函数；每步只比较相邻位置的评分。
;;;; The state x is a position. HEIGHT-AT scores it; each move compares only adjacent positions.

;;; 建立 HILL 包，使用 Common Lisp 的标准符号。导出的函数可在 REPL 中用 hill:函数名 调用。
;;; Define the HILL package, use the standard CL symbols, and export the functions available as HILL:name.
(defpackage :hill
  (:use :cl) (:export :height-at :neighbors :climb :restarts :demo))
;; 下面的定义都属于 HILL 包。Place the definitions below in the HILL package.
(in-package :hill)

;;; 从左到右的位置是 1 到 9；#(...) 是向量字面量，每个元素是对应位置的高度。
;;; Positions run from 1 to 9. The vector literal #(...) stores their heights from left to right.
(defparameter *heights* #(2 5 8 6 4 7 10 15 9))
(defun height-at (x)
  ;; CHECK-TYPE 要求 x 是 1 到 9 的整数，含两端。AREF 从 0 编号，所以先用 1- 减一。
  ;; CHECK-TYPE requires an integer from 1 through 9. Subtract one for zero-based AREF indexing.
  (check-type x (integer 1 9))
  (aref *heights* (1- x)))

;;; 只允许左右移动一格，边界处只有一个邻居。Adjacent positions only.
(defun neighbors (x)
  (check-type x (integer 1 9))
  ;; 先列出左、右两个候选，再保留满足 1 ≤ i ≤ 9 的位置；例如位置 1 只剩 (2)。
  ;; Build the left and right candidates, then keep valid positions. At position 1 only (2) remains.
  (remove-if-not (lambda (i) (<= 1 i 9)) (list (1- x) (1+ x))))

;;; (hill:climb 1) 返回两个值，停下的位置与高度。Return position and height.
(defun climb (x &key (trace t))
  ;; :trace 默认为 T，每次比较都会打印。传 :trace nil 可以只看返回值。
  ;; The :TRACE keyword defaults to T. Pass :TRACE NIL to suppress the comparison log.
  (loop
    ;; LET* 按顺序绑定变量，因此计算 next 时可以使用刚得到的 near。
    ;; LET* binds in order, so the expression for NEXT can use NEAR.
    (let* ((near (neighbors x))
           ;; :key 指定按高度比较；#'> 将高者排在前面。FIRST 取最高邻居的位置。
           ;; STABLE-SORT 可改动 near，但它是新建的列表。等高时保留原顺序，左邻居优先。
           ;; Sort the fresh neighbor list in place by descending height and take the first position.
           ;; A stable sort preserves left-to-right order if the two neighbors have equal height.
           (next (first (stable-sort near #'> :key #'height-at))))
      (when trace
        (format t "~&x=~d height=~d | best neighbor=~d (height ~d)~%"
                x (height-at x) next (height-at next)))
      ;; 若最高邻居也没有严格高于当前位置，就返回当前位置和高度。与当前位置等高也会停。
      ;; If even the best neighbor is no higher than x, return x and its height. A level step is rejected.
      (when (<= (height-at next) (height-at x))
        (return (values x (height-at x))))
      ;; 否则移动一步，重新计算邻居。每一步都严格升高，在这张有限地图上不会绕圈。
      ;; Move to the better neighbor and repeat. Strictly increasing heights rule out cycles on this finite map.
      (setf x next))))

;;; 多次从随机位置出发，保留最高峰。Independent random restarts.
;;; 有限次数可能错过最高点。A finite run can miss the global peak.
(defun restarts (times)
  ;; (integer 1 *) 表示至少运行一次，上限不限；best 保存目前最佳峰顶的位置。
  ;; Require at least one run with no upper bound. BEST holds the best peak position seen so far.
  (check-type times (integer 1 *))
  (let ((best nil))
    (dotimes (i times)
      ;; RANDOM 9 产生 0 到 8，加一得到起点 1 到 9，可能重复抽中同一位置。
      ;; CLIMB 返回两个值；普通变量绑定只接收第一个值，所以 peak 是位置。
      ;; Add one to a random integer from 0 through 8. Starts may repeat.
      ;; An ordinary binding keeps only the primary value from CLIMB, so PEAK is a position.
      (let* ((start (1+ (random 9))) (peak (climb start :trace nil)))
        (format t "~&Run ~d: start=~d peak=~d~%" (1+ i) start peak)
        ;; 第一次直接记录；以后只在高度更大时替换，同高则保留较早找到的峰。
        ;; Record the first peak; replace it only with a higher one, keeping the earlier peak on ties.
        (when (or (null best) (> (height-at peak) (height-at best)))
          (setf best peak))))
    (values best (height-at best))))

(defun demo ()
  ;; 从 1 出发走 1→2→3，停在高度 8；从 6 出发走 6→7→8，达到全图最高点 15。
  ;; From 1 the path 1→2→3 stops at height 8. From 6 the path 6→7→8 reaches the global maximum of 15.
  (dolist (x '(1 6))
    ;; MULTIPLE-VALUE-BIND 同时接收 CLIMB 返回的位置和高度，分别绑定给 peak 和 height。
    ;; Bind both values returned by CLIMB: the final position to PEAK and its score to HEIGHT.
    (multiple-value-bind (peak height) (climb x)
      (format t "Stop at x=~d, height=~d~%~%" peak height))))
;; 再试 / Try: (hill:neighbors 3)  (hill:restarts 5)
