;;;; 1.5.2 模拟退火 / Simulated annealing
;;;; (load "simulated-annealing.lisp")
;;;; (anneal:demo)
;;;; 高温时更容易走下坡，低温时趋向爬山。Hot = exploratory, cold = selective.
(defpackage :anneal
  (:use :cl) (:export :height-at :neighbors :probability :run :demo))
(in-package :anneal)

;;; 地图的下标从 1 开始，向量下标从 0 开始。Map positions start at 1.
(defparameter *heights* #(2 5 8 6 4 7 10 15 9))
(defun height-at (x)
  (check-type x (integer 1 9))
  (aref *heights* (1- x)))

;;; 只允许左右移动一格，边界处只有一个邻居。Adjacent positions only.
(defun neighbors (x)
  (check-type x (integer 1 9))
  (remove-if-not (lambda (i) (<= 1 i 9)) (list (1- x) (1+ x))))

;;; old 和 new 是高度，非位置。Inputs are heights. Temperature must be positive.
;;; (anneal:probability 8 6 10) => 0.81873...
(defun probability (old new temperature)
  (assert (plusp temperature))
  (if (>= new old) 1d0 (exp (/ (- new old) (float temperature 1d0)))))

;;; (anneal:run 3 :steps 20 :temp 10 :cool 0.9)
;;; 每轮只随机提议一个邻居。Propose one random neighbor per round.
(defun run (x &key (steps 40) (temp 10d0) (cool 0.9d0) (trace t))
  (check-type steps (integer 0 *))
  (assert (and (> temp 0) (< 0 cool 1)))
  (let ((best x))
    (loop for i from 1 to steps while (plusp temp) do
      (let* ((near (neighbors x))
             (next (nth (random (length near)) near))
             (p (probability (height-at x) (height-at next) temp))
             ;; 随机数小于接受概率就移动。Accept when u < p.
             (u (random 1d0))
             (move (< u p)))
        (when trace
          (format t "~&~2d  ~d -> ~d  T=~,2f  p=~,3f  u=~,3f  ~a~%"
                  i x next temp p u (if move "MOVE" "STAY")))
        (when move (setf x next))
        ;; 记录历史最佳，因为之后可能走低。Keep the best position seen.
        (when (> (height-at x) (height-at best)) (setf best x))
        (setf temp (* temp cool))))
    (values best (height-at best) x)))

(defun demo ()
  ;; 固定演示的随机种子，方便复现。Use a local SBCL seed for the demo.
  (let ((*random-state* #+sbcl (sb-ext:seed-random-state 8)
                        #-sbcl (make-random-state t)))
    (multiple-value-bind (best height last) (run 3 :steps 15)
      (format t "Best x=~d height=~d | final x=~d~%" best height last)
      (values))))
;; 单独运行 run 可观察随机性。Try several runs without the demo seed.
;; (anneal:run 3 :temp 0.1 :trace nil)
