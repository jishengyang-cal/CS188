;;;; 公开实现、版本与数据处理见 README.md。
;;;; ASX: alberthamoui/IAI_Stock_Portfolio_Optimization. Beam: Alijanloo/Portfolio-Optimization.
(defpackage :allocation
  (:use :cl) (:export :hill :anneal :genetic :beam :random-beam :check :asx-score :*symbols*))
(in-package :allocation)

;; 按文件位置加载纯数字表，首行可选资产名。Read numeric tables relative to this file.
(defparameter *directory* (make-pathname :name nil :type nil :defaults *load-truename*))
(defun load-table (name n &key header)
  (with-open-file (in (merge-pathnames name *directory*))
    (let ((*read-eval* nil) (*read-default-float-format* 'double-float)
          (names (when header (read-line in))))
      (values
       (loop while (peek-char t in nil nil)
             collect (let ((row (make-array n :element-type 'double-float)))
                       (dotimes (i n row)
                         (setf (aref row i) (coerce (read in) 'double-float)))))
       names))))

(defparameter *asx* nil)
(defparameter *symbols* nil)
(multiple-value-setq (*asx* *symbols*) (load-table "asx-moments.txt" 100 :header t))
(defparameter *sample* (load-table "beam-sample.txt" 15))
(defparameter *starts* (load-table "beam-start.txt" 15))

(defun dot (a b)
  (declare (type (simple-array double-float (*)) a b))
  (loop for x across a for y across b sum (* x y) of-type double-float))

(defun statistics (weights table)
  ;; 收益为 w·μ，二次型逐行计算，保留资产间协方差。
  ;; The first row holds means. The remaining rows form the quadratic matrix.
  (values (dot weights (first table))
          (sqrt (loop for row in (rest table) for w across weights
                      sum (* w (dot row weights)) of-type double-float))))

(defun asx-score (weights)
  (multiple-value-bind (ret risk) (statistics weights *asx*)
    (- (* 0.8d0 ret) (* 0.2d0 risk))))

(defun normalize (weights)
  ;; 只改新生成的向量，负权重置零，再归一化。
  ;; Clip and rescale a newly allocated vector.
  (let ((sum 0d0))
    (dotimes (i (length weights))
      (incf sum (setf (aref weights i) (max 0d0 (aref weights i)))))
    (assert (plusp sum))
    (dotimes (i (length weights) weights)
      (setf (aref weights i) (/ (aref weights i) sum)))))

(defun initial ()
  (let ((w (make-array (length (first *asx*)) :element-type 'double-float)))
    (dotimes (i (length w) (normalize w))
      (setf (aref w i) (random 1d0)))))

(defun perturb (weights &optional (rate 1d0))
  ;; 爬山与退火扰动所有坐标，遗传变异只扰动选中的坐标。
  ;; Perturb selected weights uniformly by up to five percentage points.
  (let ((w (copy-seq weights)))
    (dotimes (i (length w) (normalize w))
      (when (or (= rate 1) (< (random 1d0) rate))
        (incf (aref w i) (- (random 0.1d0) 0.05d0))))))

(defun local-run (steps anneal-p)
  (let* ((current (initial)) (score (asx-score current))
         (best current) (peak score) (temperature 1d0))
    (dotimes (i steps)
      (let* ((candidate (perturb current))
             (value (asx-score candidate))
             (delta (- value score)))
        ;; 比较当前分数而非历史最高分。对数形式避免低温时 EXP 下溢。
        ;; log(u) < delta / T is equivalent to u < exp(delta / T).
        (when (or (plusp delta)
                  (and anneal-p
                       (let ((u (random 1d0)))
                         (or (zerop u) (< (log u) (/ delta (+ temperature 1d-9)))))))
          (setf current candidate score value)
          (when (> score peak) (setf best current peak score)))
        (when anneal-p (setf temperature (* temperature 0.995d0)))))
    (values peak best)))

(defun repeat-best (runs function)
  ;; 顺序执行原程序的独立重启。Run independent restarts sequentially.
  (check-type runs (integer 1 *))
  (let ((peak nil) (best nil))
    (dotimes (i runs)
      (multiple-value-bind (score weights) (funcall function)
        (when (or (null peak) (> score peak)) (setf peak score best weights))))
    (values peak best)))

(defun hill (&key (runs 8) (steps 5000))
  (repeat-best runs (lambda () (local-run steps nil))))

(defun anneal (&key (runs 8) (steps 5000))
  (repeat-best runs (lambda () (local-run steps t))))

(defun tournament (population)
  ;; 每个元素为 (分数 . 权重向量)。抽两个不同下标，取高分者。
  ;; Draw two distinct competitors and keep the better one.
  (let* ((n (length population)) (i (random n)) (j (random (1- n)))
         (a (aref population i)) (b (aref population (if (< j i) j (1+ j)))))
    (cdr (if (> (car a) (car b)) a b))))

(defun crossed (a b)
  ;; 按原代码，切点从 1 到 n-2。The suffix comes from the second parent.
  (let ((cut (1+ (random (- (length a) 2)))))
    (normalize (replace (copy-seq a) b :start1 cut :start2 cut))))

(defun evaluated (w) (cons (asx-score w) w))

(defun genetic-run (generations)
  (let* ((population (coerce (loop repeat 30 collect (evaluated (initial))) 'vector))
         (best (reduce (lambda (a b) (if (> (car b) (car a)) b a)) population)))
    (dotimes (generation generations)
      (let ((children (make-array 30)))
        (loop for i from 0 below 30 by 2 do
          (let ((a (tournament population)) (b (tournament population))
                (cross-p (< (random 1d0) 0.8d0)))
            (setf (aref children i) (evaluated (perturb (if cross-p (crossed a b) a) 0.1d0))
                  (aref children (1+ i)) (evaluated (perturb (if cross-p (crossed b a) b) 0.1d0)))))
        ;; 记录历史最好，但整代替换。Record the champion outside the next generation.
        (setf population children)
        (loop for child across children when (> (car child) (car best)) do (setf best child))))
    (values (car best) (cdr best))))

(defun genetic (&key (runs 8) (generations 5000))
  (repeat-best runs (lambda () (genetic-run generations))))

;; 第二份来源用自己的数据和比值目标。Keep the beam study separate from ASX.
(defun beam-score (w)
  (multiple-value-bind (ret risk) (statistics w *sample*) (/ ret risk)))

(defun beam ()
  ;; 每轮取前 10 个，再把 45 个不同配对的平均权重加入下一轮。
  ;; Keep parents and their pairwise means. Score the final pool as in main.py.
  (let ((pool (copy-list *starts*)))
    (dotimes (round 10)
      (let* ((parents (subseq (stable-sort pool #'> :key #'beam-score) 0 10))
             (children
               (loop for (a . others) on parents append
                 (loop for b in others collect
                   (normalize (map '(simple-array double-float (*))
                                   (lambda (x y) (/ (+ x y) 2d0)) a b))))))
        (setf pool (append parents children))))
    (let ((best (first (stable-sort pool #'> :key #'beam-score))))
      (values (beam-score best) best))))

(defun noisy-child (parent)
  ;; 用 Box–Muller 产生标准正态扰动，再按原代码缩放、裁剪、归一化。
  ;; Draw Gaussian noise with standard deviation 0.05 for each component.
  (let ((child (copy-seq parent)))
    (dotimes (i (length child) (normalize child))
      (let* ((radius (sqrt (* -2d0 (log (- 1d0 (random 1d0))))))
             (noise (* 0.05d0 radius (cos (* 2 pi (random 1d0))))))
        (setf (aref child i) (min 1d0 (+ (aref child i) noise)))))))

(defun random-beam ()
  ;; 原始实现 50 整除 15 得到 3，所以第一轮后有 45 个候选。
  ;; Each of the top 15 parents contributes three children. Replace the entire pool.
  (let ((pool (load-table "random-beam-start.txt" 15)))
    (dotimes (round 100)
      (let ((parents (subseq (stable-sort pool #'> :key #'beam-score) 0 15)))
        (setf pool (loop for parent in parents append
                     (loop repeat 3 collect (noisy-child parent))))))
    (let ((best (first (stable-sort pool #'> :key #'beam-score))))
      (values (beam-score best) best))))

(defun check ()
  (assert (< (abs (- (beam) 0.9563177626589134d0)) 1d-12))
  (multiple-value-bind (score w) (random-beam)
    (assert (and (= score (beam-score w)) (every (lambda (x) (>= x 0)) w)
                 (< (abs (- (reduce #'+ w) 1)) 1d-12))))
  (dolist (method '(hill anneal genetic))
    (multiple-value-bind (score w) (funcall method :runs 1)
      (assert (and (= (length w) 100) (every (lambda (x) (>= x 0)) w)
                   (< (abs (- (reduce #'+ w) 1)) 1d-12) (= score (asx-score w))))
      (format t "~&~A ~,9F~%" method score)))
  (beam))
