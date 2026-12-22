;;;; 1.5.4 八皇后遗传算法 / Genetic algorithm for eight queens
;;;; (load "genetic-queens.lisp")
;;;; (queens:demo)
;;;; 每列一个皇后，列表元素为行号。One queen per column, each gene is a row.
;;;; (2 4 7 4 8 5 5 2) 表示第一列在第二行，第二列在第四行，依此类推。
(defpackage :queens
  (:use :cl) (:export :individual :fitness :select-parent :crossover :mutate :run :demo))
(in-package :queens)

;;; 1. 随机生成一个棋盘。Generate a random board.
(defun individual ()
  (loop repeat 8 collect (1+ (random 8))))

;;; 2. 数一数互不攻击的皇后对。Count safe pairs. Maximum = 8*7/2 = 28.
;;; 列不同，只需检查同行、同对角线。Diagonal if row gap equals column gap.
(defun fitness (board)
  (assert (and (= (length board) 8)
               (every (lambda (r) (typep r '(integer 1 8))) board)))
  (loop for i from 0 below 8 sum
    (loop for j from (1+ i) below 8
          for gap = (abs (- (nth i board) (nth j board)))
          count (and (/= gap 0) (/= gap (- j i))))))

;;; 3. 轮盘选择，每分一张票。Roulette selection, one ticket per point.
(defun select-parent (population)
  (let* ((weights (mapcar #'fitness population))
         (total (reduce #'+ weights)))
    (if (zerop total)
        (nth (random (length population)) population)
        (let ((ticket (random total)))
          (loop for board in population for weight in weights
                when (< ticket weight) return board
                do (decf ticket weight))))))

;;; 4. 取第一个亲本的前 cut 列，其余取第二个。Single-point crossover.
(defun crossover (a b cut)
  (check-type cut (integer 1 7))
  (append (subseq a 0 cut) (subseq b cut)))

;;; 5. 移动一列的皇后，保留原列表。Move one queen to a different row on a copy.
(defun mutate (board)
  (let* ((child (copy-list board)) (i (random 8)) (old (nth i child)))
    ;; 增加 1 至 7 后循环到 1 至 8。Wrap around, always changing the row.
    (setf (nth i child) (1+ (mod (+ old (random 7)) 8)))
    child))

;;; 6. 产生一个孩子。Each child has a chance to mutate.
(defun offspring (population rate)
  (let ((child (crossover (select-parent population)
                          (select-parent population) (1+ (random 7)))))
    (if (< (random 1d0) rate) (mutate child) child)))

;;; 7. 演化。额外保留最佳个体，避免丢失已有成果。Elitism keeps one champion.
;;; 返回棋盘、分数和代数。Return board, score and generation. Success requires 28.
(defun run (&key (size 40) (generations 200) (rate 0.3d0) (trace t))
  (check-type size (integer 2 *))
  (check-type generations (integer 0 *))
  (assert (<= 0 rate 1))
  (let ((population (loop repeat size collect (individual))) (previous -1))
    (loop for gen from 0 to generations do
      (setf population (stable-sort population #'> :key #'fitness))
      (let* ((best (first population))
             (score (fitness best)))
        ;; 排序后保留完整列表的表头。Use the sorted population for selection.
        ;; 下方每代用新列表替换种群。Replace the population each generation.
        (when (and trace (> score previous))
          (format t "~&Generation ~d  score=~d/28  ~a~%" gen score best))
        (setf previous score)
        (when (or (= score 28) (= gen generations))
          (when trace (format t "~a~%" (if (= score 28) "Solved" "Limit reached")))
          (return (values best score gen)))
        (setf population
              (cons best (loop repeat (1- size) collect (offspring population rate))))))))

(defun demo ()
  (let ((*random-state* #+sbcl (sb-ext:seed-random-state 20)
                        #-sbcl (make-random-state t))
        (a '(2 4 7 4 8 5 5 2)) (b '(3 2 7 5 2 4 1 1)))
    (let ((child (crossover a b 4)))
      (format t "~&Parents ~a and ~a~%Child ~a~%Mutation ~a~%" a b child (mutate child)))
    (run)))
;; (queens:fitness '(1 1 1 1 1 1 1 1)) => 0
;; (queens:fitness '(1 5 8 6 3 7 2 4)) => 28
