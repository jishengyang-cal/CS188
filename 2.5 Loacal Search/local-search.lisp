;;;; 2.5 四皇后局部搜索 / Local search for four queens
;;;; (load "local-search.lisp")
;;;; (csp-local:demo)  ; 复现笔记中的确定性步骤。随机练习见各节。
(defpackage :csp-local
  (:use :cl)
  (:export :conflicts :row-costs :min-conflicts :hill :restarts
           :probability :anneal :fitness :crossover :genetic :demo))
(in-package :csp-local)

;;; 棋盘与冲突 / Board and attacking pairs
;; (1 1 3 2) 表示第 1、2 列都在第 1 行。对外列号从 1 开始，NTH 从 0 开始。
;; One row per column. Convert the one-based column number only when indexing.
(defun row-at (board column)
  (nth (1- column) board))

(defun moved (board column row)
  ;; 每次只改副本，试算下一行时仍从同一张棋盘开始。
  (let ((copy (copy-list board)))
    (setf (nth (1- column) copy) row)
    copy))

(defun attack-p (x y other-x other-y)
  ;; 行号相同，或行差等于列差的绝对值。Different columns are guaranteed.
  (or (= y other-y) (= (abs (- y other-y)) (abs (- x other-x)))))

(defun conflicts (board)
  ;; 只检查右边的皇后，避免把 (1,2) 和 (2,1) 算两次。
  (loop for (row . right) on board for x from 1 sum
    (loop for other in right for j from (1+ x)
          count (attack-p x row j other))))

(defun attacks-at (board column row)
  ;; 只统计这枚皇后参与的冲突。其他皇后互相之间的冲突与选行无关。
  (loop for y in board for x from 1
        count (and (/= x column) (attack-p column row x y))))

(defun row-costs (board column)
  ;; (csp-local:row-costs '(1 1 3 2) 3) => (3 2 2 0)
  (assert (<= 1 column (length board)))
  (loop for row from 1 to (length board) collect (attacks-at board column row)))

(defun pick (items)
  (nth (random (length items)) items))

(defun random-board ()
  (loop repeat 4 collect (1+ (random 4))))

;;; 最少冲突法 / Min-conflicts
;; (csp-local:min-conflicts :board '(1 1 3 2) :trace t)
;; 每轮选一个有冲突的列。若多行同为最低分，随机选一行，原行也有资格入选。
(defun repair (board column)
  (let* ((scores (row-costs board column))
         (minimum (reduce #'min scores))
         (ties (loop for score in scores for row from 1
                     when (= score minimum) collect row)))
    (moved board column (if (rest ties) (pick ties) (first ties)))))

(defun min-conflicts (&key (board (random-board)) (steps 100) trace)
  ;; 每次修改后先检查是否成功，最后一次允许的移动也可能恰好解出。
  (check-type steps (integer 0 *))
  (loop for i from 0
        for columns = (loop for row in board for x from 1
                            when (plusp (attacks-at board x row)) collect x)
        do (when trace (format t "~&~D: ~S  conflicted columns=~S~%" i board columns))
           (when (null columns) (return (values board :solved i)))
           (when (= i steps) (return (values board :limit i)))
           (setf board (repair board (pick columns)))))

;;; 严格爬山 / Strict hill climbing
;; (csp-local:hill '(1 3 4 2)) => (1 3 4 2), :STUCK, 0
;; 检查全部 4×3 个邻居。只有严格减少冲突的移动才能进入候选表。
(defun hill (board &key stochastic)
  (loop for i from 0 for cost = (conflicts board) do
    (when (zerop cost) (return (values board :solved i)))
    (let ((better nil))
      (loop for old in board for x from 1 do
        (loop for y from 1 to (length board) unless (= old y) do
          (let ((next (moved board x y)))
            (when (< (conflicts next) cost) (push next better)))))
      (unless better (return (values board :stuck i)))
      ;; 随机爬山只在改善方向中抽取；最陡上升选择冲突最少的邻居。
      (setf board (if stochastic (pick better)
                      (first (stable-sort better #'< :key #'conflicts)))))))

(defun restarts (&optional (runs 10))
  ;; 每次重新摆放全部皇后，保留最好棋盘。用完次数也可能没有解。
  (check-type runs (integer 1 *))
  (loop with best = nil for i from 1 to runs
        for board = (hill (random-board))
        when (or (null best) (< (conflicts board) (conflicts best))) do (setf best board)
        when (zerop (conflicts best)) return (values best :solved i)
        finally (return (values best :limit runs))))

;;; 模拟退火 / Simulated annealing
;; (csp-local:probability 1 2 10) => 约 0.9048。参数是冲突数、冲突数、温度。
(defun probability (old new temperature)
  (assert (plusp temperature))
  (if (<= new old) 1d0 (exp (/ (- old new) (float temperature 1d0)))))

(defun random-neighbor (board)
  ;; 选一列，再从其他行中抽一行。遗传算法也用这一步实现变异。
  (let* ((n (length board)) (x (1+ (random n)))
         (rows (loop for y from 1 to n unless (= y (row-at board x)) collect y)))
    (moved board x (pick rows))))

(defun anneal (&key (board (random-board)) (steps 100) (temp 10d0) (cool 0.95d0) trace)
  ;; (csp-local:anneal :board '(1 3 4 2) :trace t)
  ;; 每轮只提议一个邻居。u 小于接受概率就执行，否则原地等待。两种情况都会降温。
  (assert (and (plusp temp) (< 0 cool 1)))
  (check-type steps (integer 0 *))
  (loop for i from 0 for cost = (conflicts board) do
    (when (zerop cost) (return (values board :solved i)))
    (when (or (= i steps) (zerop temp)) (return (values board :limit i)))
    (let* ((next (random-neighbor board))
           (p (probability cost (conflicts next) temp))
           (u (random 1d0)))
      (when trace
        (format t "~&~S -> ~S  T=~,3F p=~,4F u=~,4F ~A~%"
                board next temp p u (if (< u p) :move :stay)))
      (when (< u p) (setf board next))
      (setf temp (* temp cool)))))

;;; 遗传算法 / Genetic algorithm
(defun fitness (board)
  ;; 四皇后共 6 对。冲突越少，轮盘抽取时分到的票越多。
  (let ((n (length board))) (- (/ (* n (1- n)) 2) (conflicts board))))

(defun parent (population)
  (let ((total (reduce #'+ population :key #'fitness)))
    ;; 如果全员都是 0 分，则改为均匀抽取，避免 (random 0)。
    (if (zerop total) (pick population)
        (loop with ticket = (random total) for board in population
              when (minusp (decf ticket (fitness board))) return board))))

(defun crossover (a b cut)
  ;; 切点 2 表示前两列来自 A，其余来自 B。SUBSEQ 的结束下标不包含在内。
  (assert (and (= (length a) (length b)) (< 0 cut (length a))))
  (append (subseq a 0 cut) (subseq b cut)))

(defun genetic (&key (size 20) (generations 100) (rate 0.1d0) trace)
  ;; (csp-local:genetic :trace t) 每代输出当前最佳个体及其安全对数。
  ;; 每个子代独立决定是否变异。整代替换，所以某一代的最高分也可能下降。
  (check-type size (integer 2 *))
  (check-type generations (integer 0 *))
  (assert (<= 0 rate 1))
  (loop with population = (loop repeat size collect (random-board))
        for gen from 0
        for best = (first (stable-sort (copy-list population) #'> :key #'fitness))
        do (when trace (format t "~&Generation ~D: ~S ~D/6~%" gen best (fitness best)))
           (when (zerop (conflicts best)) (return (values best :solved gen)))
           (when (= gen generations) (return (values best :limit gen)))
           (setf population
                 (loop repeat size
                       for child = (crossover (parent population) (parent population)
                                              (1+ (random 3)))
                       collect (if (< (random 1d0) rate) (random-neighbor child) child)))))

;;; 固定笔记中的选列顺序，便于逐步核对。Replay the two choices in the notes.
(defun demo ()
  (let ((board '(1 1 3 2)))
    (dolist (column '(3 1))
      (format t "~&~S pairs=~D  column=~D row-costs=~S~%"
              board (conflicts board) column (row-costs board column))
      (setf board (repair board column)))
    (format t "Final ~S pairs=~D~%" board (conflicts board)))
  (multiple-value-bind (board status) (hill '(1 3 4 2))
    (format t "Hill: ~S ~A~%" board status))
  (dolist (temp '(10 1 0.1d0))
    (format t "T=~A  P(1 -> 2)=~,8F~%" temp (probability 1 2 temp)))
  (let ((child (crossover '(3 1 2 4) '(1 1 4 2) 2)))
    (format t "Child ~S fitness=~D/6~%" child (fitness child))
    child))
