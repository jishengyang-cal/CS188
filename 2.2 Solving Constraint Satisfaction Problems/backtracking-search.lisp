;;;; CS 188  2.2 回溯搜索 / Backtracking Search
;;;; 在 SBCL 提示符下逐行输入 / Run in the SBCL REPL
;;;; (load "backtracking-search.lisp")
;;;; (bt-demo)             ; 有解 / Solvable
;;;; (bt-demo :two-colors) ; 无解 / Unsatisfiable
;;;; UTF-8, Common Lisp, 无外部依赖 / No dependencies

(in-package :cl-user)

;;; 1. 建模 / Model
;;; A、B、C 两两相邻，必须颜色各异。C 不能用蓝色。
;;; All three regions touch. C may only use red or green.
;;; 每行首项是变量，其余为候选值。按列表顺序尝试。
;;; Each entry lists a variable followed by its values in trial order.
(defparameter *bt-domains*
  '((:a :red :green :blue)
    (:b :red :green :blue)
    (:c :red :green)))

;;; 2. 检查约束 / Check constraints
;;; assigned 存放 (地区 颜色) 对。SECOND 取出每一对的颜色。
;;; SECOND extracts the color from each (region color) pair.
;;; 这里只有三个两两相邻的地区，一般地图只检查相邻地区。
;;; For a general map, check only the assigned neighbors.
(defun bt-allowed-p (color assigned)
  (not (find color assigned :key #'second)))

;; (bt-allowed-p :red   '((:a :red)))  => NIL
;; (bt-allowed-p :green '((:a :red)))  => T

;;; 3. 深度优先地逐个赋值 / Assign one variable at a time, depth first.
;;; remaining 是未着色地区，assigned 是已经做出的选择。
;;; REMAINING holds uncolored regions. ASSIGNED holds earlier choices.
(defun bt-solve (&optional (remaining *bt-domains*) (assigned nil))
  ;; 递归终点。新选择加在表头，所以返回时反转一次。
  ;; Base case. Reverse the newest-first list to restore A, B, C order.
  (when (null remaining)
    (return-from bt-solve (reverse assigned)))

  (let* ((entry (first remaining))
         (region (first entry))
         (colors (rest entry)))
    (dolist (color colors)
      (format t "~&Try ~a = ~a  " region color)
      (if (not (bt-allowed-p color assigned))
          ;; 剪枝。当前颜色冲突，留在本层。Skip a conflicting color.
          (format t "SKIP~%")
          (progn
            ;; 暂时保留，再给下一个地区着色。Keep and recurse.
            (format t "KEEP~%")
            (let* ((next (cons (list region color) assigned))
                   (answer (bt-solve (rest remaining) next)))
              ;; 有解就逐层返回。Propagate the first solution.
              (when answer (return-from bt-solve answer))
              ;; 下层无解。CONS 没有修改 assigned，直接试下一个颜色。
              ;; Backtrack. CONS preserved the old list, so no deletion is needed.
              (format t "BACKTRACK: undo ~a = ~a~%" region color)))))
    ;; 本层所有颜色都试完了。Return failure to the caller.
    nil))

;;; 4. 可重复演示 / Repeatable demonstrations
;;; 两色示例使用独立值域，不改变默认设置。Keep the default domains intact.
(defun bt-demo (&optional (mode :three-colors))
  (let* ((domains (ecase mode
                    (:three-colors *bt-domains*)
                    (:two-colors '((:a :red :green)
                                   (:b :red :green)
                                   (:c :red :green)))))
         (result (bt-solve domains)))
    (format t "~&~a~%" (if result "SOLVED" "NO SOLUTION"))
    result))

;;; 练习 / Exercise
;;; 把 B 的蓝色提前，观察是否还要回溯。Try blue first for B.
;;; (bt-solve '((:a :red :green :blue)
;;;             (:b :blue :red :green)
;;;             (:c :red :green)))
