;;;; 本文件会自动加载同目录的 minimax.lisp，并立即执行所有测试。
;;;;
;;;; *LOAD-TRUENAME* 指向本测试文件，让脚本从别的目录启动时也能找到源码。
(load (merge-pathnames "minimax.lisp" *load-truename*))
(in-package :cs188-minimax)

;; 单独复查一棵树时，在加载本文件后输入下面的表达式。
;;   (mm::check-tree mm:*pruning-tree* :left 3 7)
;; 参数依次是树、预期动作、预期分数、预期叶子数，再往后可加搜索选项。
;; 双冒号访问包内的测试函数。断言通过时返回 NIL，失败时才会报错。
(defun check-tree (tree expected-move expected-score expected-leaves &rest options)
  (multiple-value-bind (move score stats) (apply #'solve-tree tree options)
    (assert (eql expected-move move))
    (assert (= expected-score score (tree-value tree)))
    (assert (= expected-leaves (getf stats :leaves)))))

;; 1. 先核对教材数据。关闭剪枝、开启剪枝、改变顺序应得到相同的根值。
(check-tree *choice-tree* :left -8 4 :prune nil)
(check-tree *pruning-tree* :left 3 9 :prune nil)
(check-tree *pruning-tree* :left 3 7)
(check-tree *ordered-tree* :left 3 5)
;; 2. 检查根已是终局、MIN 先走、零分平局，以及边界相等时的行为。
(check-tree -7 nil -7 1 :depth 0)
(check-tree '(:min (:a -2) (:b -5)) :b -5 2)
(check-tree '(:max (:a 0) (:b 0)) :a 0 2)
;; 左支先保证 3 分。右支第一次也读到 3，默认会跳过 4，关闭相等剪枝则读完。
(let ((tie '(:max (:left 3) (:right (:min (:a 3) (:b 4))))))
  (check-tree tie :left 3 2)
  (check-tree tie :left 3 3 :prune-equal nil))
;; 3. 检查升变前后的子力分。
(assert (= 1 (material-score 2 3 1 4)))
(assert (= 2 (material-score 3 2 1 4)))

;; 4. 每行数据是 (起始石子数 深度 预期动作 预期分数)。
;; 深度 NIL 表示完整搜索。动作 NIL 表示根已结束或尚未展开。
;; 验证非终局截断、恰在上限的终局，以及完整搜索的第一步。
(loop for (n depth action value) in '((5 0 nil 0) (5 1 1 0) (5 2 2 1)
                                       (5 nil 2 10) (1 1 1 10) (0 0 nil -10))
      do (multiple-value-bind (a v stats) (take-away n :depth depth)
           (assert (and (eql a action) (= v value)))
           (when (= (abs value) 10) (assert (zerop (getf stats :estimates))))))

;; 拿走 1 或 2 枚时，3 的倍数是先手必败局面。用这个独立推导校验。
(loop for n from 1 to 15
      for r = (mod n 3)
      do (multiple-value-bind (a v) (take-away n)
           (assert (= v (if (zerop r) -10 10)))
           (assert (= a (if (zerop r) 1 r)))))

;; 5. 用整数的八位三进制数生成测试树。每次 FLOOR 取出一位余数，
;; 减 1 后转换为叶子分数。输入 (mm::test-tree 0) 看全部叶子为 -1 的树。
;; 输入 (mm:solve-tree (mm::test-tree 42) :trace t) 可复查第 42 号树。
;; 三层二叉树有 8 个叶子。穷举每片叶子为 -1、0、1 的 3^8 种情况。
;; 用不剪枝的 tree-value 独立计算两支，再验证带剪枝的值和同分选择。
(defun test-tree (code)
  (labels ((next-leaf ()
             (multiple-value-bind (q r) (floor code 3)
               (setf code q)
               (1- r)))
           (branch (height)
             (if (zerop height)
                 (next-leaf)
                 (list (if (oddp height) :max :min)
                       (list :left (branch (1- height)))
                       (list :right (branch (1- height)))))))
    (branch 3)))

(dotimes (code (expt 3 8))
  (let* ((tree (test-tree code))
         (left (tree-value (second (second tree))))
         (right (tree-value (second (third tree)))))
    (dolist (equal-p '(t nil))
      (multiple-value-bind (a v stats) (solve-tree tree :prune-equal equal-p)
        (assert (= v (max left right)))
        (assert (eq a (if (>= left right) :left :right)))
        (assert (<= (getf stats :leaves) 8))))))
(format t "~&PASS: examples, depth limits, 15 take-away positions, 6561 trees x 2 pruning rules.~%")
