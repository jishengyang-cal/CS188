;;;; CS188 3.4 一般博弈（General Games）
;;;;   (load "CS188-3.4-General-Games.lisp")
;;;;   (gg:demo)     ; 打印教材图中 7 个决策节点的选择，返回 (5 2 5)
;;;;
;;;; 单独练习最右侧的绿色节点
;;;;   (gg:choose :green '(7 7 1) '(5 2 5))  ; => (5 2 5)
;;;;   (gg:choose :red   '(7 7 1) '(5 2 5))  ; => (7 7 1)
;;;; 同一对结果，换一个行动方，选择就可能改变。

(defpackage :cs188-general-games
  (:nicknames :gg)
  (:use :cl)
  (:export :choose :demo))
(in-package :cs188-general-games)

;; 元组始终按 (红 蓝 绿) 排列。每位玩家只看自己的那一项。
(defun score (player payoff)
  (ecase player
    (:red   (first payoff))
    (:blue  (second payoff))
    (:green (third payoff))))

;; 比较两个数字，返回获选的整个元组，让上一层也能读到自己的分数。
;; 同分时约定选左。可选参数 label 用于在演示时标出节点名称。
(defun choose (player left right &optional label)
  (let* ((a (score player left))
         (b (score player right))
         (left-p (>= a b))
         (winner (if left-p left right)))
    (when label
      (format t "~&~A  左 ~D，右 ~D，选~A，返回 ~S~%"
              label a b (if left-p "左" "右") winner))
    winner))

;; LET* 按顺序计算，后面的变量可以使用前面已经得到的结果。
;; 从叶子向上算，正好对应本章 Markdown 中的三步。
(defun demo ()
  (let* (;; 第一步，绿方比较第三项。绿 4 看到 1 < 5，所以选右。
         (g1 (choose :green '(1 6 6) '(7 1 2) "绿 1"))
         (g2 (choose :green '(6 1 2) '(7 2 1) "绿 2"))
         (g3 (choose :green '(5 1 7) '(1 5 2) "绿 3"))
         (g4 (choose :green '(7 7 1) '(5 2 5) "绿 4"))
         ;; 第二步，蓝方比较第二项。蓝 2 比较 g3 的 1 和 g4 的 2。
         (b1 (choose :blue g1 g2 "蓝 1"))
         (b2 (choose :blue g3 g4 "蓝 2")))
    ;; 第三步，红方比较第一项。左边得 1，右边得 5。
    ;; 从根往下走，最终路径为红选右、蓝选右、绿选右。
    (choose :red b1 b2 "红方")))
