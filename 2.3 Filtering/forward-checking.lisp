;;;; 前向检查 / Forward checking
;;;; (load "forward-checking.lisp")
;;;; (filtering:forward-demo)

;;; 值域与约束图 / Domains and constraint graph
;; 先看 (filtering:domains-demo) 的两个返回值。第一张表中 (:SA :RED :GREEN :BLUE)
;; 表示 SA 还有三种选择。第二张表中的 (:SA :V) 表示两地相邻，不能同色。
;; :SA 是关键字符号。ASSOC 按每行首项查找，REST 去掉地区名，留下颜色列表。
;; 特别注意 (:SA :BLUE) 表示只剩一个选择，(:SA) 表示没有选择，整行消失表示已经赋值。

(defpackage :filtering
  (:use :cl)
  (:export :domains-demo :forward-demo :support-demo :arc-demo :revise-demo
           :queue-demo :ac3-demo :restore-demo :complexity-demo :triangle-demo
           :node-demo :three-demo :k-demo :strong-demo :exercise-demo
           :forward :supported-p :arc-consistent-p :revise :ac3 :k-consistent-p
           :strong-consistent-p :australia :triangle))
(in-package :filtering)

;; 每行首项是变量，余下是候选颜色。只存一份无向边。
;; Each row holds a variable followed by its domain. Store each edge once.
(defparameter *edges*
  '((:wa :nt) (:wa :sa) (:nt :sa) (:nt :q) (:q :sa)
    (:q :nsw) (:sa :nsw) (:sa :v) (:nsw :v)))

(defun australia ()
  (loop for x in '(:wa :nt :sa :q :nsw :v)
        collect (list x :red :green :blue)))

(defun domain (x domains)
  (rest (or (assoc x domains) (error "Unknown variable ~S" x))))

(defun adjacent-p (x y edges)
  (some (lambda (edge) (and (member x edge) (member y edge) (not (eq x y)))) edges))

(defun domains-demo ()
  (let ((domains (australia)))
    (format t "~&SA: ~S~%" (domain :sa domains))
    (values domains *edges*)))

;;; 前向检查 / Forward checking
;; 在 SBCL 里分别运行下面两行。第一行返回初始表，第二行返回删掉 WA 后的新表。
;; (filtering:australia)
;; (filtering:forward (filtering:australia) :wa :red)
;; LOOP 的 (y . colors) 把每行拆成地区名和剩余颜色。遇到 WA 就跳过这一行。
;; NT、SA 与 WA 相邻，REMOVE 从它们的候选中排除红色。V 与 WA 不相邻，保留三色。
;; 第二次调用把上一步返回的表作为输入。Q 选绿后 NT 和 SA 都只剩蓝。
;; 此时两个地区都还没有赋值，所以基本前向检查到这里就停了。下一份代码会检查它们之间的边。

;; 每次返回新的未赋值表，只从相邻地区删除刚选的颜色。
;; A fresh table keeps the old branch available for backtracking.
(defun forward (domains x color &optional (edges *edges*))
  (assert (member color (domain x domains)))
  (loop for (y . colors) in domains unless (eq x y)
        collect (cons y (if (adjacent-p x y edges)
                            (remove color colors)
                            (copy-list colors)))))

(defun after-wa ()
  (forward (australia) :wa :red))

(defun after-q ()
  (forward (after-wa) :q :green))

(defun forward-demo ()
  (format t "~&WA=RED: ~S~%Q=GREEN: ~S~%" (after-wa) (after-q))
  ;; NT 和 SA 还未赋值，前向检查没有比较它们。Both still have blue.
  (after-q))
