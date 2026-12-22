;; Licensing Information:  You are free to use or extend these projects for
;; educational purposes provided that (1) you do not distribute or publish
;; solutions, (2) you retain this notice, and (3) you provide clear
;; attribution to UC Berkeley, including a link to http://ai.berkeley.edu.
;;
;; Attribution Information: The Pacman AI projects were developed at UC Berkeley.
;; The core projects and autograders were primarily created by John DeNero
;; (denero@cs.berkeley.edu) and Dan Klein (klein@cs.berkeley.edu).
;; Student side autograding was added by Brad Miller, Nick Hay, and
;; Pieter Abbeel (pabbeel@cs.berkeley.edu).

;; Q2：每行是 (水果名 每磅单价)。字符串按内容比较，用 STRING=。
;; Q2: Each entry is (fruit price-per-pound). STRING= compares fruit names by their contents.
(defparameter *fruit-prices*
  '(("apples" 2.00) ("oranges" 1.50) ("pears" 1.75)
    ("limes" 0.75) ("strawberries" 1.00)))

(defun buy-lots-of-fruit (order)
  ;; LOOP 将每个订单项拆成水果名和重量；SUM 把各项小计相加。
  ;; LOOP binds the fruit and weight from each order line. SUM adds up the line totals.
  (loop for (fruit pounds) in order
        for entry = (assoc fruit *fruit-prices* :test #'string=)
        unless entry do (error "没有 ~A 的单价。" fruit)
        sum (* pounds (second entry))))

;; (buy-lots-of-fruit '(("apples" 2) ("pears" 3) ("limes" 4))) => 12.25
