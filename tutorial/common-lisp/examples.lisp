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

;; 运行：sbcl --script examples.lisp。ASSERT 失败会在对应表达式处报错。
;; Run with sbcl --script examples.lisp. A failed ASSERT reports the expression that failed.
(load (merge-pathnames "tutorial.lisp" *load-truename*))

;; Q1：包含负数和小数。
;; Q1 includes a negative number and a fractional value.
(assert (= 2 (add 1 1)))
(assert (= 5 (add 2 3)))
(assert (= 7.9 (add 10 -2.1)))

;; Q2：三个订单分别取自 food_price1/2/3.test。
;; Q2 uses the orders from food_price1.test, food_price2.test and food_price3.test.
(assert (= 12.25 (buy-lots-of-fruit '(("apples" 2) ("pears" 3) ("limes" 4)))))
(assert (= 14.75 (buy-lots-of-fruit '(("apples" 4) ("pears" 3) ("limes" 2)))))
(assert (= 6.4375 (buy-lots-of-fruit '(("apples" 1.25) ("pears" 1.50) ("limes" 1.75)))))

;; Q3：比较返回的店铺对象。第三个订单加入第三家店，再次比较。
;; Q3 checks which shop object is returned. The third order adds a third shop to the comparison.
(let* ((s1 (make-shop "shop1" '(("apples" 2) ("oranges" 1))))
       (s2 (make-shop "shop2" '(("apples" 1) ("oranges" 5))))
       (s3 (make-shop "shop3" '(("apples" 1.5) ("oranges" 2)))))
  (assert (eq s1 (shop-smart '(("apples" 1) ("oranges" 3)) (list s1 s2))))
  (assert (eq s2 (shop-smart '(("apples" 3)) (list s1 s2))))
  (assert (eq s3 (shop-smart '(("apples" 10) ("oranges" 3)) (list s1 s2 s3)))))
(format t "Q1–Q3：9 个用例全部通过。~%")

;; 扩展示例沿用 shopAroundTown.py 的价目表、距离和预期路线。
;; The route examples use the prices, distances and expected routes from shopAroundTown.py.
(let* ((shops (list (make-shop "shop1" '(("apples" 2) ("oranges" 1)))
                    (make-shop "shop2" '(("apples" 1) ("oranges" 5) ("limes" 3)))
                    (make-shop "shop3" '(("apples" 2) ("limes" 2)))))
       (town (make-town :shops shops :distances
                        '(("home" "shop1" 2) ("home" "shop2" 1) ("home" "shop3" 1)
                          ("shop1" "shop2" 2.5) ("shop1" "shop3" 2.5) ("shop2" "shop3" 1))))
       (order '(("apples" 1) ("oranges" 3) ("limes" 2))))
  (loop for gas in '(1 3 5 -1)
        for expected in '(("shop1" "shop2" "shop3") ("shop1" "shop3")
                          ("shop2") ("shop2" "shop1" "shop3"))
        for route = (shop-around-town order town gas)
        do (assert (equal route expected))
           (format t "每英里油费 ~D，路线 ~S~%" gas route)))
