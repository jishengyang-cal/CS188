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

;; Q3：把整份订单交给一家店，逐店比较订单总价，返回店铺对象。
;; Q3: Price the whole order at each shop and return the shop with the lowest total.
(defun shop-smart (order shops)
  (let ((best-shop nil) (best-price nil))
    (dolist (shop shops best-shop)
      (let ((price (price-of-order shop order)))
        ;; 首家店建立比较基准；严格小于才替换，因此平价时保留先遇到的店。
        ;; Use the first shop as the baseline. A strict comparison keeps the first shop in a tie.
        (when (or (null best-price) (< price best-price))
          (setf best-shop shop
                best-price price))))))
