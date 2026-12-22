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

;; 对应 Python 的 FruitShop。每家店保存名称和自己的价目表。
;; Like the Python FruitShop, each shop stores its name and its own price list.
(defstruct (fruit-shop (:constructor %make-shop (name prices))
                       (:print-object print-fruit-shop))
  name prices)

(defun print-fruit-shop (shop stream)
  ;; REPL 显示店铺对象时，用店名辨认结果。
  ;; Show the shop name when the REPL prints a shop object.
  (format stream "<FruitShop: ~A>" (fruit-shop-name shop)))

(defun make-shop (name prices)
  (format t "Welcome to ~A fruit shop~%" name)
  (%make-shop name prices))

(defun cost-per-pound (shop fruit)
  ;; ASSOC 找到 (水果名 单价)；找不到时返回 NIL，(second nil) 也是 NIL。
  ;; ASSOC finds the (fruit price) entry. A missing entry gives NIL, and (second nil) is also NIL.
  (second (assoc fruit (fruit-shop-prices shop) :test #'string=)))

(defun price-of-order (shop order)
  ;; 和 shop.py 一样，只累计本店有货的水果；单价 0 仍是有效价格。
  ;; As in shop.py, count only fruit stocked by this shop. Zero is a valid price.
  (loop for (fruit pounds) in order
        for price = (cost-per-pound shop fruit)
        when price sum (* price pounds)))
