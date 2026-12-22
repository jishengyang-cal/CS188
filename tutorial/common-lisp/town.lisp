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

;; 小镇由店铺列表和距离表组成。距离表的每行写成 (起点 终点 英里数)。
;; A town holds its shops and a distance table. Each entry is (start end miles).
(defstruct town shops distances)

(defun route-fruit-price (town fruit route)
  ;; route 只保存店名。沿途每家有货的店都是候选，取每磅最低价。
  ;; The route contains shop names. Find the lowest price per pound among visited shops that stock the fruit.
  (let ((best nil))
    (dolist (shop (town-shops town) best)
      (when (member (fruit-shop-name shop) route :test #'string=)
        (let ((price (cost-per-pound shop fruit)))
          (when (and price (or (null best) (< price best)))
            (setf best price)))))))

(defun carries-order-p (town order route)
  ;; EVERY 检查订单里的每种水果是否都能在沿途买到。
  ;; EVERY checks that each fruit in the order is available somewhere on the route.
  (every (lambda (item) (route-fruit-price town (first item) route)) order))

(defun town-distance (town from to)
  ;; 每对地点只需记录一次；也可以反向查找同一段路。
  ;; Store each pair of locations once and look it up in either direction.
  (flet ((lookup (a b)
           (loop for (start end miles) in (town-distances town)
                 when (and (string= a start) (string= b end)) return miles)))
    (or (lookup from to) (lookup to from)
        (error "缺少 ~A 与 ~A 之间的距离。" from to))))

(defun route-distance (town route)
  ;; 往返都要计程。空路线表示留在家里，里程为 0。
  ;; Include the return trip. An empty route stays at home and covers zero miles.
  (if (null route) 0
      (loop for (from to) on (append (list "home") route (list "home"))
            while to sum (town-distance town from to))))

(defun route-price (town order route gas-cost)
  ;; 总价 = 往返里程 × 每英里油费 + 各种水果的最低可购成本。
  ;; Add the round-trip fuel cost to the cost of buying each fruit at its lowest available price.
  ;; 按 town.py 的文档约定，缺货返回 NIL，避免把不完整的订单当成便宜路线。
  ;; As documented in town.py, return NIL for missing fruit so an incomplete order cannot win on price.
  (let ((total (* gas-cost (route-distance town route))))
    (dolist (item order total)
      (destructuring-bind (fruit pounds) item
        (let ((price (route-fruit-price town fruit route)))
          (unless price (return-from route-price nil))
          (incf total (* pounds price)))))))
