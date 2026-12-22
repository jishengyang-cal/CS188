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

;; 扩展练习：先选去哪几家店（子集），再决定访问顺序（排列）。
;; First choose which shops to visit (a subset), then choose their order (a permutation).
(defun all-subsets (items)
  ;; 空集也有一个子集，即它自己，所以递归起点是 (NIL)。
  ;; The empty set has one subset, itself. The base case therefore returns (NIL).
  (if (endp items) (list nil)
      (let ((rest-subsets (all-subsets (rest items))))
        (append (mapcar (lambda (s) (cons (first items) s)) rest-subsets)
                rest-subsets))))

(defun all-permutations (items)
  ;; 依次选一个元素打头，再排列剩余元素。每次递归都少一个元素。
  ;; Choose each item in turn as the first and permute the rest. Each recursive call has one fewer item.
  (if (endp items) (list nil)
      (loop for item in items append
            (mapcar (lambda (tail) (cons item tail))
                    (all-permutations (remove item items :count 1))))))

(defun shop-around-town (order town gas-cost)
  ;; 即使已经找到可行路线，也继续比较；更远的店可能让水果便宜很多。
  ;; Keep comparing feasible routes: lower fruit prices can justify a longer trip.
  (let ((names (mapcar #'fruit-shop-name (town-shops town)))
        (best-route nil) (best-cost nil))
    (dolist (subset (all-subsets names) best-route)
      (when (carries-order-p town order subset)
        (dolist (route (all-permutations subset))
          (let ((cost (route-price town order route gas-cost)))
            (when (or (null best-cost) (< cost best-cost))
              (setf best-cost cost best-route route))))))))
