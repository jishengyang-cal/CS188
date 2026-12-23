;;;; (load "finance-local.lisp")  (fin-local:demo)
;;;; Financial rules: Felfernig et al., Example 4. Search methods: CS188 §2.5.
(unless (find-package :fin-filter)
  (load (merge-pathnames "../../2.3 Filtering/finance/finance-filtering.lisp" *load-truename*)))
(defpackage :fin-local
  (:use :cl :fin-filter) (:shadow :demo)
  (:export :run :genetic :term-costs :demo))
(in-package :fin-local)

;; 以违反的规则条数作为成本。E1 的风险和回报固定，只能改期限。
;; A zero score means every active rule holds. Only vary fields with multiple options.
(defun cost (state drop-cr3)
  (length (violations state :drop-cr3 drop-cr3)))

(defun pick (items) (nth (random (length items)) items))

(defun initial (d)
  (loop for (x . choices) in d collect (list x (pick choices))))

(defun candidates (state row)
  ;; 每次仅替换一个字段。Include the current value when scoring repairs.
  (loop for v in (rest row)
        collect (substitute (list (first row) v) (first row) state :key #'first)))

(defun term-costs (&key drop-cr3)
  ;; 完整扫描原文 e1 的三种期限，得到独立于随机搜索的确切结论。
  (let ((d (domains t)))
    (loop for term in (rest (first d))
          collect (list term (cost (cons (list :term term) (rest d)) drop-cr3)))))

(defun best (states drop-cr3)
  ;; 并列最低分时等概率选取。Choose among ties to allow sideways repairs.
  (let ((minimum (loop for s in states minimize (cost s drop-cr3))))
    (pick (loop for s in states when (= (cost s drop-cr3) minimum) collect s))))

(defun run (method &key (e1 t) drop-cr3 (steps 100) (temp 10d0) (cool 0.95d0) trace)
  (check-type steps (integer 0 *))
  (assert (and (plusp temp) (< 0 cool 1)))
  (let* ((d (domains e1)) (state (initial d))
         (rows (remove-if-not #'cddr d)))
    (loop for i from 0 for old = (cost state drop-cr3) do
      (when trace (format t "~&~D ~S broken=~S~%" i state (violations state :drop-cr3 drop-cr3)))
      (when (zerop old) (return (values state :solved i)))
      (when (= i steps) (return (values state :limit i)))
      (ecase method
        (:min-conflicts
         ;; 只从参与冲突的可变字段中选。改变字段会影响与它相关的规则。
         ;; A violated binary constraint is visible on its two endpoints alone.
         (let ((bad (loop for row in rows
                          for pair = (assoc (first row) state)
                          when (some (lambda (other)
                                       (and (not (eq pair other))
                                            (plusp (cost (list pair other) drop-cr3)))) state)
                            collect row)))
           (unless bad (return (values state :stuck i)))
           (setf state (best (candidates state (pick bad)) drop-cr3))))
        (:hill
         ;; 比较所有单字段邻居。Strict descent accepts only a lower conflict count.
         (let ((next (best (loop for row in rows append (candidates state row)) drop-cr3)))
           (unless (< (cost next drop-cr3) old) (return (values state :stuck i)))
           (setf state next)))
        (:anneal
         ;; 等分可走，变差时用 exp(-delta/T) 决定。Cooling follows the course example.
         (let* ((next (pick (remove state (candidates state (pick rows)) :test #'equal)))
                (delta (- (cost next drop-cr3) old)))
           (when (or (<= delta 0) (< (random 1d0) (exp (/ (- delta) temp))))
             (setf state next))
           (setf temp (* temp cool))))))))

(defun genetic (&key (size 20) (generations 100) (rate 0.1d0) (e1 t) drop-cr3)
  ;; 三个基因依次是期限、风险、收益档。固定字段不会发生变异。
  ;; Fitness counts satisfied rules. Crossover preserves the order of the three fields.
  (check-type size (integer 2 *))
  (check-type generations (integer 0 *))
  (assert (<= 0 rate 1))
  (let* ((d (domains e1)) (rows (remove-if-not #'cddr d))
         (popn (loop repeat size collect (initial d))))
    (labels ((fitness (s) (- (if drop-cr3 4 5) (cost s drop-cr3)))
             (parent ()
               (let ((total (reduce #'+ popn :key #'fitness)))
                 (if (zerop total) (pick popn)
                     (loop with ticket = (random total) for s in popn
                           when (minusp (decf ticket (fitness s))) return s))))
             (child ()
               (let* ((cut (1+ (random 2)))
                      (s (append (subseq (parent) 0 cut) (nthcdr cut (parent)))))
                 (if (< (random 1d0) rate)
                     (pick (remove s (candidates s (pick rows)) :test #'equal))
                     s))))
      (loop for g from 0 for winner = (best popn drop-cr3) do
        (when (zerop (cost winner drop-cr3)) (return (values winner :solved g)))
        (when (= g generations) (return (values winner :limit g)))
        (setf popn (loop repeat size collect (child)))))))

(defun demo ()
  (format t "~&E1: ~S~%Without CR3: ~S~%" (term-costs) (term-costs :drop-cr3 t))
  (dolist (method '(:min-conflicts :hill :anneal))
    (format t "~A ~S~%" method (multiple-value-list (run method))))
  (format t "Genetic ~S~%" (multiple-value-list (genetic)))
  (run :min-conflicts :drop-cr3 t :trace t))
