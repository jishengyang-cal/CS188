;;;; (load "finance-filtering.lisp")  (fin-filter:demo)
;;;; Felfernig et al., Developing Constraint-based Recommenders, Examples 1–4.
(defpackage :fin-filter
  (:use :cl)
  (:export :domains :violations :compatible :forward :ac3 :demo :products :third-witness))
(in-package :fin-filter)

;; 例 1–3：保留原表中的名称、收益率字段、风险、最低年限和机构。
;; Only filters activated by Example 2 are needed here.
(defun products ()
  (let* ((rows '((:savings 3 :low 1 :a) (:bonds 5 :medium 5 :b) (:equity 9 :high 10 :b)))
         (risk (remove-if-not (lambda (row) (eq (third row) :low)) rows))
         (term (remove-if-not (lambda (row) (< (fourth row) 3)) risk)))
    ;; 低风险已排除高风险，故初学者条件自动满足。客户还指定了储蓄。
    (remove-if-not (lambda (row) (eq (first row) :savings)) term)))

;; 例 4 是另一套规则。:top 指原文单列的 9% 档，与 :upper 分开编码。
;; Rows are (variable . domain). E1 fixes risk and return, leaving only duration open.
(defun domains (&optional e1)
  (copy-tree (if e1 '((:term :short :medium :long) (:risk :high) (:return :top))
                 '((:term :short :medium :long) (:risk :low :medium :high)
                   (:return :lower :middle :upper :top)))))

(defun violations (assignment &key drop-cr3)
  ;; 只检查两端都已知的规则，方便复用在部分赋值和完整赋值上。
  ;; An assignment is an association list of (variable value) pairs.
  (let ((risk (second (assoc :risk assignment)))
        (term (second (assoc :term assignment)))
        (band (second (assoc :return assignment))))
    (remove nil
      (list (and (eq risk :medium) (eq term :short) :cr1)
            (and (eq risk :high) term (not (eq term :long)) :cr2)
            (and (not drop-cr3) (eq term :long) band
                 (not (member band '(:middle :upper))) :cr3)
            (and (eq band :top) risk (not (eq risk :high)) :cr4)
            (and (eq band :upper) (eq risk :low) :cr5)))))

(defun compatible (x v y w)
  (null (violations (list (list x v) (list y w)))))

(defun forward (table x value)
  ;; 固定 x 后，只过滤一次。保留原表供下一个候选独立试算。
  ;; Remove the assigned variable and return fresh domains for its neighbors.
  (assert (member value (rest (assoc x table))))
  (loop for (y . options) in table unless (eq x y)
        collect (cons y (loop for w in options when (compatible x value y w) collect w))))

(defun ac3 (table &key trace)
  ;; 三个变量两两有约束。每个方向分别检查，只更新左端。
  ;; Every surviving value at X needs at least one supporting value at Y.
  (let* ((d (copy-tree table))
         (keys (mapcar #'first d))
         (queue (loop for x in keys append
                  (loop for y in keys unless (eq x y) collect (list x y)))))
    (when (some (lambda (row) (null (rest row))) d) (return-from ac3 (values nil d)))
    (loop while queue do
      (destructuring-bind (x y) (pop queue)
        (let* ((row (assoc x d)) (old (rest row))
               (kept (loop for v in old
                           when (some (lambda (w) (compatible x v y w)) (rest (assoc y d)))
                             collect v)))
          (unless (equal old kept)
            (when trace (format t "~&~A -> ~A: ~S => ~S~%" x y old kept))
            (setf (rest row) kept)
            (unless kept (return-from ac3 (values nil d)))
            ;; 右端缩小时，先前依赖它的检查可能失效。Requeue incoming arcs.
            (dolist (z keys)
              (let ((arc (list z x)))
                (unless (or (eq x z) (member arc queue :test #'equal))
                  (setf queue (append queue (list arc))))))))))
    (values t d)))

(defun third-witness ()
  ;; e1 的两个已知值满足 CR4、CR5，却找不到同时相容的第三个值。
  ;; Report the rule blocking each extension of the published test case.
  (let ((e1 (domains t)))
    (loop for term in (rest (first e1))
          collect (list term (violations (cons (list :term term) (rest e1)))))))

(defun demo ()
  (format t "~&Example 3: ~S~%" (products))
  (format t "Fix HIGH: ~S~%" (forward (domains) :risk :high))
  (format t "All domains: ~S~%" (multiple-value-list (ac3 (domains))))
  (format t "E1 extensions: ~S~%" (third-witness))
  (ac3 (domains t) :trace t))
