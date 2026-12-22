;;;; N 皇后 / N-Queens
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp03-queens.lisp")
;;;; (csp03:demo)
(defpackage :csp03
  (:use :cl)
  (:export :demo :solve :board :safe-p))
(in-package :csp03)

;; 列表按列记录行号，自动满足每列一个。One row number per column.
;; 例如 (3 1 4 2) 表示第 1 列的皇后在第 3 行。
(defun safe-p (rows row)
  ;; 从最近的一列向左比较。Check row and both diagonals.
  (loop for previous in (reverse rows) for distance from 1
        never (or (= previous row) (= (abs (- previous row)) distance))))

(defun solve (n)
  (check-type n (integer 1 *))
  ;; 放满 n 列才收集答案。Collect only boards with exactly n queens.
  (labels ((place (rows)
             (if (= (length rows) n)
                 (list rows)
                 (loop for row from 1 to n
                       when (safe-p rows row)
                         append (place (append rows (list row)))))))
    (place nil)))

;; 转换成教材的 0/1 二维数组。Convert to a binary matrix.
(defun board (rows)
  (let* ((n (length rows)) (grid (make-array (list n n) :initial-element 0)))
    (loop for row in rows for col from 0 do
      (setf (aref grid (1- row) col) 1))
    grid))

(defun demo ()
  (dolist (rows (solve 4))
    (format t "~&Rows ~a~%~s~%" rows (board rows))))
;; (length (csp03:solve 8)) => 92
