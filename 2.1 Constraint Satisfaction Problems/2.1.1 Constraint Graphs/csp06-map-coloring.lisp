;;;; 地图着色 / Map coloring
;;;; 在 SBCL 中运行 / Run in SBCL
;;;; (load "csp06-map-coloring.lisp")
;;;; (csp06:demo)
(defpackage :csp06
  (:use :cl)
  (:export :demo :solve :valid-p))
(in-package :csp06)

;; 边的两端必须不同色。Adjacent regions must differ.
(defparameter *edges* '((:a :b) (:a :c) (:b :c) (:b :d) (:c :d)))
(defparameter *colors* '(:red :green :blue))

(defun valid-p (a b c d)
  (let ((assignment (list :a a :b b :c c :d d)))
    (and (every (lambda (x) (member x *colors*)) (list a b c d))
         (loop for (u v) in *edges*
               always (not (eq (getf assignment u) (getf assignment v)))))))

;; 每个解的顺序是 A B C D。Each solution lists colors in A B C D order.
(defun solve ()
  (let ((answers nil))
    (dolist (a *colors*)
      (dolist (b *colors*)
        (dolist (c *colors*)
          (dolist (d *colors*)
            (when (valid-p a b c d) (push (list a b c d) answers))))))
    (reverse answers)))

(defun demo ()
  (let ((answers (solve)))
    (format t "~&A B C D  (~d solutions)~%" (length answers))
    (dolist (item answers) (format t "~s~%" item))))
;; (csp06:valid-p :red :green :blue :red) => T
