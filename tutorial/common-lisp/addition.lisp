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

;; Q1：把两个数相加。形参 a 和 b 分别接收调用者给出的两个实参。
;; Q1: Add two numbers. The parameters a and b hold the arguments supplied by the caller.
(defun add (a b)
  (+ a b))  ; 最后一个表达式的值就是函数的返回值。
            ;; The function returns the value of its last expression.
