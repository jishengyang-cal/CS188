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

;; 从任意工作目录加载此文件即可。依赖路径相对于本文件。
;; Load this file from any working directory. Dependencies are resolved relative to this file.
(dolist (file '("addition.lisp" "buy-lots-of-fruit.lisp" "shop.lisp"
                "shop-smart.lisp" "town.lisp" "shop-around-town.lisp"))
  (load (merge-pathnames file *load-truename*)))
