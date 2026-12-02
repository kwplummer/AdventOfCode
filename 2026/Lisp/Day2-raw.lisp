(ql:quickload '(:str :binding-arrows :hu.dwim.defclass-star :parseq :lparallel :alexandria))
(defpackage :advent (:use :cl :binding-arrows :hu.dwim.defclass-star))
(in-package :advent)
(declaim (optimize (speed 3) (safety 0) (debug 0) (compilation-speed 0) (space 0)))

(defparameter *order* (coerce "roygbv" 'list))
(defparameter *double* (append *order* *order*))

(defun move (cur next) 
  (let* ((idx (position cur *double*))
         (next (position next *double* :start (1+ idx))))
    (- next idx)))

(defun part-1 (input)
  (loop with steps = 0
        with cur = #\r
        for next in (coerce input 'list)
        do (incf steps (move cur next))
           (setf cur next)
           finally (return steps)))

(part-1 (frog:get-advent-of-code-input 2026 2 :input-suffix "test1"))
(frog:get-advent-of-code-input 2026 2 :input-suffix "test2")
(frog:get-advent-of-code-input 2026 2 :input-suffix "test3")

(frog:report (part-1 (str:trim (frog:get-advent-of-code-input 2026 2))))
;;(frog:report (day-1 (frog:get-advent-of-code-input 2026 1) #'>))
;;(frog:report (day-1 (frog:get-advent-of-code-input 2026 1) #'<))

(defun rotate-left-n (lst n)
  (let ((n (mod n (length lst))))
    (if (zerop n)
        lst
        (append (nthcdr n lst) (subseq lst 0 n)))))

(defparameter *dist* (serapeum:dict
                      #\r (reverse (rotate-left-n *order* 1))
                      #\o (reverse (rotate-left-n *order* 2))
                      #\y (reverse (rotate-left-n *order* 3))
                      #\g (reverse (rotate-left-n *order* 4))
                      #\b (reverse (rotate-left-n *order* 5))
                      #\v (reverse (rotate-left-n *order* 6))))

(defun part-2 (input)
  (loop with steps = 0
        with current = #\r
        with remaining = (coerce input 'list)
        while remaining
        for max-dist = (gethash current *dist*)
        for next = (first (remove-if-not (lambda (c) (find c remaining)) max-dist))
        do (incf steps (move current next))
           (setf current next)
           (setf remaining (delete current remaining :count 1))
        finally (return steps)))

(frog:report (part-2 (str:trim (frog:get-advent-of-code-input 2026 2))))
