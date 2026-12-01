(ql:quickload '(:str :binding-arrows :hu.dwim.defclass-star :parseq :lparallel :alexandria))
(defpackage :advent (:use :cl :binding-arrows :hu.dwim.defclass-star))
(in-package :advent)
;;(declaim (optimize (speed 3) (safety 0) (debug 0) (compilation-speed 0) (space 0)))

(frog:report 
 (reduce #'*
         (mapcar #'car
                 (subseq 
                  (sort 
                   (alexandria:hash-table-alist
                    (loop with state = (serapeum:dict)
                          for i in (str:lines
                                    (frog:get-advent-of-code-input 2026 1))
                          do (incf (gethash (parse-integer i) state 0))
                          finally (return state)))
                   (lambda (l r) (> (cdr l) (cdr r))))
                  0 3))))

(frog:report 
 (reduce #'*
         (mapcar #'car
                 (subseq 
                  (sort 
                   (alexandria:hash-table-alist
                    (loop with state = (serapeum:dict)
                          for i in (str:lines
                                    (frog:get-advent-of-code-input 2026 1))
                          do (incf (gethash (parse-integer i) state 0))
                          finally (return state)))
                   (lambda (l r) (< (cdr l) (cdr r))))
                  0 3))))

