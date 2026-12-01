(ql:quickload '(:str :binding-arrows :hu.dwim.defclass-star :parseq :lparallel :alexandria))
(defpackage :advent (:use :cl :binding-arrows :hu.dwim.defclass-star))
(in-package :advent)
(declaim (optimize (speed 3) (safety 0) (debug 0) (compilation-speed 0) (space 0)))

(defun day-1 (input comparator)
  (->> (loop with state = (serapeum:dict)
             for i in (str:lines input)
             do (incf (gethash (parse-integer i) state 0))
             finally (return state))
    (alexandria:hash-table-alist)
    (frog:sort-r (lambda (l r) (funcall comparator (cdr l) (cdr r))))
    (frog:subseq-r 0 3)
    (mapcar #'car)
    (reduce #'*)))

(frog:report (day-1 (frog:get-advent-of-code-input 2026 1) #'>))
(frog:report (day-1 (frog:get-advent-of-code-input 2026 1) #'<))

