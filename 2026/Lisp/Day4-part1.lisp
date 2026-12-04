(ql:quickload '(:str :binding-arrows :hu.dwim.defclass-star :parseq :lparallel :alexandria))
(defpackage :advent (:use :cl :binding-arrows :hu.dwim.defclass-star))
(in-package :advent)
(declaim (optimize (speed 3) (safety 0) (debug 0) (compilation-speed 0) (space 0)))

(defparameter *letters* (coerce "roygbv" 'list))
(defun repeat (n list) (loop repeat n append list))

(defclass* state () (len (pattern nil)))
(defmethod print-object ((obj state) stream)
  (print-unreadable-object (obj stream :type t)
    (with-slots (len pattern) obj
      (format stream "~A|~A" (length pattern)
              (repeat (ceiling len (length pattern)) pattern)))))


(defun append-char (state n)
  (with-slots (len pattern) state
    (make-instance 'state :len len :pattern (if pattern
                                                (append pattern (list n)) (list n)))))

(defun char-at (state n)
  (with-slots (pattern) state
    (nth (mod n (length pattern)) pattern)))

(defun parse-input (line)
  (loop with out = (list)
        for char across line
        for i from 0
        if (not (char= char #\?))
          do (push (cons i char) out)
        finally (return (nreverse out))))

(defun check (state checks)
  (loop for (idx . char) in checks
        if (not (equal char (char-at state idx)))
          do (return
               (values
                (if (> idx (length (pattern-of state)) idx) :invalid :valid)
                (length (pattern-of state)) idx))
        finally (return :complete)))

(defun encounter-letter (state l)
  (with-slots (len pattern) state
    (if (char= #\? l) (mapcar (lambda (c) (append-char state c)) *letters*) 
        (list (append-char state l)))))

(defun attempt (states input checks i)
  (loop with char = (if (< i (length input)) (char input i) nil)
        for state in states
        minimizing (case (check state checks)
                     (:invalid most-positive-fixnum)
                     (:complete (length (pattern-of state)))
                     (:valid (attempt (encounter-letter state char) input checks (1+ i))))))


(defun solve-1 (input)
  (loop for line in (str:lines (str:trim input))
        for checks = (parse-input line)
        summing (attempt (encounter-letter (make-instance 'state :len (length line)) (char line 0)) line checks 1)))

(frog:report (solve-1 (frog:get-advent-of-code-input 2026 4)))
