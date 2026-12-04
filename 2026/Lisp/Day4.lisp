(ql:quickload '(:str :binding-arrows :hu.dwim.defclass-star :parseq :lparallel :alexandria))
(defpackage :advent (:use :cl :binding-arrows :hu.dwim.defclass-star))
(in-package :advent)
(declaim (optimize (speed 3) (safety 0) (debug 0) (compilation-speed 0) (space 0)))

(defun parse-input (line)
  (loop with out = (list)
        for char across line
        for i from 0
        if (not (char= char #\?))
          do (push (cons i char) out)
        finally (return (nreverse out))))

(defun is-valid (checks len)
  "Try applying all the checks to a pattern of a given length.
We'll need to have one pattern we mutate instead of generating
every possible permutation."
  (loop with pattern = (make-array len :element-type 'character
                                       :initial-element #\Space)
        for (idx . check-char) in checks
        for resolved-idx = (mod idx len)
        for pattern-char = (aref pattern resolved-idx)
        ;; If we don't have a required char yet, use the check's char
        if (char= pattern-char #\Space) 
          do (setf (aref pattern resolved-idx) check-char)
        ;; Char set by other check, make sure it's still valid.
        else when (not (char= pattern-char check-char)) 
               (return nil)
        finally (return t)))

(defun min-valid (line)
  (loop with checks = (parse-input line)
        for len from 1 to (length line)
        if (is-valid checks len) do (return len)))

(defun solve-1 (input)
  (loop for line in (str:lines (str:trim input)) summing (min-valid line)))

;; Part 1
(frog:report (solve-1 (frog:get-advent-of-code-input 2026 4)))

;; Part 2
(frog:report (solve-1 (str:replace-all (list #\Newline) ""
                                       (frog:get-advent-of-code-input 2026 4))))
