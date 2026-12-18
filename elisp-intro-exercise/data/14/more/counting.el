;;; counting.el --- sample definitions for chapter 14  -*- lexical-binding: t -*-

;; This one lives in a folder of its own, for the file-finding
;; exercise.

(defun counting-up (n)
  "Return a list of the numbers from 1 to N."
  (number-sequence 1 n))

(defun counting-sum (numbers)
  "Add up NUMBERS."
  (apply #'+ numbers))

;;; counting.el ends here
