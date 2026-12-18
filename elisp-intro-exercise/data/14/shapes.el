;;; shapes.el --- sample definitions for chapter 14  -*- lexical-binding: t -*-

;; A small file to count words and symbols in.  Nothing loads it.

(defun shapes-square (side)
  "Return the area of a square with sides SIDE long."
  (* side side))

(defun shapes-rectangle (width height)
  "Return the area of a WIDTH by HEIGHT rectangle."
  (* width height))

(defvar shapes-unit "cm"
  "The unit that sizes are measured in.")

(defun shapes-describe (name area)
  "Return a sentence saying shape NAME has AREA square units."
  (format "A %s of %d square %s." name area shapes-unit))

;;; shapes.el ends here
