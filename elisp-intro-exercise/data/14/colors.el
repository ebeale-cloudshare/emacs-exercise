;;; colors.el --- sample definitions for chapter 14  -*- lexical-binding: t -*-

;; Another small file to count words and symbols in.

(defvar colors-known '(red green blue)
  "The colors this file knows about.")

(defun colors-known-p (color)
  "Return non-nil if COLOR is one of `colors-known'."
  (memq color colors-known))

(defun colors-add (color)
  "Add COLOR to `colors-known', unless it is there already.
Return the new list."
  (unless (colors-known-p color)
    (setq colors-known (cons color colors-known)))
  colors-known)

;;; colors.el ends here
