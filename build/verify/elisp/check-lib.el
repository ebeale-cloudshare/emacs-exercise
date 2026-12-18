;;; check-lib.el --- tiny assertion helpers for the batch Elisp checks  -*- lexical-binding: t -*-

;; Loaded before each check-*.el, in its own batch Emacs, by verify-nav.el
;; (Elisp port) or run_elisp.py (Python port).  Both set VERIFY_FILE to a
;; throwaway copy of the exercise file under test.

(require 'cl-lib)

(defvar verify-failures 0)

(defvar verify-file (getenv "VERIFY_FILE")
  "Absolute path of the scratch copy of the exercise file under test.")

(defun verify--plain (x)
  "X with text properties stripped, recursively through lists."
  (cond ((stringp x) (substring-no-properties x))
        ((consp x) (cons (verify--plain (car x)) (verify--plain (cdr x))))
        (t x)))

(defun verify (label got want)
  "Report LABEL as OK when GOT equals WANT (ignoring text properties)."
  (let* ((got (verify--plain got))
         (ok (equal got want)))
    (unless ok (cl-incf verify-failures))
    (princ (format "%s %s%s\n" (if ok "OK " "BAD") label
                   (if ok "" (format "\n  got:  %S\n  want: %S" got want))))))

(defmacro verify-safely (label &rest body)
  "Run BODY; if it signals, report LABEL as a failure and carry on."
  (declare (indent 1))
  `(condition-case err (progn ,@body)
     (error (cl-incf verify-failures)
            (princ (format "BAD %s\n  error: %S\n" ,label err)))))

(defun verify-skip (name why)
  "Report NAME as skipped because of WHY, and exit successfully."
  (princ (format "SKIP %s: %s\n" name why))
  (kill-emacs 0))

(defun verify-finish (name)
  (princ (format "%s: %s\n" name
                 (if (zerop verify-failures) "ALL OK"
                   (format "%d FAILED" verify-failures))))
  (kill-emacs (if (zerop verify-failures) 0 1)))

(provide 'check-lib)
