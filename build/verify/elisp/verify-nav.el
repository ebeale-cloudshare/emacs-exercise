;;; verify-nav.el --- run the navigation tutorials' check-*.el files  -*- lexical-binding: t -*-

;; Each check-NAME.el runs in its own batch Emacs, after check-lib.el, with
;; VERIFY_FILE set to a scratch copy of its exercise file.  The Python
;; port's run_elisp.py runs the same files the same way.

(require 'verify-common)

(defconst verify-nav-tests
  '(("info" . "info-nav-exercise.info")
    ("org" . "org-mode-nav-exercise.org")
    ("babel" . "org-babel-nav-exercise.org")
    ("tangle" . "org-babel-tangle-exercise")
    ("elisp-intro" . "elisp-intro-exercise")
    ("elisp-intro-book" . "elisp-intro-book")
    ("elisp-manual-book" . "elisp-manual-book")
    ("org-manual-book" . "org-manual-book")
    ("eieio-book" . "eieio-book")
    ("ert-book" . "ert-book")
    ("cl-lib-book" . "cl-lib-book")
    ("eieio-course" . "eieio-exercise")
    ("ert-course" . "ert-exercise")
    ("cl-lib-course" . "cl-lib-exercise")
    ("dired-nav" . "dired-nav-exercise.txt")
    ("config-golf" . "config-golf.txt")
    ("window-golf" . "window-golf.txt")
    ("org-workflow" . "org-workflow-exercise.org")
    ("magit-nav" . "magit-nav-exercise.txt")
    ("magit-golf" . "magit-golf.txt"))
  "Check name -> the exercise file it checks.")

(defun verify-nav (name)
  "Run check-NAME.el on a copy of its exercise file.  Return t on success."
  (let ((file (or (cdr (assoc name verify-nav-tests))
                  (error "No navigation check named %s" name))))
    (verify-with-copy (work file)
      (pcase-let ((`(,exit ,out ,err)
                   (verify-run-emacs
                    (list "-l" (expand-file-name "check-lib.el" verify-dir)
                          "-l" (expand-file-name (format "check-%s.el" name) verify-dir))
                    :timeout 600 :env (list (concat "VERIFY_FILE=" work)))))
        (verify-out "%s" out)
        (unless (or (eql exit 0) (string-suffix-p "FAILED" (string-trim-right out)))
          ;; Crashed before check-lib's summary line: show why.
          (verify-out "BAD %s crashed (exit %S):\n%s\n" name exit (verify-tail err 800)))
        (eql exit 0)))))

(provide 'verify-nav)
;;; verify-nav.el ends here
