;;; run.el --- run the Elisp exercise verifiers  -*- lexical-binding: t -*-

;; From a shell, at the project root:
;;
;;   emacs --batch -Q -l build/verify/elisp/run.el              # everything
;;   emacs --batch -Q -l build/verify/elisp/run.el --no-pty     # skip the terminal test
;;   emacs --batch -Q -l build/verify/elisp/run.el golf 05 18   # one verifier, some holes
;;   emacs --batch -Q -l build/verify/elisp/run.el help        # list the checks
;;
;; (Not --help: Emacs answers that one itself, before run.el sees it.)
;;
;; The exit code is 0 only when every check passed.
;;
;; Inside Emacs: M-x load-file RET build/verify/elisp/run.el RET, then
;; M-x verify-all (C-u M-x verify-all skips the terminal test) or
;; M-x verify-one.  Output goes to the *verify* buffer; Emacs is busy
;; until the run finishes.
;;
;; Nothing here writes to the project: all work happens on copies in temp
;; dirs.  The Emacs under test is the one running this file, unless the
;; EMACS environment variable names another executable.

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'verify-common)
(require 'verify-golf)
(require 'verify-dired-golf)
(require 'verify-regexp)
(require 'verify-nav)
(require 'verify-pty)

(defun verify-info-build (&optional _only)
  "Rebuild the Info file from source in a temp dir and compare bytes.
Runs build/build-info.el in its own batch Emacs, the way you would."
  (let* ((dir (make-temp-file "emacs-exercise-verify-" t))
         (out (expand-file-name "out.info" dir)))
    (unwind-protect
        (pcase-let* ((`(,exit ,stdout ,stderr)
                      (verify-run-emacs
                       (list "-l" (verify-project-file "build/build-info.el")
                             (verify-project-file "build/info-nav-exercise.src")
                             out)))
                     (same (and (eql exit 0)
                                (equal (verify--bytes out)
                                       (verify--bytes
                                        (verify-project-file "info-nav-exercise.info"))))))
          (verify-out "%s" stdout)
          (unless (eql exit 0) (verify-out "%s" (verify-tail stderr 800)))
          (verify-out "%s build-info.el output is byte-identical to info-nav-exercise.info%s\n"
                      (if same "OK " "BAD") (if same "" ": rerun build/build-info.el"))
          same)
      (delete-directory dir t))))

(defun verify-book-build (book &optional _only)
  "Rebuild BOOK/ in a temp dir with build/build-BOOK.el; compare bytes."
  (let ((dir (make-temp-file "emacs-exercise-verify-" t))
        (committed (verify-project-file book))
        (converter (format "build-%s.el" book)))
    (unwind-protect
        (pcase-let* ((`(,exit ,stdout ,stderr)
                      (verify-run-emacs
                       (list "-l" (verify-project-file (concat "build/" converter)) dir)
                       :timeout 300))
                     (names (lambda (d) (directory-files d nil directory-files-no-dot-files-regexp)))
                     (differ (and (eql exit 0)
                                  (append
                                   (seq-difference (funcall names committed) (funcall names dir))
                                   (seq-remove (lambda (f)
                                                 (and (file-exists-p (expand-file-name f committed))
                                                      (equal (verify--bytes (expand-file-name f dir))
                                                             (verify--bytes (expand-file-name f committed)))))
                                               (funcall names dir)))))
                     (same (and (eql exit 0) (null differ))))
          (verify-out "%s" stdout)
          (unless (eql exit 0) (verify-out "%s" (verify-tail stderr 800)))
          (verify-out "%s %s output is byte-identical to %s/%s\n"
                      (if same "OK " "BAD") converter book
                      (if same "" (format ": rerun build/%s (differs: %s)"
                                          converter (string-join differ " "))))
          same)
      (delete-directory dir t))))

(defun verify--bytes (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defconst verify-steps
  `(("info-build" "the info source builds the committed .info" ,#'verify-info-build)
    ("book-build" "the converter rebuilds the committed elisp-intro-book/"
     ,(lambda (_) (verify-book-build "elisp-intro-book")))
    ("elisp-manual-build" "the converter rebuilds the committed elisp-manual-book/"
     ,(lambda (_) (verify-book-build "elisp-manual-book")))
    ("org-manual-build" "the splitter rebuilds the committed org-manual-book/"
     ,(lambda (_) (verify-book-build "org-manual-book")))
    ("eieio-build" "the converter rebuilds the committed eieio-book/"
     ,(lambda (_) (verify-book-build "eieio-book")))
    ("ert-build" "the converter rebuilds the committed ert-book/"
     ,(lambda (_) (verify-book-build "ert-book")))
    ("cl-lib-build" "the converter rebuilds the committed cl-lib-book/"
     ,(lambda (_) (verify-book-build "cl-lib-book")))
    ("info" "Info navigation lessons" ,(lambda (_) (verify-nav "info")))
    ("org" "Org navigation clues" ,(lambda (_) (verify-nav "org")))
    ("babel" "Org Babel lessons" ,(lambda (_) (verify-nav "babel")))
    ("tangle" "Org Babel tangling lessons" ,(lambda (_) (verify-nav "tangle")))
    ("elisp-intro" "Interactive Emacs Lisp Intro" ,(lambda (_) (verify-nav "elisp-intro")))
    ("elisp-intro-book" "Org edition of the Emacs Lisp Intro" ,(lambda (_) (verify-nav "elisp-intro-book")))
    ("elisp-manual-book" "Org edition of the Emacs Lisp Reference Manual" ,(lambda (_) (verify-nav "elisp-manual-book")))
    ("org-manual-book" "the Org Manual in chapters" ,(lambda (_) (verify-nav "org-manual-book")))
    ("eieio-book" "Org edition of the EIEIO manual" ,(lambda (_) (verify-nav "eieio-book")))
    ("ert-book" "Org edition of the ERT manual" ,(lambda (_) (verify-nav "ert-book")))
    ("cl-lib-book" "Org edition of the CL-Lib manual" ,(lambda (_) (verify-nav "cl-lib-book")))
    ("eieio-course" "Hands-on EIEIO course" ,(lambda (_) (verify-nav "eieio-course")))
    ("ert-course" "Hands-on ERT course" ,(lambda (_) (verify-nav "ert-course")))
    ("cl-lib-course" "Hands-on CL-Lib course" ,(lambda (_) (verify-nav "cl-lib-course")))
    ("dired-nav" "Dired navigation lessons" ,(lambda (_) (verify-nav "dired-nav")))
    ("config-golf" "config golf holes, with your config" ,(lambda (_) (verify-nav "config-golf")))
    ("window-golf" "window golf holes, with your config" ,(lambda (_) (verify-nav "window-golf")))
    ("org-workflow" "Org workflow lessons, with your config" ,(lambda (_) (verify-nav "org-workflow")))
    ("magit-nav" "Magit lessons, with your config" ,(lambda (_) (verify-nav "magit-nav")))
    ("magit-golf" "Magit golf holes, with your config" ,(lambda (_) (verify-nav "magit-golf")))
    ("regexp" "regexp solutions [EXERCISE ...]" ,#'verify-regexp)
    ("golf" "text golf holes [HOLE ...]" ,#'verify-golf)
    ("dired-golf" "Dired golf holes [HOLE ...]" ,#'verify-dired-golf)
    ("pty" "terminal key counting [golf] [dired-golf] [config-golf] [window-golf] [magit-nav] [magit-golf]" ,#'verify-pty))
  "Each step: (NAME DESCRIPTION FUNCTION).  FUNCTION takes the extra
command-line arguments and returns t on success.")

(defun verify--start-output ()
  (unless noninteractive
    (with-current-buffer (get-buffer-create "*verify*")
      (erase-buffer)
      (display-buffer (current-buffer))))
  (verify-out "Emacs under test: %s\n" (verify-emacs)))

(defun verify-all (&optional no-pty)
  "Run every verifier.  With prefix arg NO-PTY, skip the terminal test.
Return t when everything passed."
  (interactive "P")
  (verify--start-output)
  (let (results)
    (pcase-dolist (`(,name ,_desc ,fn) verify-steps)
      (unless (and no-pty (equal name "pty"))
        (verify-out "\n=== %s\n" name)
        (push (cons name (condition-case e (funcall fn nil)
                           (error (verify-out "BAD %s signalled: %S\n" name e) nil)))
              results)))
    (verify-out "\n=== summary\n")
    (pcase-dolist (`(,name . ,ok) (reverse results))
      (verify-out "%s %s\n" (if ok "OK " "BAD") name))
    (let ((ok (cl-every #'cdr results)))
      (unless noninteractive
        (message "Verifiers: %s" (if ok "ALL OK" "some FAILED (see *verify*)")))
      ok)))

(defun verify-one (name &optional args)
  "Run the verifier NAME, passing ARGS (hole or exercise numbers)."
  (interactive
   (let ((name (completing-read "Verifier: " (mapcar #'car verify-steps) nil t)))
     (list name (split-string (read-string "Holes/exercises (blank for all): ")))))
  (let ((step (assoc name verify-steps)))
    (unless step (error "No verifier named %s" name))
    (verify--start-output)
    (funcall (nth 2 step) args)))

(defun verify--usage ()
  (verify-out "Usage: emacs --batch -Q -l build/verify/elisp/run.el [--no-pty | help | NAME [ARG ...]]\n\nNAME is one of:\n")
  (pcase-dolist (`(,name ,desc ,_) verify-steps)
    (verify-out "  %-18s %s\n" name desc)))

(defun verify-main (args)
  "Batch entry point: run what ARGS ask for; return t on success."
  (cond ((null args) (verify-all))
        ((equal args '("--no-pty")) (verify-all t))
        ((member (car args) '("-h" "help")) (verify--usage) t)
        ((assoc (car args) verify-steps) (verify-one (car args) (cdr args)))
        (t (verify--usage) nil)))

;; Loaded with -l from the command line: take the remaining arguments as
;; ours (so Emacs doesn't try to visit them as files), run, and exit.
(when noninteractive
  (let ((args command-line-args-left))
    (setq command-line-args-left nil)
    (kill-emacs (if (verify-main args) 0 1))))

;;; run.el ends here
