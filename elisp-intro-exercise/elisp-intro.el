;;; elisp-intro.el --- checks for the interactive Emacs Lisp Intro  -*- lexical-binding: t -*-

;; Loaded by every chapter file: its #+PROPERTY line gives each Emacs
;; Lisp block the header argument :ei-setup (require 'elisp-intro ...).
;; Org evaluates a header argument's value when it is a Lisp form, so
;; running any block loads this file (once).  It defines `ei-check', which tests the code in an
;; exercise block, and loads the checks themselves from checks/*.el.
;;
;; An exercise is a block named ex-ID (ex-3.1, say).  Its check block
;; runs (ei-check "3.1").  A check reads the exercise's code, runs it,
;; and tests what it did.  Passing checks are remembered in
;; .progress.eld next to this file; `ei-progress' lists them.

(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'ob-core)

(defvar ei-dir (file-name-directory (or load-file-name buffer-file-name))
  "The folder of the tutorial.")

(defvar ei-progress-file (expand-file-name ".progress.eld" ei-dir)
  "Where passing exercises are remembered.")

(defvar ei-save-progress t
  "Non-nil means a passing check is recorded in `ei-progress-file'.")

(defvar ei--checks (make-hash-table :test 'equal)
  "Exercise ID -> (TITLE . FUNCTION).")

(defvar ei--ids nil
  "Exercise IDs in the order their checks were defined.")

(define-error 'ei-failure "Check failed")

;;;; Defining checks

(defmacro ei-defcheck (id title &rest body)
  "Define the check for exercise ID, called TITLE.
BODY runs in the chapter's Org buffer.  It fails by calling `ei-fail'
or `ei-expect'; if it returns, the exercise passes."
  (declare (indent 2))
  `(progn
     (unless (gethash ,id ei--checks) (setq ei--ids (append ei--ids (list ,id))))
     (puthash ,id (cons ,title (lambda () ,@body)) ei--checks)))

(defun ei-fail (fmt &rest args)
  "Fail the running check with a message made from FMT and ARGS."
  (signal 'ei-failure (list (apply #'format-message fmt args))))

(defun ei-expect (what got want)
  "Fail unless GOT equals WANT.  WHAT says what was tested."
  (unless (equal got want)
    (ei-fail "%s gave %S, expected %S" what got want)))

;;;; Reading and running the exercise's code

(defvar ei--current-id nil "The exercise being checked.")

(defvar ei--org-buffer nil
  "The chapter buffer whose check is running.
`ei-code' reads exercises from it, so checks may run code in other
buffers (`ei-with-text') and still find the reader's code.")

(defun ei-code (&optional id)
  "The code in the block named ex-ID (the current exercise by default)."
  (let* ((id (or id ei--current-id))
         (name (concat "ex-" id)))
    (with-current-buffer (if (buffer-live-p ei--org-buffer) ei--org-buffer (current-buffer))
      (save-excursion
	(goto-char (point-min))
	(unless (let ((case-fold-search t)) (re-search-forward (format "^[ \t]*#\\+name:[ \t]*%s[ \t]*$" (regexp-quote name)) nil t))
          (ei-fail "There is no block named %s in this file" name))
	(forward-line 1)
	(let ((info (org-babel-get-src-block-info t)))
          (unless info (ei-fail "%s is not a source block" name))
          (nth 1 info))))))

(defun ei-forms (&optional id)
  "The Lisp forms in exercise ID's block, read but not run."
  (let ((code (ei-code id)))           ; read it here, in the Org buffer
    (with-temp-buffer
      (set-syntax-table emacs-lisp-mode-syntax-table) ; so ; starts a comment
      (insert code "\n")
      (goto-char (point-min))
      (let (forms)
	(condition-case err
            (while (progn (forward-comment (buffer-size)) (not (eobp)))
              (push (read (current-buffer)) forms))
          (invalid-read-syntax
           (ei-fail "Your code doesn't read as Lisp: %s (unbalanced parentheses?)" (cadr err)))
          (end-of-file
           (ei-fail "Your code ends too early: a parenthesis is missing")))
	(nreverse forms)))))

(defun ei-run (&optional id)
  "Run exercise ID's code, form by form, and return the last value.
Errors are reported as failures, unless they are what the check wants:
use `ei-run-for-error' for that."
  (let ((forms (ei-forms id)) value)
    (when (null forms) (ei-fail "The block is empty: write your code in it first"))
    (condition-case err
        (dolist (f forms value)
          (setq value (eval f t)))
      (ei-failure (signal (car err) (cdr err)))
      (error (ei-fail "Your code signalled an error: %s" (error-message-string err))))))

(defun ei-run-for-error (&optional id)
  "Run exercise ID's code and return the error it signals, or nil."
  (condition-case err
      (progn (dolist (f (ei-forms id)) (eval f t)) nil)
    (ei-failure (signal (car err) (cdr err)))
    (error err)))

(defun ei-uses (symbol &optional id)
  "Non-nil if SYMBOL appears anywhere in exercise ID's code."
  (let (found)
    (cl-labels ((walk (x)
                  (cond ((eq x symbol) (setq found t))
                        ((consp x) (walk (car x)) (walk (cdr x)))
                        ((vectorp x) (mapc #'walk x)))))
      (walk (ei-forms id)))
    found))

(defun ei-need (symbol &optional id)
  "Fail unless exercise ID's code uses SYMBOL."
  (unless (ei-uses symbol id)
    (ei-fail "Use `%s' in your answer" symbol)))

(defun ei-need-function (fn)
  "Run the exercise's code, then fail unless it defined FN."
  (ei-run)
  (unless (fboundp fn)
    (ei-fail "Your code should define a function named `%s'" fn)))

;;;; Watching what code does

(defmacro ei-messages (&rest body)
  "Run BODY; return the list of messages it displayed, oldest first.
The messages still go to *Messages*, but not to the echo area."
  (declare (indent 0))
  (let ((msgs (make-symbol "msgs")))
    `(let ((,msgs nil))
       (cl-letf (((symbol-function 'message)
                  (lambda (fmt &rest args)
                    (let ((s (and fmt (apply #'format-message fmt args))))
                      (when s (push s ,msgs))
                      s))))
         ,@body)
       (nreverse ,msgs))))

(defmacro ei-with-text (text &rest body)
  "Run BODY in a temporary buffer holding TEXT.
Point goes where TEXT has the marker -!- (which is removed), or at the
start of the buffer."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (goto-char (point-min))
     (if (search-forward "-!-" nil t)
         (replace-match "")
       (goto-char (point-min)))
     ,@body))

(defun ei-call (fn &rest args)
  "Call FN with ARGS; report an error in it as a failure."
  (condition-case err
      (apply fn args)
    (ei-failure (signal (car err) (cdr err)))
    (error (ei-fail "(%s%s) signalled an error: %s" fn
                    (mapconcat (lambda (a) (format " %S" a)) args "")
                    (error-message-string err)))))

(defun ei-call-interactively (fn &optional prefix)
  "Call command FN as if by M-x, with raw prefix argument PREFIX."
  (unless (commandp fn) (ei-fail "`%s' isn't interactive: it needs an (interactive ...) form" fn))
  (condition-case err
      (let ((current-prefix-arg prefix)) (call-interactively fn))
    (ei-failure (signal (car err) (cdr err)))
    (error (ei-fail "M-x %s signalled an error: %s" fn (error-message-string err)))))

;;;; Running checks

(defun ei--load-progress ()
  (when (file-exists-p ei-progress-file)
    (with-temp-buffer
      (insert-file-contents ei-progress-file)
      (ignore-errors (read (current-buffer))))))

(defun ei--save-progress (ids)
  (with-temp-file ei-progress-file
    (prin1 (sort (delete-dups (copy-sequence ids)) #'ei--id<) (current-buffer))
    (insert "\n")))

(defun ei-chapter-of (id)
  "The chapter number of exercise ID (\"3.2\" -> 3)."
  (string-to-number (car (split-string id "\\."))))

(defun ei--id< (a b)
  (let ((pa (mapcar #'string-to-number (split-string a "\\.")))
        (pb (mapcar #'string-to-number (split-string b "\\."))))
    (or (< (car pa) (car pb))
        (and (= (car pa) (car pb)) (< (cadr pa) (cadr pb))))))

(defun ei-check (id)
  "Check exercise ID and return a line saying how it went."
  (let ((check (gethash id ei--checks)))
    (unless check (error "No check for exercise %s" id))
    (let ((ei--current-id id)
          (ei--org-buffer (current-buffer)))
      (condition-case err
          (progn
            (funcall (cdr check))
            (when ei-save-progress
              (ei--save-progress (cons id (ei--load-progress))))
            (format "PASS %s: %s" id (car check)))
        (ei-failure (format "FAIL %s: %s" id (cadr err)))
        (error (format "FAIL %s: the check itself hit an error: %s"
                       id (error-message-string err)))))))

(defun ei-progress ()
  "A table of every exercise and whether it has passed."
  (let ((done (ei--load-progress)))
    (append '(("Exercise" "What" "Done") hline)
            (mapcar (lambda (id)
                      (list id (car (gethash id ei--checks))
                            (if (member id done) "yes" "")))
                    (sort (copy-sequence ei--ids) #'ei--id<)))))

(defun ei-forget-progress ()
  "Forget which exercises have passed."
  (interactive)
  (when (file-exists-p ei-progress-file) (delete-file ei-progress-file))
  (message "Progress forgotten."))

;;;; Load the checks

(defvar ei--load-errors nil
  "Check files that failed to load: (FILE . MESSAGE).")

(dolist (f (directory-files (expand-file-name "checks" ei-dir) t "\\.el\\'"))
  (condition-case err
      (load f nil t)
    (error
     (push (cons (file-name-nondirectory f) (error-message-string err)) ei--load-errors)
     (message "elisp-intro: checks/%s failed to load: %s"
              (file-name-nondirectory f) (error-message-string err)))))

(provide 'elisp-intro)

;;; elisp-intro.el ends here
