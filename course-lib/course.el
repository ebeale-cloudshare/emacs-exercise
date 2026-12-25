;;; course.el --- checks for the EIEIO and ERT courses  -*- lexical-binding: t -*-

;; Each course folder (eieio-exercise/, ert-exercise/) has a small
;; COURSE-course.el that loads this file and calls `course-define'.
;; Every chapter's #+PROPERTY line gives its Emacs Lisp blocks the
;; header argument :course-setup (require 'COURSE-course ...); Org
;; evaluates a header argument's value when it is a Lisp form, so
;; running any block loads the course (once).
;;
;; An exercise is a block named ex-ID (ex-3.1, say).  Its check block
;; runs (course-check "COURSE" "3.1").  The checks, in the course's
;; checks/NN.el, are ERT tests, written with `course-deftest' and
;; `should'.  They are made with `make-ert-test' but not registered the
;; way `ert-deftest' registers a test, so M-x ert never lists them.
;; Passing checks are remembered in .progress.eld in the course folder;
;; (course-progress "COURSE") lists them.

(require 'cl-lib)
(require 'subr-x)
(require 'ert)
(require 'org)
(require 'ob-core)

(defvar course--courses nil
  "Course name -> plist: :dir, :checks (ID -> ert-test), :ids in order.")

(defvar course-save-progress t
  "Non-nil means a passing check is recorded in the course's .progress.eld.")

(defun course--get (course prop)
  (plist-get (cdr (assoc course course--courses)) prop))

(defun course--put (course prop value)
  (let ((cell (assoc course course--courses)))
    (setcdr cell (plist-put (cdr cell) prop value))))

;;;; Defining checks

(defmacro course-deftest (course id title &rest body)
  "Define the check for exercise ID of COURSE, called TITLE.
BODY is the body of an ERT test: it fails through `should' and its
relatives, or `course-fail'.  It runs with the chapter's Org buffer
current, so `course-run' finds the reader's code."
  (declare (indent 3))
  `(course--add ,course ,id
                (make-ert-test :name (intern (format "course/%s-%s" ,course ,id))
                               :documentation ,title
                               :body (lambda () ,@body))))

(defun course--add (course id test)
  (let ((checks (course--get course :checks)))
    (unless (gethash id checks)
      (course--put course :ids (append (course--get course :ids) (list id))))
    (puthash id test checks)))

(defun course-fail (fmt &rest args)
  "Fail the running check with a message made from FMT and ARGS."
  (ert-fail (apply #'format-message fmt args)))

;;;; Reading and running the exercise's code

(defvar course--id nil "The exercise being checked.")

(defvar course--org-buffer nil
  "The chapter buffer whose check is running.")

(defun course-code (&optional id)
  "The code in the block named ex-ID (the current exercise by default)."
  (let ((name (concat "ex-" (or id course--id))))
    (with-current-buffer (if (buffer-live-p course--org-buffer) course--org-buffer (current-buffer))
      (save-excursion
        (goto-char (point-min))
        (unless (let ((case-fold-search t))
                  (re-search-forward (format "^[ \t]*#\\+name:[ \t]*%s[ \t]*$" (regexp-quote name)) nil t))
          (course-fail "There is no block named %s in this file" name))
        (forward-line 1)
        (let ((info (org-babel-get-src-block-info t)))
          (unless info (course-fail "%s is not a source block" name))
          (nth 1 info))))))

(defun course-forms (&optional id)
  "The Lisp forms in exercise ID's block, read but not run."
  (let ((code (course-code id)))
    (with-temp-buffer
      (set-syntax-table emacs-lisp-mode-syntax-table) ; so ; starts a comment
      (insert code "\n")
      (goto-char (point-min))
      (let (forms)
        (condition-case err
            (while (progn (forward-comment (buffer-size)) (not (eobp)))
              (push (read (current-buffer)) forms))
          (invalid-read-syntax
           (course-fail "Your code doesn't read as Lisp: %s (unbalanced parentheses?)" (cadr err)))
          (end-of-file
           (course-fail "Your code ends too early: a parenthesis is missing")))
        (nreverse forms)))))

(defun course-run (&optional id)
  "Run exercise ID's code, form by form, with lexical binding.
Return the last value.  An error in the code fails the check; use
`course-run-for-error' when the error is what the check wants."
  (let ((forms (course-forms id)) value)
    (when (null forms) (course-fail "The block is empty: write your code in it first"))
    (condition-case err
        (dolist (f forms value)
          (setq value (eval f t)))
      (ert-test-failed (signal (car err) (cdr err)))
      (error (course-fail "Your code signalled an error: %s" (error-message-string err))))))

(defun course-run-for-error (&optional id)
  "Run exercise ID's code and return the error it signals, or nil."
  (condition-case err
      (progn (dolist (f (course-forms id)) (eval f t)) nil)
    (ert-test-failed (signal (car err) (cdr err)))
    (error err)))

(defun course-uses (symbol &optional id)
  "Non-nil if SYMBOL appears anywhere in exercise ID's code."
  (let (found)
    (cl-labels ((walk (x)
                  (cond ((eq x symbol) (setq found t))
                        ((consp x) (walk (car x)) (walk (cdr x)))
                        ((vectorp x) (mapc #'walk x)))))
      (walk (course-forms id)))
    found))

(defun course-need (symbol &optional id)
  "Fail unless exercise ID's code uses SYMBOL."
  (unless (course-uses symbol id)
    (course-fail "Use `%s' in your answer" symbol)))

(defun course-run-test (name)
  "Run the ERT test NAME (one the reader defined); return its result.
Fails the check if there is no such test."
  (unless (ert-test-boundp name)
    (course-fail "There is no ERT test named `%s': define it with ert-deftest" name))
  (let ((ert-debug-on-error nil))
    (ert-run-test (ert-get-test name))))

(defun course-test-passes-p (name)
  "Non-nil if the reader's ERT test NAME passes when run now."
  (ert-test-passed-p (course-run-test name)))

;;;; Running checks

(defun course--progress-file (course)
  (expand-file-name ".progress.eld" (course--get course :dir)))

(defun course--load-progress (course)
  (let ((f (course--progress-file course)))
    (when (file-exists-p f)
      (with-temp-buffer
        (insert-file-contents f)
        (ignore-errors (read (current-buffer)))))))

(defun course--id< (a b)
  (let ((pa (mapcar #'string-to-number (split-string a "\\.")))
        (pb (mapcar #'string-to-number (split-string b "\\."))))
    (or (< (car pa) (car pb))
        (and (= (car pa) (car pb)) (< (cadr pa) (cadr pb))))))

(defun course--save-progress (course ids)
  (with-temp-file (course--progress-file course)
    (prin1 (sort (delete-dups (copy-sequence ids)) #'course--id<) (current-buffer))
    (insert "\n")))

(defun course-chapter-of (id)
  "The chapter number of exercise ID (\"3.2\" -> 3)."
  (string-to-number (car (split-string id "\\."))))

(defun course--explain (condition)
  "A line saying why a check failed, from its CONDITION."
  (let ((data (cdr condition)))
    (cond
     ((and (eq (car condition) 'ert-test-failed) (stringp (car data)))
      (car data))
     ((eq (car condition) 'ert-test-failed)
      (let* ((info (car data))
             (form (car info))
             (plist (cdr info))
             (explanation (plist-get plist :explanation)))
        (concat (format "%S failed" form)
                (if (plist-member plist :value)
                    (format ": %S gave %S" (plist-get plist :form) (plist-get plist :value))
                  "")
                (if explanation (format " (%S)" explanation) ""))))
     (t (format "the check itself hit an error: %s" (error-message-string condition))))))

(defun course-check (course id)
  "Check exercise ID of COURSE and return a line saying how it went."
  (let ((test (and (assoc course course--courses)
                   (gethash id (course--get course :checks)))))
    (unless test (error "No check for exercise %s of the %s course" id course))
    (let* ((course--id id)
           (course--org-buffer (current-buffer))
           (ert-debug-on-error nil)
           (result (ert-run-test test)))
      (cond
       ((ert-test-passed-p result)
        (when course-save-progress
          (course--save-progress course (cons id (course--load-progress course))))
        (format "PASS %s: %s" id (ert-test-documentation test)))
       ((ert-test-skipped-p result)
        (format "SKIP %s: %s" id (course--explain (ert-test-result-with-condition-condition result))))
       ((ert-test-result-with-condition-p result)
        (format "FAIL %s: %s" id (course--explain (ert-test-result-with-condition-condition result))))
       (t (format "FAIL %s: the check did not finish" id))))))

(defun course-progress (course)
  "A table of every exercise of COURSE and whether it has passed."
  (let ((done (course--load-progress course))
        (checks (course--get course :checks)))
    (append '(("Exercise" "What" "Done") hline)
            (mapcar (lambda (id)
                      (list id (ert-test-documentation (gethash id checks))
                            (if (member id done) "yes" "")))
                    (sort (copy-sequence (course--get course :ids)) #'course--id<)))))

(defun course-forget-progress (course)
  "Forget which exercises of COURSE have passed."
  (interactive (list (completing-read "Course: " (mapcar #'car course--courses) nil t)))
  (let ((f (course--progress-file course)))
    (when (file-exists-p f) (delete-file f)))
  (message "Progress forgotten."))

;;;; Defining a course

(defvar course--load-errors nil
  "Check files that failed to load: (COURSE FILE . MESSAGE).")

(defun course-define (course dir)
  "Set up COURSE, whose folder is DIR, and load its checks/*.el."
  (setq course--courses (cons (list course :dir dir :checks (make-hash-table :test 'equal) :ids nil)
                              (assoc-delete-all course course--courses)))
  (dolist (f (directory-files (expand-file-name "checks" dir) t "\\.el\\'"))
    (condition-case err
        (load f nil t)
      (error
       (push (cons course (cons (file-name-nondirectory f) (error-message-string err)))
             course--load-errors)
       (message "%s course: checks/%s failed to load: %s"
                course (file-name-nondirectory f) (error-message-string err))))))

(provide 'course)

;;; course.el ends here
