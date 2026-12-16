;;; verify-regexp.el --- check the solutions in emacs-regexp-exercise.txt  -*- lexical-binding: t -*-

;; Each SOLUTION section's "M-x command ARG RET ..." lines are replayed,
;; in a fresh batch Emacs, on that exercise's DATA block, narrowed, the way
;; a learner would.  Exercises with an EXPECTED block must produce it
;; exactly (after untabify, as regex-check does).  Counting exercises must
;; give the counts in `verify-regexp-expected-counts'.
;;
;; Exercise 01 is isearch practice with no SOLUTION section, so it is not
;; checked here.

(require 'verify-common)

(defconst verify-regexp-expected-counts
  '(("02" 8) ("03" 8 28 18) ("18" 3))
  "Counting exercises: exercise -> the how-many results, in order.")

(defun verify-regexp--args (rest)
  "Split \"ARG1 RET ARG2 RET\" into its arguments; C-q C-j is a newline."
  (let* ((p (split-string rest " RET"))
         (out (cons (car p) (mapcar (lambda (x) (if (string-prefix-p " " x) (substring x 1) x))
                                    (cdr p)))))
    (mapcar (lambda (a) (string-replace "C-q C-j" "\n" a)) (butlast out))))

(defun verify-regexp--solutions (text)
  "List of (N . BODY) for each SOLUTION section in TEXT."
  (let* ((case-fold-search nil)
         (start (string-match "\nSOLUTIONS\n" text))
         heads)
    (while (string-match "^SOLUTION \\([0-9][0-9]\\)" text start)
      (push (list (match-string 1 text) (match-beginning 0)
                  (1+ (or (string-search "\n" text (match-end 0)) (1- (length text)))))
            heads)
      (setq start (match-end 0)))
    (setq heads (nreverse heads))
    (cl-loop for (h . more) on heads
             collect (cons (car h) (substring text (nth 2 h)
                                              (if more (nth 1 (car more)) (length text)))))))

(defun verify-regexp--forms (n body)
  "The Lisp forms that replay solution N's M-x lines in BODY."
  (let ((case-fold-search nil) ops)
    (dolist (ln (split-string body "\n"))
      (when (string-match "^    \\(M-x [^ \t\n]+\\)\\(.*\\)$" ln)
        (let* ((cmd (substring (match-string 1 ln) 4))
               (tail (match-string 2 ln))
               (a (if (string-empty-p (string-trim tail)) nil
                    (verify-regexp--args (if (> (length tail) 5) (substring tail 5) ""))))
               (form
                (pcase cmd
                  ("replace-regexp"
                   ;; Solution 16 shows a first attempt, then the corrected
                   ;; command: only the last one is the answer.
                   (when (equal n "16") (setq ops nil))
                   `(progn (goto-char (point-min))
                           (perform-replace ,(nth 0 a)
                                            (query-replace-compile-replacement ,(nth 1 a) t)
                                            nil t nil nil nil (point-min) (point-max))))
                  ("how-many"
                   `(push (how-many ,(nth 0 a) (point-min) (point-max)) counts))
                  ("toggle-case-fold-search"
                   '(setq-local case-fold-search nil))
                  ((or "flush-lines" "keep-lines")
                   `(progn (goto-char (point-min)) (,(intern cmd) ,(nth 0 a) nil nil t)))
                  ("align-regexp"
                   `(align-regexp (point-min) (point-max) (concat "\\(\\s-*\\)" ,(nth 0 a))
                                  1 align-default-spacing nil))
                  ("sort-regexp-fields"
                   `(sort-regexp-fields nil ,(nth 0 a) ,(nth 1 a) (point-min) (point-max)))
                  (_ (error "Solution %s uses M-x %s, which this verifier does not know"
                            n cmd)))))
          (push form ops))))
    (nreverse ops)))

(defun verify-regexp--replay (work n ops)
  "Run OPS on exercise N's DATA in WORK.  Return (GOT EXPECTED COUNTS)."
  (verify-child
   `(let ((n ,(string-to-number n)) b e x (counts nil))
      (find-file ,work)
      (goto-char (point-min))
      (re-search-forward (format "^--- BEGIN DATA %02d ---\n" n))
      (setq b (point))
      (re-search-forward (format "^--- END DATA %02d ---$" n))
      (setq e (match-beginning 0))
      (goto-char (point-min))
      (setq x (when (re-search-forward (format "^--- BEGIN EXPECTED %02d ---\n" n) nil t)
                (let ((bb (point)))
                  (re-search-forward "^--- END EXPECTED")
                  (buffer-substring-no-properties bb (match-beginning 0)))))
      (setq-local indent-tabs-mode nil)
      (narrow-to-region b e)
      (goto-char (point-min))
      ,@ops
      (let ((got (buffer-substring-no-properties (point-min) (point-max))))
        (with-temp-buffer
          (insert got)
          (untabify (point-min) (point-max))
          (setq got (buffer-string)))
        (list got x (nreverse counts))))
   :timeout 20))

(defun verify-regexp (&optional only)
  "Check the regexp solutions (or only exercises numbered in ONLY)."
  (verify-with-copy (work "emacs-regexp-exercise.txt")
    (verify-with-report "emacs-regexp"
      (pcase-dolist (`(,n . ,body) (verify-regexp--solutions (verify-read-file work)))
        (when (verify-wanted-p n only)
          (let ((ops (verify-regexp--forms n body)))
            (if (null ops)
                (verify-out "--  %s no M-x commands, skipped\n" n)
              (let ((r (verify-regexp--replay work n ops)))
                (if (eq (car-safe r) 'verify-error)
                    (verify-line nil n "Emacs error:" (cdr r))
                  (pcase-let ((`(,got ,exp ,counts) r))
                    (if (null exp)
                        (let ((want (cdr (assoc n verify-regexp-expected-counts))))
                          (verify-line (equal counts want) n "counts" counts "want" want))
                      (verify-line (equal got exp) n "transform"
                                   (if (equal got exp) ""
                                     (format "\n%s--- expected ---\n%s" got exp))))))))))))))

(provide 'verify-regexp)
;;; verify-regexp.el ends here
