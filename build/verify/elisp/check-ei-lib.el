;;; check-ei-lib.el --- shared by check-elisp-intro.el and check-elisp-intro-book.el  -*- lexical-binding: t -*-

;; Block helpers and the exercise loop: for each exercise ex-ID in the
;; current Org buffer, its check block follows it, an answer-ID block is
;; under the Answers heading, the starting code FAILS the check, and
;; the answer, copied into the exercise block, PASSES it.  Loaded after
;; check-lib.el.

(require 'org)
(require 'ob-core)
(require 'info)

(setq org-confirm-babel-evaluate nil
      make-backup-files nil
      debug-on-error nil)

(defun info-node-exists-p (node)
  (with-temp-buffer
    (Info-mode)
    (condition-case nil (progn (Info-find-node "eintr" node t) t) (error nil))))

(defun block-name ()
  "The #+NAME of the src block at point, or nil."
  (org-element-property :name (org-element-at-point)))

(defun all-blocks ()
  "List of (NAME BEGIN BODY) for every src block in the buffer."
  (let (blocks)
    (org-babel-map-src-blocks nil
      (push (list (save-excursion (goto-char beg-block) (block-name))
                  beg-block (substring-no-properties body))
            blocks))
    (nreverse blocks)))

(defun in-answers-p (pos)
  (save-excursion
    (goto-char pos)
    (let ((h (ignore-errors (org-back-to-heading t) (org-get-heading t t t t))))
      (equal h "Answers"))))

(defun run-block-at (pos)
  "Execute the src block at POS.  Return (ok VALUE) or (error ERR)."
  (save-excursion
    (goto-char pos)
    (condition-case err
        (list 'ok (org-babel-execute-src-block nil nil '((:results . "silent"))))
      (error (list 'error err)))))

(defun set-block-body (name body)
  "Replace the body of the src block named NAME with BODY."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t)) (re-search-forward (format "^[ \t]*#\\+name:[ \t]*%s[ \t]*$" (regexp-quote name))))
    (forward-line 1)
    (let* ((el (org-element-at-point))
           (beg (save-excursion (goto-char (org-element-property :begin el))
                                (re-search-forward "^[ \t]*#\\+begin_src.*\n")
                                (point)))
           (end (save-excursion (goto-char (org-element-property :end el))
                                (re-search-backward "^[ \t]*#\\+end_src")
                                (point))))
      (delete-region beg end)
      (goto-char beg)
      (insert body (if (string-suffix-p "\n" body) "" "\n")))))

(defun load-library-here (label)
  "Load elisp-intro the way the buffer does: through :ei-setup."
  (goto-char (point-min))
  (org-babel-next-src-block)
  ;; Computing a block's header arguments evaluates :ei-setup.
  (org-babel-get-src-block-info)
  (verify (format "%s: running a block loads the library" label) (featurep 'elisp-intro) t)
  (setq ei-save-progress nil))

(defun exercise-ids ()
  (delq nil (mapcar (lambda (b) (let ((n (car b)))
                                  (and n (string-match "\\`ex-\\(.+\\)\\'" n)
                                       (match-string 1 n))))
                    (all-blocks))))

(defun verify-exercises (label chapter)
  "Check every exercise in the buffer; CHAPTER is its course chapter.
Return the IDs seen."
  (let ((ids (exercise-ids))
        (checks (seq-filter (lambda (id) (= (ei-chapter-of id) chapter)) ei--ids)))
    (verify (format "%s: has exercises" label) (and ids t) t)
    (verify (format "%s: exercises and checks/%02d.el match" label chapter)
            (sort (copy-sequence ids) #'string<) (sort (copy-sequence checks) #'string<))
    (dolist (id ids)
      (let* ((blocks (all-blocks))
             (ex (seq-find (lambda (b) (equal (car b) (concat "ex-" id))) blocks))
             (answer (seq-find (lambda (b) (equal (car b) (concat "answer-" id))) blocks))
             (check-block (seq-find (lambda (b) (and (> (cadr b) (cadr ex))
                                                     (string-match-p "\\`(ei-check \"" (string-trim (nth 2 b)))))
                                    blocks)))
        (verify (format "%s: ex-%s is followed by its check block" label id)
                (and check-block (string-trim (nth 2 check-block))) (format "(ei-check %S)" id))
        (verify (format "%s: answer-%s exists, under Answers" label id)
                (and answer (in-answers-p (cadr answer))) t)
        (when (and answer check-block)
          (let ((start (cdr (run-block-at (cadr check-block)))))
            (verify (format "%s: %s fails as given" label id)
                    (and (stringp (car start)) (string-prefix-p (format "FAIL %s:" id) (car start))) t))
          (let ((original (nth 2 ex)))
            (set-block-body (concat "ex-" id) (nth 2 answer))
            (let ((r (run-block-at (cadr (seq-find (lambda (b) (equal (nth 2 b) (nth 2 check-block)))
                                                   (all-blocks))))))
              (verify (format "%s: %s passes with the answer" label id)
                      (if (eq (car r) 'ok) (cadr r) (error-message-string (cadr r)))
                      (format "PASS %s: %s" id (car (gethash id ei--checks)))))
            (set-block-body (concat "ex-" id) original)))))
    ids))

(provide 'check-ei-lib)

;;; check-ei-lib.el ends here
