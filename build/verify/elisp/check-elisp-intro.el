;;; check-elisp-intro.el --- verify the interactive Emacs Lisp Intro  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of elisp-intro-exercise/.  Runs under
;; emacs -Q.  For each chapter file NN-*.org (or only those whose NN is
;; listed in the environment variable EI_CHAPTERS, e.g. "03 04"):
;;
;; - it loads the support library the way the chapter does, through
;;   the :ei-setup header argument in its #+PROPERTY line;
;; - every example block runs without error; blocks named error-* must
;;   signal one, and blocks named manual-* are skipped (they switch
;;   buffers or wait for keys: things to try by hand);
;; - every exercise ex-ID has a check block (ei-check "ID") after it, a
;;   check defined in checks/NN.el, and an answer-ID block in the
;;   Answers section;
;; - the exercise's starting code FAILS its check, and the answer,
;;   copied into the exercise block, PASSES it;
;; - every [[info:eintr#Node]] link names a real node of the book.
;;
;; Then index.org: it links to every chapter, and its progress block
;; lists every exercise.

(require 'org)
(require 'ob-core)
(require 'info)

(setq org-confirm-babel-evaluate nil
      make-backup-files nil
      debug-on-error nil)

(defvar dir (file-name-as-directory verify-file))
(defvar only (let ((e (getenv "EI_CHAPTERS"))) (and e (split-string e))))

(defun chapter-files ()
  (seq-filter (lambda (f) (or (null only) (member (substring (file-name-nondirectory f) 0 2) only)))
              (directory-files dir t "\\`[0-9][0-9]-.*\\.org\\'")))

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

(defvar seen-ids nil)

(dolist (file (chapter-files))
  (let* ((nn (substring (file-name-nondirectory file) 0 2))
         (chapter (string-to-number nn))
         (label (file-name-nondirectory file)))
    (find-file file)
    (verify-safely (format "%s: loads" label)
      (verify (format "%s: the #+PROPERTY line sets up :ei-setup" label)
              (and (string-match-p (regexp-quote "#+PROPERTY: header-args:emacs-lisp :ei-setup (require 'elisp-intro (expand-file-name \"elisp-intro.el\"))")
                                   (buffer-string))
                   t)
              t)
      (goto-char (point-min))
      (org-babel-next-src-block)
      ;; Computing a block's header arguments evaluates :ei-setup.
      (org-babel-get-src-block-info)
      (verify (format "%s: running a block loads the library" label) (featurep 'elisp-intro) t)
      (setq ei-save-progress nil)
      (verify (format "%s: checks/%s.el exists and loads" label nn)
              (and (file-exists-p (expand-file-name (format "checks/%s.el" nn) dir))
                   (cdr (assoc (format "%s.el" nn) ei--load-errors)))
              nil))
    (let ((blocks (all-blocks))
          (text (buffer-string))
          (bad-examples nil))
      ;; Info links.
      (let ((start 0) missing)
        (while (string-match "\\[\\[info:eintr#\\([^]]+\\)\\]" text start)
          (let ((node (match-string 1 text)))
            (setq start (match-end 0))
            (unless (info-node-exists-p node) (push node missing))))
        (verify (format "%s: every info:eintr link names a real node" label) (nreverse missing) nil))
      (verify (format "%s: the Answers heading is tagged :noexport:" label)
              (and (string-match-p "^\\* Answers +:noexport:$" text) t) t)
      ;; Examples.
      (pcase-dolist (`(,name ,beg ,body) blocks)
        (cond
         ((and name (string-match-p "\\`\\(ex\\|answer\\|manual\\)-" name)))
         ((string-match-p "\\`(ei-check \"" (string-trim body)))
         ((in-answers-p beg))
         ((and name (string-prefix-p "error-" name))
          (when (eq (car (run-block-at beg)) 'ok)
            (push (format "%s should signal an error but didn't" name) bad-examples)))
         (t (let ((r (run-block-at beg)))
              (when (eq (car r) 'error)
                (push (format "block at line %d (%s): %s"
                              (line-number-at-pos beg) (or name "unnamed")
                              (error-message-string (cadr r)))
                      bad-examples))))))
      (verify (format "%s: every example block runs as expected" label) (nreverse bad-examples) nil)
      ;; Exercises.
      (let ((ids (delq nil (mapcar (lambda (b) (let ((n (car b)))
                                                  (and n (string-match "\\`ex-\\(.+\\)\\'" n)
                                                       (match-string 1 n))))
                                   blocks)))
            (checks (seq-filter (lambda (id) (= (ei-chapter-of id) chapter)) ei--ids)))
        (verify (format "%s: has exercises" label) (and ids t) t)
        (verify (format "%s: exercises and checks/%s.el match" label nn)
                (sort (copy-sequence ids) #'string<) (sort (copy-sequence checks) #'string<))
        (dolist (id ids)
          (push id seen-ids)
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
                (set-block-body (concat "ex-" id) original)))))))
    (set-buffer-modified-p nil)
    (kill-buffer)))

(unless only
  (verify-safely "index.org"
    (find-file (expand-file-name "index.org" dir))
    (let ((text (buffer-string)))
      (verify "links every chapter"
              (seq-remove (lambda (f) (string-match-p (regexp-quote (concat "[[file:" (file-name-nondirectory f))) text))
                          (chapter-files))
              nil)
      (let ((start 0) missing)
        (while (string-match "\\[\\[\\(file:\\([^]]+\\)\\|info:eintr#\\([^]]+\\)\\)\\]" text start)
          (let ((file (match-string 2 text)) (node (match-string 3 text)))
            (setq start (match-end 0))
            (unless (if file (file-exists-p (expand-file-name file dir)) (info-node-exists-p node))
              (push (or file node) missing))))
        (verify "every file and info:eintr link in it works" (nreverse missing) nil)))
    (verify "every exercise has been seen in a chapter"
            (seq-remove (lambda (id) (member id seen-ids)) ei--ids) nil)
    (goto-char (point-min))
    (re-search-forward "^(ei-progress)")
    (let ((table (org-babel-execute-src-block)))
      (verify "the progress table lists every exercise"
              (length (cddr table)) (length ei--ids)))
    (set-buffer-modified-p nil)))

(verify-safely "progress is remembered"
  (let ((ei-save-progress t))
    (when (file-exists-p ei-progress-file) (delete-file ei-progress-file))
    (find-file (car (chapter-files)))
    (let* ((id (car (seq-filter (lambda (i) (= (ei-chapter-of i)
                                                (string-to-number (substring (file-name-nondirectory (buffer-file-name)) 0 2))))
                                ei--ids)))
           (answer (save-excursion
                     (goto-char (point-min))
                     (re-search-forward (format "^#\\+NAME: answer-%s$" (regexp-quote id)))
                     (forward-line 1)
                     (nth 1 (org-babel-get-src-block-info t)))))
      (set-block-body (concat "ex-" id) answer)
      (ei-check id)
      (verify "the passed exercise is in the progress file" (member id (ei--load-progress)) (list id))
      (ei-forget-progress)
      (verify "ei-forget-progress empties it" (ei--load-progress) nil))
    (set-buffer-modified-p nil)))

(verify-finish "elisp-intro")
