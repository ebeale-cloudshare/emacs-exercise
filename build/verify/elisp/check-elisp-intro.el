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

(load (expand-file-name "check-ei-lib.el" (file-name-directory load-file-name)) nil t)

(defvar dir (file-name-as-directory verify-file))
(defvar only (let ((e (getenv "EI_CHAPTERS"))) (and e (split-string e))))

(defun chapter-files ()
  (seq-filter (lambda (f) (or (null only) (member (substring (file-name-nondirectory f) 0 2) only)))
              (directory-files dir t "\\`[0-9][0-9]-.*\\.org\\'")))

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
      (load-library-here label)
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
      (setq seen-ids (append (verify-exercises label chapter) seen-ids)))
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
