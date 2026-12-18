;;; check-magit-nav.el --- solve every lesson of magit-nav-exercise.txt  -*- lexical-binding: t -*-

;; Runs with your config loaded (Magit comes from it).  The helper
;; builds its sandbox next to the file it is loaded from, so this runs
;; inside run_elisp.py's temp dir.  Lesson 4's commit is made with git
;; here: `c c' needs with-editor, which batch Emacs can't serve.  The
;; terminal test (pty_harness.py / verify-pty.el) commits with c c.

(load (expand-file-name "config-env.el" (file-name-directory load-file-name)) nil t)

(unless (config-env-available-p)
  (verify-skip "magit-nav" (format "no %s or %s" config-env-file config-env-packages)))

(config-env-load)
(require 'magit)
(transient-mark-mode 1)
(find-file verify-file)
(goto-char (point-max))
(search-backward "END-OF-HELPER")
(save-excursion (backward-sexp) (eval (read (current-buffer)) nil))

(defun keys (k) (execute-kbd-macro (kbd k)))
(defun wait-for (pred &optional secs)
  (let ((end (+ (float-time) (or secs 10))))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.1))
    (funcall pred)))
(defun status () (magit-status-setup-buffer mnav-dir) (current-buffer))
(defun goto-text (re) (goto-char (point-min)) (re-search-forward re) (beginning-of-line))
(defun check-message () (mnav-check))

(verify "sandbox is under the exercise file's dir"
        (file-in-directory-p mnav-dir (file-name-directory verify-file)) t)

(mnav-start)
(verify "mnav-start opens the status buffer" (derived-mode-p 'magit-status-mode) 'magit-status-mode)

(verify-safely "the repository is the same every time"
  (let ((head (mnav--git mnav-dir "rev-parse" "HEAD" "experiment" "stash@{0}")))
    (mnav-start)
    (verify "rebuilding gives the same commits" (mnav--git mnav-dir "rev-parse" "HEAD" "experiment" "stash@{0}") head)
    (verify "sandbox identity" (string-trim (mnav--git mnav-dir "config" "user.email")) "you@cookbook.invalid")))

(verify-safely "every key the lessons teach is bound"
  (with-current-buffer (status)
    (verify "in the status buffer"
            (cl-remove-if (lambda (k) (key-binding (kbd k)))
                          '("g" "q" "n" "p" "M-n" "M-p" "^" "TAB" "RET" "s" "u" "c" "l" "z" "?"))
            nil))
  (verify "C-x g and C-c M-g" (list (key-binding (kbd "C-x g")) (key-binding (kbd "C-c M-g")))
          '(magit-status magit-file-dispatch)))

(verify-safely "lesson 1: untracked"
  (with-current-buffer (status)
    (goto-text "^Untracked files")
    (keys "TAB")
    (forward-line 1)
    (verify "the untracked file" (string-trim (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
            "honey.txt")
    (verify "its code word" (with-temp-buffer (insert-file-contents (expand-file-name "honey.txt" mnav-dir)) (buffer-string))
            "Code word: HONEY\n")))

(verify-safely "lesson 2: the second hunk"
  (with-current-buffer (status)
    (goto-text "^modified +notes.txt")
    (magit-section-show (magit-current-section))
    (keys "n n")
    (let ((hunk (magit-current-section)))
      (verify "n n lands on a hunk" (oref hunk type) 'hunk)
      (verify "the second hunk has ICING"
              (and (string-match-p "^\\+Code word: ICING$"
                                   (buffer-substring-no-properties (oref hunk start) (oref hunk end)))
                   t)
              t))))

(verify-safely "lesson 3: staging"
  (verify "before: nothing staged" (check-message) "Lesson 3: not yet: nothing is staged.")
  (with-current-buffer (status)
    (goto-text "^\\+Label every jar\\.")
    (keys "s")
    (goto-text "^\\+Add a pinch of salt\\.")
    (keys "C-SPC C-e s"))
  (verify "after: SAFFRON" (check-message) "Lesson 3: code word SAFFRON.  Lesson 4: not committed yet."))

(verify-safely "lesson 3: staging too much is caught"
  (mnav--git mnav-dir "add" "notes.txt")
  (verify "whole file staged" (string-prefix-p "Lesson 3: not yet: the staged notes.txt" (check-message)) t)
  (mnav--git mnav-dir "reset" "-q")
  (with-current-buffer (status)
    (goto-text "^\\+Label every jar\\.")
    (keys "s")
    (goto-text "^\\+Add a pinch of salt\\.")
    (keys "C-SPC C-e s")))

(verify-safely "lesson 4: commit"
  (mnav--git mnav-dir "commit" "-q" "-m" "Update the notes")
  (verify "THYME" (check-message) "Lesson 3: code word SAFFRON.  Lesson 4: code word THYME.")
  (verify "the rest is still unstaged"
          (mnav--git mnav-dir "diff" "-U0" "--no-color")
          (concat (string-join
                   (list "diff --git a/notes.txt b/notes.txt"
                         (format "index %s..%s 100644"
                                 (substring (string-trim (mnav--git mnav-dir "rev-parse" ":notes.txt")) 0 7)
                                 (substring (string-trim (mnav--git mnav-dir "hash-object" "notes.txt")) 0 7))
                         "--- a/notes.txt" "+++ b/notes.txt")
                   "\n")
                  "\n"
                  (let ((d (mnav--git mnav-dir "diff" "-U0" "--no-color")))
                    (substring d (string-match "^@@" d))))))

(verify-safely "lesson 5: the log"
  (with-current-buffer (status)
    (keys "l a")
    (verify "a log buffer" (derived-mode-p 'magit-log-mode) 'magit-log-mode)
    (goto-text "Try a sourdough starter")
    (keys "RET")
    (wait-for (lambda () (get-buffer (format "magit-revision: %s" (file-name-nondirectory (directory-file-name mnav-dir))))))
    (with-current-buffer (magit-get-mode-buffer 'magit-revision-mode)
      (verify "RET shows the body with OREGANO"
              (and (string-match-p "Code word: OREGANO" (buffer-string)) t) t))))

(verify-safely "lesson 6: blame"
  (find-file (expand-file-name "poem.txt" mnav-dir))
  (goto-char (point-min))
  (forward-line 3)
  (keys "C-c M-g b")
  (verify "blaming" (and (wait-for (lambda () (and (bound-and-true-p magit-blame-mode)
                                                   (magit-current-blame-chunk))))
                         t)
          t)
  (let ((chunk (magit-current-blame-chunk)))
    (verify "line 4's commit and author"
            (mnav--git mnav-dir "log" "-1" "--format=%s by %an" (oref chunk orig-rev))
            "Freshen up the poem by Rosemary\n"))
  (keys "q")
  (verify "q stops blaming" (bound-and-true-p magit-blame-mode) nil))

(verify-safely "lesson 7: stashes"
  (with-current-buffer (status)
    (goto-text "^stash@{0} On main: half-baked idea")
    (verify "RET on it shows it" (key-binding (kbd "RET")) 'magit-stash-show)
    (magit-stash-show "stash@{0}")
    (verify "and the stash has YEAST" (and (string-match-p "^\\+Code word: YEAST" (buffer-string)) t) t))
  (with-current-buffer (status)
    (keys "z z kept SPC aside RET")
    (verify "z z" (mnav--git mnav-dir "stash" "list" "--format=%gs")
            "kept aside\nOn main: half-baked idea\n")
    (verify "nothing left to stash" (mnav--git mnav-dir "diff" "HEAD") "")
    (keys "z p RET")
    (verify "z p" (mnav--git mnav-dir "stash" "list" "--format=%gs") "On main: half-baked idea\n")
    (verify "the changes are back" (and (string-match-p "Code word: ICING" (mnav--git mnav-dir "diff")) t) t)))

(verify-safely "final"
  (verify "HISTORY" (mnav-answer "history") "Correct!  You can read a repository's whole story now."))

(verify-safely "the helper refuses a sandbox it didn't make"
  (delete-file (expand-file-name mnav-marker mnav-root))
  (verify "no marker: mnav-start refuses"
          (condition-case e (progn (mnav-start) nil) (user-error (car e)))
          'user-error))

(verify-finish "magit-nav")
