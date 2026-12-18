;;; check-org-workflow.el --- run every lesson of org-workflow-exercise.org  -*- lexical-binding: t -*-

;; Runs with your config loaded (see config-env.el): the lessons rely on
;; its TODO sequence, hydra-org, toc-org and ob-jq.  Each lesson is
;; replayed with the keys the lesson names, where batch can take them.

(load (expand-file-name "config-env.el" (file-name-directory load-file-name)) nil t)

(unless (config-env-available-p)
  (verify-skip "org-workflow" (format "no %s or %s" config-env-file config-env-packages)))

(config-env-load)
(require 'org)
(find-file verify-file)
(org-mode)
(org-fold-show-all)

(defun goto-text (re) (goto-char (point-min)) (re-search-forward re) (beginning-of-line))
(defun heading () (org-get-heading t t t t))
(defun keys (k) (execute-kbd-macro (kbd k)))
(defun run-block () (org-babel-execute-src-block))
(defun string-at-line () (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(defconst code-words '("NOVA" "ECLIPSE" "BINARY" "UMBRA" "LUNAR" "ALBEDO"))

(verify "first letters spell the final answer"
        (mapconcat (lambda (w) (substring w 0 1)) code-words "") "NEBULA")

(verify-safely "your config is in force"
  (verify "C-c h in Org is hydra-org" (key-binding (kbd "C-c h")) 'hydra-org/body)
  (verify "no #+TODO line overrides your sequence"
          (save-excursion (goto-char (point-min)) (re-search-forward "^#\\+\\(TODO\\|SEQ_TODO\\|TYP_TODO\\):" nil t))
          nil)
  (verify "TODO keywords" org-todo-keywords-1
          '("TODO" "IN-PROGRESS" "NEEDS-REVIEW" "DONE" "DELEGATED" "CANCELED")))

(verify-safely "contents: toc-org leaves the list as it is, and C-c C-o follows it"
  (let ((before (buffer-string)))
    (toc-org-insert-toc)
    (verify "saving would not change the Contents" (buffer-string) before))
  (goto-text "^- \\[\\[#lesson-3")
  (forward-char 4)
  (org-open-at-point)
  (verify "C-c C-o on Lesson 3's entry" (heading) "Lesson 3: Sparse Trees by Keyword"))

(verify-safely "lesson 1: hydra-org"
  (goto-text "^\\*\\*\\* Deneb")
  (let (letters)
    (dolist (k '("C-c h b" "n" "n" "f"))
      (keys k)
      (push (substring (heading) -2 -1) letters))
    (when (fboundp 'hydra-keyboard-quit) (hydra-keyboard-quit))
    (verify "C-c h b n n f spells NOVA" (apply #'concat (nreverse letters)) (nth 0 code-words))))

(verify-safely "lesson 2: the board"
  (goto-text "^#\\+NAME: board-check")
  (verify "before: the check says what is left"
          (run-block) "Not yet: Align the finder scope should be IN-PROGRESS")
  (pcase-dolist (`(,title ,k ,state)
                 '(("Align the finder scope" "C-c C-t" "IN-PROGRESS")
                   ("Recalibrate the clock drive" "S-<right> S-<right> S-<right>" "DELEGATED")
                   ("Photograph the Orion nebula" "C-c h t" "DONE")
                   ("Clean the mirror" "S-<left> S-<left> S-<left>" "TODO")
                   ("Order a new eyepiece" "M-6 C-c C-t" "CANCELED")))
    (goto-text (concat "^\\*\\*\\* [A-Z-]+ " (regexp-quote title)))
    (keys k)
    (when (fboundp 'hydra-keyboard-quit) (hydra-keyboard-quit))
    (verify (format "%s: %s" title k) (org-get-todo-state) state))
  (goto-text "^#\\+NAME: board-check")
  (verify "after: the code word" (run-block) (nth 1 code-words)))

(verify-safely "lesson 3: sparse tree in a narrowed subtree"
  (goto-text "^\\*\\* The Night Log")
  (keys "C-x n s")
  (keys "C-c / T NEEDS-REVIEW RET")
  (let (letters)
    (goto-char (point-min))
    (while (re-search-forward "^\\*\\*\\* " nil t)
      (unless (org-invisible-p (line-beginning-position))
        (push (substring (heading) 0 1) letters)))
    (verify "visible headings spell BINARY" (apply #'concat (nreverse letters)) (nth 2 code-words)))
  (keys "C-c C-c")
  (keys "C-x n w")
  (verify "C-x n w widens" (buffer-narrowed-p) nil)
  (org-fold-show-all))

(verify-safely "lesson 4: shell"
  (goto-text "^#\\+begin_src shell")
  (verify "C-c C-c" (string-trim (run-block)) (nth 3 code-words)))

(verify-safely "lesson 5: awk"
  (goto-text "^#\\+begin_src awk")
  (verify "limit 4" (string-trim (format "%s" (run-block))) "LPUTNARSO")
  (goto-text "^#\\+begin_src awk")
  (re-search-forward ":var limit=4")
  (replace-match ":var limit=1.5")
  (beginning-of-line)
  (verify "limit 1.5" (string-trim (format "%s" (run-block))) (nth 4 code-words)))

(verify-safely "lesson 6: jq"
  (goto-text "^#\\+begin_src jq")
  (verify "quoted" (string-trim (run-block)) (format "%S" (nth 5 code-words)))
  (end-of-line)
  (insert " :cmd-line -r")
  (beginning-of-line)
  (verify "with -r" (string-trim (run-block)) (nth 5 code-words)))

(verify-safely "final lesson"
  (goto-text "^#\\+begin_src emacs-lisp :var answer=\"\"")
  (verify "empty answer" (run-block) "Clouds.  Check your code words.")
  (re-search-forward "answer=\"\"")
  (replace-match "answer=\"nebula\"")
  (beginning-of-line)
  (verify "NEBULA (any case)" (run-block) "Clear skies!  The logbook is complete."))

(verify-finish "org-workflow")
