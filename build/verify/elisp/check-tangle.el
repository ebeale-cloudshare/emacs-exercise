;;; check-tangle.el --- play every lesson of org-babel-tangle-exercise/  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of the whole folder.  Runs under
;; emacs -Q: tangling is core Org, and the tutorial must work without
;; anyone's config.  Each lesson is played with the keys it names.

(require 'org)
(require 'ob-tangle)

(setq org-confirm-babel-evaluate nil      ; Lesson 9 runs a block while tangling
      make-backup-files nil)

(defvar dir (file-name-as-directory verify-file))
(defun path (f) (expand-file-name f dir))
(defun keys (k) (execute-kbd-macro (kbd k)))
(defun goto (re) (goto-char (point-min)) (re-search-forward re) (beginning-of-line))
(defun sh (cmd)
  "Run CMD in the exercise folder; return (EXIT OUTPUT), output trimmed."
  (let ((default-directory dir))
    (with-temp-buffer
      (let ((exit (call-process "sh" nil t nil "-c" cmd)))
        (list exit (string-trim (buffer-string)))))))
(defun out (cmd) (cadr (sh cmd)))
(defun generated ()
  "Files the lessons wrote: out/ (recursively) and the folder's .el/.sh."
  (append (mapcar (lambda (f) (file-relative-name f dir))
                  (directory-files-recursively (path "out") "\\`[^.]"))
          (directory-files dir nil "\\.\\(el\\|sh\\)\\'")))

(defconst code-words '("LAMPLIGHT" "INKWELL" "THIMBLE" "EMBER" "RIBBON" "ANVIL" "TORCH"
                       "EASEL" "COMPASS" "ORCHARD" "DRIFTWOOD" "ECHO"))

(verify "first letters spell the answer"
        (mapconcat (lambda (w) (substring w 0 1)) code-words "") "LITERATECODE")

(find-file (path "tangle-tutorial.org"))
(org-fold-show-all)

(verify "out/ starts empty but for its .gitignore" (generated) nil)

(verify-safely "without ob-shell, :var is left out (why Read Me has a setup block)"
  (verify "ob-shell isn't loaded yet" (featurep 'ob-shell) nil)
  (goto "^#\\+begin_src sh :tangle out/lesson-09.sh")
  (keys "C-u C-c C-v t")
  (verify "no start= line" (string-match-p "^start=" (out "cat out/lesson-09.sh")) nil))

(verify-safely "read me: the setup block"
  (goto "^(require 'ob-shell)")
  (keys "C-c C-c")
  (verify "C-c C-c loads ob-shell" (featurep 'ob-shell) t))

(verify-safely "lesson 1"
  (goto-char (point-min))
  (keys "C-c C-v t")
  (verify "C-c C-v t, sh out/lesson-01.sh" (out "sh out/lesson-01.sh") (nth 0 code-words)))

(verify-safely "lesson 2"
  (verify ":tangle yes names files after the Org file"
          (list (out "cat tangle-tutorial.sh") (out "cat tangle-tutorial.el"))
          '("echo \"First half: INK\"" ";; Second half: WELL")))

(verify-safely "lesson 3"
  (verify "whole file: the first block stops the script"
          (sh "sh out/lesson-03.sh")
          '(1 "Too much: tangle only the block below, with C-u C-c C-v t."))
  (goto "^echo ELBMIHT")
  (keys "C-u C-c C-v t")
  (verify "C-u C-c C-v t on the second block" (sh "sh out/lesson-03.sh") (list 0 (nth 2 code-words))))

(verify-safely "lesson 4"
  (goto "^printf 'M'")
  (verify "the drawer gives the block its target"
          (cdr (assq :tangle (nth 2 (org-babel-get-src-block-info)))) "out/lesson-04.sh")
  (verify "C-c C-v I is bound" (key-binding (kbd "C-c C-v I")) 'org-babel-view-src-block-info)
  (verify "the :tangle no block stays out" (out "sh out/lesson-04.sh") (nth 3 code-words)))

(verify-safely "lesson 5"
  (verify "blank lines between blocks (padline)"
          (out "cat out/lesson-05.sh") "w=R\n\nw=\"${w}IB\"\n\nw=\"${w}BON\"\necho \"$w\"")
  (delete-file (path "out/lesson-05.sh"))
  (delete-file (path "out/lesson-01.sh"))
  (goto "^w=\"\\${w}IB\"")
  (keys "C-u C-u C-c C-v t")
  (verify "C-u C-u C-c C-v t writes that file" (out "sh out/lesson-05.sh") (nth 4 code-words))
  (verify "and no other" (file-exists-p (path "out/lesson-01.sh")) nil))

(verify-safely "lesson 6"
  (verify ":shebang makes it executable" (file-modes (path "out/tools/lesson-06")) #o755)
  (verify "run without sh" (out "out/tools/lesson-06") (nth 5 code-words)))

(verify-safely "lesson 7"
  (verify ":noweb no: the shell chokes" (car (sh "sh out/lesson-07.sh 2>/dev/null")) 2)
  (goto "^#\\+begin_src sh :tangle out/lesson-07.sh :noweb no")
  (re-search-forward ":noweb no")
  (replace-match ":noweb yes")
  (verify "C-c C-v v previews the expansion"
          (org-babel-expand-src-block) "word=\"TOR\"\nword=\"${word}CH\"\necho \"$word\"")
  (keys "C-c C-v t")
  (verify ":noweb yes" (out "sh out/lesson-07.sh") (nth 6 code-words)))

(verify-safely "lesson 8"
  (verify ":noweb-ref collects the drawer's blocks" (out "sh out/lesson-08.sh") (nth 7 code-words)))

(verify-safely "lesson 9"
  (verify "the tangled file"
          (out "cat out/lesson-09.sh")
          (string-join '("# Tangled from Lesson 9" "start='COM'" "end='PASS'"
                         "echo '====='" "echo \"${start}${end}\"" "echo '====='" "# The end")
                       "\n"))
  (verify "run it" (out "sh out/lesson-09.sh") (concat "=====\n" (nth 8 code-words) "\n=====")))

(verify-safely "lesson 10"
  (verify "the misspelling" (out "sh out/lesson-10.sh") "OCRHARD")
  (find-file (path "out/lesson-10.sh"))
  (verify "link comments"
          (and (string-match-p "^# \\[\\[file:\\.\\./tangle-tutorial\\.org::\\*Lesson 10" (buffer-string)) t) t)
  (goto-char (point-min))
  (search-forward "OCRHARD")
  (replace-match "ORCHARD")
  (save-buffer)
  (verify "org-babel-detangle" (org-babel-detangle) 1)
  (search-backward "echo")
  (org-babel-tangle-jump-to-org)
  (verify "jump-to-org lands on the block, with the fix"
          (list (buffer-name) (string-trim (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
          (list "tangle-tutorial.org" (format "echo \"%s\"" (nth 9 code-words))))
  (keys "C-c C-v t")
  (verify "tangling again keeps the fix" (out "sh out/lesson-10.sh") (nth 9 code-words)))

(verify-safely "lesson 11"
  (verify "the target came from the OUTFILE property" (out "sh out/lesson-11.sh") (nth 10 code-words)))

(verify-safely "lesson 12"
  (keys "C-c C-v f mini-config.org RET")
  (verify "C-c C-v f writes mini-config.el without the :tangle no block"
          (list (file-exists-p (path "mini-config.el"))
                (string-match-p "never be loaded" (out "cat mini-config.el")))
          '(t nil))
  (delete-file (path "mini-config.el"))
  (org-babel-load-file (path "mini-config.org"))
  (verify "org-babel-load-file, then (tangle-ex-word)" (tangle-ex-word) (nth 11 code-words)))

(verify-safely "everything generated is git-ignored"
  (let ((ignored (with-temp-buffer (insert-file-contents (path ".gitignore"))
                                   (split-string (buffer-string) "\n" t))))
    (verify "top-level files"
            (seq-remove (lambda (f) (or (string-prefix-p "out/" f) (member (concat "/" f) ignored)))
                        (generated))
            nil)
    (verify "out/ ignores all but itself" (out "cat out/.gitignore") "*\n!.gitignore")))

(verify-safely "final lesson"
  (with-current-buffer "tangle-tutorial.org"
    (goto "^#\\+begin_src emacs-lisp :var answer=\"\"")
    (verify "empty" (org-babel-execute-src-block) "Not yet.  Check your code words.")
    (re-search-forward "answer=\"\"")
    (replace-match "answer=\"literate code\"")
    (beginning-of-line)
    (verify "LITERATE CODE" (org-babel-execute-src-block)
            "Correct!  Everything you wrote here can now leave the notebook.")))

(verify-safely "reset"
  (with-current-buffer "tangle-tutorial.org"
    (goto "^\\* Reset")
    (org-babel-next-src-block)
    (org-babel-execute-src-block))
  (verify "everything generated is gone" (generated) nil)
  (verify "out/.gitignore stays" (file-exists-p (path "out/.gitignore")) t))

(verify-finish "tangle")
