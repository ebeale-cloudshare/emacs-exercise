;;; verify-babel.el --- run every lesson of org-babel-nav-exercise.org  -*- lexical-binding: t -*-

(require 'org)
(require 'ob)

(setq org-confirm-babel-evaluate nil)
(find-file verify-file)
(org-mode)

(defun run-block () (org-babel-execute-src-block))
(defun goto-text (re) (goto-char (point-min)) (re-search-forward re))
(defun result-after-line ()
  "The first `: ' result line after point."
  (re-search-forward "^: \\(.*\\)$")
  (match-string-no-properties 1))
(defun expansion ()
  "What C-c C-v v would show for the block at point.
Called non-interactively, `org-babel-expand-src-block' returns the
expanded text instead of opening a preview buffer."
  (or (org-babel-expand-src-block) ""))

(verify-safely "lesson 1: stepping stones"
  (goto-text "^\\*\\* The Stepping Stones")
  (let (l)
    (dotimes (_ 5)
      (org-babel-next-src-block)
      (forward-line 1)
      (push (buffer-substring (line-beginning-position) (line-end-position)) l))
    (verify "C-c C-v n x5 spells AMBER" (nreverse l)
            '(";; letter: A" ";; letter: M" ";; letter: B" ";; letter: E" ";; letter: R")))
  (forward-line 1)
  (org-babel-goto-src-block-head)
  (verify "C-c C-v u" (buffer-substring (line-beginning-position) (line-end-position))
          "#+begin_src emacs-lisp"))

(verify-safely "lesson 2"
  (goto-text "string-to-list \"enotsedol")
  (verify "C-c C-c gives LODESTONE" (run-block) "LODESTONE"))

(verify-safely "lesson 3: named blocks and results"
  (verify "named blocks"
          (sort (org-babel-src-block-names) #'string<)
          '("great-work" "piece-one" "piece-three" "piece-two" "red-mineral-vault" "transmute"))
  (goto-char (point-min))
  (org-babel-goto-named-src-block "red-mineral-vault")
  (verify "C-c C-v g red-mineral-vault, run: CINNABAR" (run-block) "CINNABAR")
  (goto-char (point-min))
  (verify "C-c C-v r has the named result" (org-babel-result-names) '("red-mineral-vault"))
  (org-babel-goto-named-result "red-mineral-vault")
  (forward-line 1)
  (verify "named result value" (buffer-substring (line-beginning-position) (line-end-position))
          ": CINNABAR"))

(verify-safely "lesson 4: fix the typo"
  (goto-text "(upcse")
  (verify "broken block errors" (condition-case e (run-block) (error (car e))) 'void-function)
  (goto-text "(upcse")
  (replace-match "(upcase")
  (verify "fixed block gives HEMATITE" (run-block) "HEMATITE"))

(verify-safely "lesson 5: :var and expand"
  (goto-text "(apply #'string")
  (verify "C-c C-v i shows the var"
          (assq :var (nth 2 (org-babel-get-src-block-info)))
          '(:var codes (69 77 69 82 65 76 68)))
  (verify "runs to EMERALD" (run-block) "EMERALD")
  (goto-text "(apply #'string")
  (verify "C-c C-v v binds codes"
          (and (string-match-p (regexp-quote "(codes '((69 77 69 82 65 76 68)))") (expansion)) t) t))

(verify-safely "lesson 6: noweb"
  (goto-text "^ <<piece-one>>")
  (let ((x (expansion)))
    (verify "C-c C-v v replaces every <<piece>>"
            (and (string-match-p "<<piece" x) t) nil)
    (verify "expansion is non-empty" (> (length x) 20) t))
  (verify "runs to MERCURY" (run-block) "MERCURY"))

(verify-safely "lesson 7: #+CALL"
  (goto-text "^#\\+CALL: transmute")
  (org-ctrl-c-ctrl-c)
  (verify "CALL transmute gives YTTRIUM" (result-after-line) "YTTRIUM")
  (goto-text "call_transmute")
  (org-ctrl-c-ctrl-c)
  (verify "inline call result"
          (and (search-forward "{{{results(=Gold!" (line-end-position) t) t) t))

(verify-safely "final"
  (goto-text "^#\\+CALL: great-work")
  (org-ctrl-c-ctrl-c)
  (verify "placeholder answer fizzles"
          (string-prefix-p "The flask fizzles." (result-after-line)) t)
  (goto-text "great-work(answer=\"\\(\\?+\\)")
  (replace-match "ALCHEMY" t t nil 1)
  (beginning-of-line)
  (org-ctrl-c-ctrl-c)
  (verify "ALCHEMY completes the great work"
          (string-prefix-p "THE GREAT WORK IS COMPLETE." (result-after-line)) t))

(verify-safely "cipher table"
  (goto-char (point-min))
  (org-link-search "cipher-table")
  (verify "org-link-search cipher-table"
          (buffer-substring (line-beginning-position) (line-end-position))
          "#+NAME: cipher-table"))

(verify "codes spell ALCHEMY"
        (mapconcat (lambda (w) (substring w 0 1))
                   '("AMBER" "LODESTONE" "CINNABAR" "HEMATITE" "EMERALD" "MERCURY" "YTTRIUM") "")
        "ALCHEMY")

(set-buffer-modified-p nil)
(verify-finish "org-babel-nav")
