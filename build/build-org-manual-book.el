;;; build-org-manual-book.el --- build the Org Manual, one file per chapter  -*- lexical-binding: t; coding: utf-8 -*-

;; Reads build/org-manual-book/org.org, the manual's own Org source,
;; and splits it into one Org file per chapter plus index.org, in
;; org-manual-book/: headings move up one level, links between chapters
;; become file: links, the Texinfo-only macros, keywords and properties
;; are expanded or removed, and each chapter gets the footnotes it uses.
;; The license text comes from doclicense.texi through texi-org-lib.el.
;; build-org-manual-book.py implements the same algorithm and must
;; produce byte-identical files: change both.  Functions here are in the
;; same order and have the same names as there.
;;
;; Usage: emacs --batch -Q -l build/build-org-manual-book.el [OUTPUT-DIR]

(require 'cl-lib)
(require 'subr-x)

(defconst omb-here (file-name-directory (or load-file-name buffer-file-name)))
(load (expand-file-name "texi-org-lib.el" omb-here) nil t)

(defconst omb-root (file-name-directory (directory-file-name omb-here)))
(defconst omb-src (expand-file-name "org-manual-book" omb-here))
(setq tol-src omb-src tol-program "build-org-manual-book")

(defconst omb-title "The Org Manual: a chapter-by-chapter edition")
(defconst omb-commit "489c49e190d")
(defconst omb-emacsver "31.0.50")
(defconst omb-orgver "9.7")     ; the {{{version}}} macro: major.minor of lisp/org/org.el (9.7.11)
(defconst omb-todo "#+todo: REVIEW FIXME | DONE")
(defconst omb-eval "#+property: header-args :eval no")
(defconst omb-drop-keywords "cindex\\|vindex\\|kindex\\|findex\\|texinfo\\|attr_texinfo")
(defconst omb-properties '("DESCRIPTION" "APPENDIX" "INDEX" "copying" "UNNUMBERED" "ALT_TITLE"))
(defconst omb-raw "example\\|src\\|export\\|comment") ; blocks whose lines are left alone
(defconst omb-def-blocks '(("defun" . "Function") ("defopt" . "User Option")))

(cl-defstruct omb-chapter title props start (lines nil) (flags nil) file label)

(defun omb-read-source ()
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents (expand-file-name "org.org" omb-src)))
    (vconcat (split-string (buffer-string) "\n"))))

(defun omb-block-flags (lines)
  "For each line, whether it is part of a block whose text is not Org."
  (let ((inside nil))
    (vconcat
     (mapcar (lambda (line)
               (cond ((and (not inside)
                           (string-match-p (format "\\`[ \t]*#\\+begin_\\(%s\\)\\([ \t]\\|\\'\\)" omb-raw) line))
                      (setq inside t))
                     ((and inside
                           (string-match-p (format "\\`[ \t]*#\\+end_\\(%s\\)\\([ \t]\\|\\'\\)" omb-raw) line))
                      (setq inside nil)
                      t)
                     (t inside)))
             lines))))

(defun omb-drawer-end (lines i)
  "If LINES[I] opens a property drawer, the index after it; else I."
  (if (and (< i (length lines)) (equal (tol-strip (aref lines i)) ":PROPERTIES:"))
      (let ((j (1+ i)))
        (while (not (equal (tol-strip (aref lines j)) ":END:"))
          (let ((l (aref lines j)))
            (unless (and (string-match "\\`[ \t]*:\\([A-Za-z_]+\\):" l)
                         (member (match-string 1 l) omb-properties))
              (tol-die "unexpected property line %S" l)))
          (setq j (1+ j)))
        (1+ j))
    i))

(defun omb-properties (lines i)
  "The property drawer at LINES[I], as an alist."
  (let ((props nil) (k (1+ i)) (end (1- (omb-drawer-end lines i))))
    (while (< k end)
      (let ((l (aref lines k)))
        (string-match "\\`[ \t]*:\\([A-Za-z_]+\\):[ \t]*\\(.*\\)\\'" l)
        (push (cons (match-string 1 l) (tol-strip (match-string 2 l))) props))
      (setq k (1+ k)))
    (nreverse props)))

(defun omb-split-chapters (lines flags)
  "A list of chapters, each with its title, properties, lines and flags."
  (let ((chapters nil) (i 0) (n (length lines)))
    (while (< i n)
      (let ((line (aref lines i)))
        (cond ((and (not (aref flags i)) (string-prefix-p "* " line))
               (push (make-omb-chapter
                      :title (tol-strip (replace-regexp-in-string "[ \t]+:[a-z]+:\\'" "" (substring line 2)))
                      :props (omb-properties lines (1+ i))
                      :start (omb-drawer-end lines (1+ i)))
                     chapters))
              ((and chapters (>= i (omb-chapter-start (car chapters))))
               (push line (omb-chapter-lines (car chapters)))
               (push (aref flags i) (omb-chapter-flags (car chapters))))))
      (setq i (1+ i)))
    (dolist (ch chapters)
      (setf (omb-chapter-lines ch) (vconcat (nreverse (omb-chapter-lines ch)))
            (omb-chapter-flags ch) (vconcat (nreverse (omb-chapter-flags ch)))))
    (nreverse chapters)))

(defun omb-heading-title (line)
  (tol-strip (replace-regexp-in-string "\\`\\*+[ \t]+" "" line)))

(defun omb-assign-files (chapters)
  "Give each kept chapter a file and a label; return them in order."
  (let ((kept nil) (chapter 0) (appendix 0))
    (dolist (ch chapters)
      (let ((props (omb-chapter-props ch)))
        (if (or (assoc "INDEX" props) (assoc "copying" props)
                (member (omb-chapter-title ch) '("Export Setup" "Footnotes")))
            (setf (omb-chapter-file ch) nil)
          (if (assoc "APPENDIX" props)
              (setf (omb-chapter-label ch) (string (+ ?A appendix))
                    (omb-chapter-file ch) (format "%c-%s.org" (+ ?a appendix) (tol-slug (omb-chapter-title ch)))
                    appendix (1+ appendix))
            (setq chapter (1+ chapter))
            (setf (omb-chapter-label ch) (number-to-string chapter)
                  (omb-chapter-file ch) (format "%02d-%s.org" chapter (tol-slug (omb-chapter-title ch)))))
          (push ch kept))))
    (nreverse kept)))

(defun omb-link-tables (kept)
  "Heading titles and <<targets>> of every kept chapter, mapped to files."
  (let ((headings (make-hash-table :test 'equal))
        (targets (make-hash-table :test 'equal)))
    (cl-flet ((setdefault (key val) (unless (gethash key headings) (puthash key val headings))))
      (dolist (ch kept)
        (setdefault (omb-chapter-title ch) (cons (omb-chapter-file ch) t))
        (cl-loop for line across (omb-chapter-lines ch)
                 for inb across (omb-chapter-flags ch)
                 unless inb
                 do (progn
                      ;; A [[*Title]] link finds the first heading so called.
                      (when (string-match-p "\\`\\*+ " line)
                        (setdefault (omb-heading-title line) (cons (omb-chapter-file ch) nil)))
                      (let ((start 0))
                        (while (string-match "<<\\([^<>]+\\)>>" line start)
                          (puthash (match-string 1 line) (omb-chapter-file ch) targets)
                          (setq start (match-end 0))))))))
    (cons headings targets)))

(defun omb-verbatim (text)
  (cond ((not (string-search "=" text)) (concat "=" text "="))
        ((not (string-search "~" text)) (concat "~" text "~"))
        (t text)))

(defun omb-expand-macros (text)
  (let ((out "") (pos 0))
    ;; An argument never holds }}}; the ) may be missing ({{{var(X}}}, a typo).
    (while (string-match "{{{\\([a-z]+\\)\\((\\(\\(?:[^}]\\|}[^}]\\|}}[^}]\\)*?\\))?\\)?}}}" text pos)
      (let* ((name (match-string 1 text))
             (whole (match-string 0 text))
             (mb (match-beginning 0)) (me (match-end 0))
             (arg (string-replace "\\," "," (or (match-string 3 text) "")))
             (rep (cond ((equal name "kbd") (omb-verbatim arg))
                        ((member name '("var" "cite")) (concat "/" arg "/"))
                        ((equal name "version") omb-orgver)
                        (t whole))))
        (setq out (concat out (substring text pos mb) rep) pos me)))
    (concat out (substring text pos))))

(defun omb-rewrite-links (text file tables)
  (let ((headings (car tables)) (targets (cdr tables)) (out "") (pos 0))
    (while (string-match "\\[\\[\\([^][]+\\)\\]\\(\\[\\(\\(?:.\\|\n\\)*?\\)\\]\\)?\\]" text pos)
      (let* ((mb (match-beginning 0)) (me (match-end 0))
             (raw (match-string 1 text))
             (part2 (match-string 2 text))
             (desc (match-string 3 text))
             (rep (match-string 0 text))
             (path (string-join (tol-split-ws raw) " ")))
        (cond
         ((and (> mb 0) (memq (aref text (1- mb)) '(?= ?~))))   ; an example of a link, in verbatim text
         ((string-prefix-p "*" path)
          (let ((stripped (string-trim-left path "\\*+")))
            (when (and (not (gethash (substring path 1) headings)) (gethash stripped headings))
              (setq path (concat "*" stripped)       ; [[**Title]], a typo in the source
                    rep (format "[[%s]%s]" path (or part2 "")))))
          (let ((hit (gethash (substring path 1) headings)))
            (unless hit (tol-die "link to unknown heading %S" path))
            (cond ((cdr hit)
                   (setq rep (format "[[file:%s][%s]]" (car hit) (or desc (substring path 1)))))
                  ((not (equal (car hit) file))
                   (setq rep (format "[[file:%s::%s][%s]]" (car hit) path (or desc (substring path 1))))))))
         ((string-prefix-p "#" path) (tol-die "link to a custom id %S" path))
         ((not (string-match-p "\\`\\(?:[a-zA-Z][a-zA-Z0-9+.-]*:\\|[./~(]\\)" path))
          (let ((f (gethash path targets)))
            (when (and (null f) (gethash path headings))
              (setq f (car (gethash path headings))))
            (when (and f (not (equal f file)))
              (setq rep (format "[[file:%s::%s][%s]]" f path (or desc path)))))))
        (setq out (concat out (substring text pos mb) rep) pos me)))
    (concat out (substring text pos))))

(defun omb-signature (category options)
  "A defun or defopt block's :options line as a bold Org line."
  (let ((words (tol-split-ws options)))
    (string-join (append (list (format "*%s:*" category) (omb-verbatim (car words)))
                         (mapcar (lambda (w) (if (string-prefix-p "&" w) w (concat "/" w "/")))
                                 (cdr words)))
                 " ")))

(defun omb-convert-text (lines file tables)
  "Text lines outside blocks: macros, links, Texinfo-only markup."
  (when lines
    (let* ((v (vconcat lines)) (n (length v)) (i 0) (kept nil))
      (while (< i n)
        (let* ((line (aref v i))
               (next (and (< (1+ i) n) (aref v (1+ i))))
               (m (and (string-match "\\`\\([ \t]*\\)#\\+attr_texinfo: :options \\(.*\\)\\'" line)
                       (list (match-string 1 line) (match-string 2 line))))
               (b (and m next (string-match "\\`[ \t]*#\\+begin_\\(defun\\|defopt\\)\\'" next)
                       (match-string 1 next))))
          (if b
              (progn (push (concat (nth 0 m) (omb-signature (cdr (assoc b omb-def-blocks)) (nth 1 m))) kept)
                     (setq i (+ i 2)))
            (when (string-match-p "\\`[ \t]*#\\+begin_\\(defun\\|defopt\\)\\'" line)
              (tol-die "defun block without :options: %S" line))
            (unless (or (string-match-p "\\`[ \t]*#\\+end_\\(defun\\|defopt\\)\\'" line)
                        (string-match-p (format "\\`[ \t]*#\\+\\(%s\\):" omb-drop-keywords) line))
              (push line kept))
            (setq i (1+ i)))))
      (let ((text (string-join (nreverse kept) "\n")))
        (setq text (replace-regexp-in-string "@@texinfo:.*?@@" "" text t t))
        (setq text (omb-expand-macros text))
        (setq text (omb-rewrite-links text file tables))
        (split-string text "\n")))))

(defun omb-convert-lines (lines flags file tables)
  "Promote headings, drop their drawers, convert text between blocks."
  (let ((out nil) (seg nil) (i 0) (n (length lines)))
    (cl-flet ((flush-seg ()
                (dolist (l (omb-convert-text (nreverse seg) file tables)) (push l out))
                (setq seg nil)))
      (while (< i n)
        (let ((line (aref lines i)))
          (cond ((aref flags i)
                 (flush-seg) (push line out) (setq i (1+ i)))
                ((string-match-p "\\`\\*+ " line)
                 (flush-seg)
                 (dolist (l (omb-convert-text (list (substring line 1)) file tables)) (push l out))
                 (setq i (omb-drawer-end lines (1+ i))))
                (t (push line seg) (setq i (1+ i))))))
      (flush-seg))
    (nreverse out)))

(defun omb-footnote-defs (chapters)
  "The definitions in the source's * Footnotes chapter, by label (an alist)."
  (let ((ch (cl-find "Footnotes" chapters :key #'omb-chapter-title :test #'equal))
        (defs nil) (cur nil))
    (cl-loop for line across (omb-chapter-lines ch)
             do (progn
                  (when (string-match "\\`\\[fn:\\([0-9]+\\)\\]" line)
                    (setq cur (match-string 1 line))
                    (push (list cur) defs))
                  (when cur (push line (cdr (car defs))))))
    (nreverse (mapcar (lambda (d) (cons (car d) (nreverse (cdr d)))) defs))))

(defun omb-footnotes-for (body defs used file tables)
  (let ((labels nil))
    (dolist (line body)
      (let ((start 0))
        (while (string-match "\\[fn:\\([0-9]+\\)\\]" line start)
          (let* ((mb (match-beginning 0)) (me (match-end 0)) (lab (match-string 1 line))
                 (before (and (> mb 0) (aref line (1- mb)))))
            (setq start me)
            ;; =[fn:1]= is an example, not a reference.
            (unless (and (memq before '(?= ?~)) (eq (tol-at line me) before))
              (when (and (assoc lab defs) (not (member lab labels)))
                (setq labels (append labels (list lab)))))))))
    (when labels
      (let ((out (list "" "* Footnotes")))
        (dolist (lab labels)
          (puthash lab file used)
          (setq out (append out (list "") (omb-convert-text (cdr (assoc lab defs)) file tables))))
        out))))

(defun omb-convert-chapter (ch tables defs used)
  (let* ((f (omb-chapter-file ch))
         (label (omb-chapter-label ch))
         (title (format (if (string-match-p "\\`[0-9]+\\'" label) "%s. %s" "Appendix %s: %s")
                        label (omb-chapter-title ch)))
         (out (list (concat "#+TITLE: " title) "#+STARTUP: content" omb-todo omb-eval ""
                    (format "Part of /%s/; see [[file:index.org][index.org]] for the copyright and licence." omb-title)
                    (format "In Info: [[info:org#%s][%s]]." (omb-chapter-title ch) (omb-chapter-title ch)) "")))
    (if (equal (omb-chapter-title ch) "GNU Free Documentation License")
        (let ((flags (make-hash-table :test 'equal))
              (lic (list nil)) (copying (list nil))
              (state (list (list :stack nil :copying nil))))
          (tol-preprocess "doclicense.texi" flags lic copying state)
          (append out (tol-run-body (make-tol-ctx :book (list :flags flags
                                                              :nodes (make-hash-table :test 'equal)
                                                              :anchors (make-hash-table :test 'equal)
                                                              :def-ids (make-hash-table :test 'equal))
                                                  :file f)
                                    (nreverse (car lic)))))
      (let ((body (omb-convert-lines (omb-chapter-lines ch) (omb-chapter-flags ch) f tables)))
        (append out body (omb-footnotes-for body defs used f tables))))))

(defun omb-index-file (kept titles copying tables)
  (let ((gfdl (omb-chapter-file (cl-find "GNU Free Documentation License" kept
                                         :key #'omb-chapter-title :test #'equal))))
    (append
     (list (concat "#+TITLE: " omb-title) "#+STARTUP: showall" ""
           "/The Org Manual/, split into one Org file per chapter so each one"
           "opens quickly and folds to its own outline.  The manual's source is"
           "already Org; this edition keeps its text and examples as they are."
           "The original is in Info: [[info:org#Top][Org Mode]]." ""
           "* How to use this edition"
           "- Each chapter opens folded to its headings: =TAB= on a heading"
           "  unfolds it, and =S-TAB= cycles the whole file.  =C-c C-o= on a link"
           "  follows it, into other chapters too; =C-c &= comes back."
           "- The examples are Org syntax shown as text, so you can copy them"
           "  into a scratch Org buffer and try them.  Source blocks keep the"
           "  original's =:eval no=: they are for reading, and =C-c C-c= does"
           "  not run them."
           "- The manual's indexes are in Info: =i= there looks a term up."
           "- This folder is generated from the manual's source by"
           "  =build/build-org-manual-book.el= (or =.py=).  Edits here are lost"
           "  when it is rebuilt; =git checkout org-manual-book= undoes them." ""
           "* Contents")
     (mapcar (lambda (ch) (format "- [[file:%s][%s]]" (omb-chapter-file ch) (gethash (omb-chapter-file ch) titles)))
             kept)
     (list "" "* Copyright and licence")
     (mapcar (lambda (l) (string-replace "\\copy " "© " l))
             (omb-convert-lines (omb-chapter-lines copying) (omb-chapter-flags copying) "index.org" tables))
     (list ""
           "This edition is a /Modified Version/ of the manual, as the GNU Free"
           "Documentation License defines it, published under the same license"
           (format "(version 1.3 or any later version; see [[file:%s][%s]])." gfdl gfdl)
           "Copyright © 2026 the emacs-exercise project, for the modifications:"
           "the division into chapter files and the conversion of the"
           "Texinfo-only markup, which are part of this Modified Version.  It has"
           "no Invariant Sections; the Front-Cover Text is “A GNU Manual” and the"
           "Back-Cover Text is as in (a) above.  The original is distributed with"
           "GNU Emacs and at [[https://orgmode.org/manual/]]." ""
           "* History"
           (format "- 2026: /%s/, published by the emacs-exercise" omb-title)
           "  project.  Split into chapter files from =doc/misc/org.org= of the"
           (format "  GNU Emacs %s development tree (commit %s), Org %s;" omb-emacsver omb-commit omb-orgver)
           "  Texinfo-only macros, keywords, properties and definition blocks"
           "  rewritten as plain Org or removed."
           "  Authors of the original: the Org Mode developers."))))

(defun omb-build (outdir)
  (let* ((lines (omb-read-source))
         (flags (omb-block-flags lines))
         (chapters (omb-split-chapters lines flags))
         (kept (omb-assign-files chapters))
         (tables (omb-link-tables kept))
         (defs (omb-footnote-defs chapters))
         (used (make-hash-table :test 'equal))
         (titles (make-hash-table :test 'equal)))
    (make-directory outdir t)
    (dolist (ch kept)
      (let ((out (omb-convert-chapter ch tables defs used)))
        (puthash (omb-chapter-file ch) (substring (car out) (length "#+TITLE: ")) titles)
        (tol-write-file (expand-file-name (omb-chapter-file ch) outdir) out)))
    (let ((unused (cl-remove-if (lambda (d) (gethash (car d) used)) defs)))
      (when unused (tol-die "footnotes never used: %s" (mapconcat #'car unused " "))))
    (let ((copying (cl-find-if (lambda (c) (assoc "copying" (omb-chapter-props c))) chapters)))
      (tol-write-file (expand-file-name "index.org" outdir) (omb-index-file kept titles copying tables)))))

(when noninteractive
  (omb-build (if command-line-args-left
                 (expand-file-name (car command-line-args-left))
               (expand-file-name "org-manual-book" omb-root)))
  (setq command-line-args-left nil))

;;; build-org-manual-book.el ends here
