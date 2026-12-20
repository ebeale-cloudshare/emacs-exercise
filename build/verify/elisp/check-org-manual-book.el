;;; check-org-manual-book.el --- verify the Org Manual in chapters  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of org-manual-book/.  Runs under
;; emacs -Q.
;;
;; - there is one file per chapter and appendix of org.org (not the
;;   indexes, Copying or Export Setup), plus index.org;
;; - every heading of those chapters is in the book, in order, one level
;;   up;
;; - every link resolves, across files too, and org-lint finds nothing
;;   (footnotes included: each chapter carries the ones it uses);
;; - no Texinfo-only macro, keyword, snippet or definition block is left
;;   outside the examples;
;; - the GNU FDL notices, the license text and the History are there.
;;
;; Whether the folder is what the converters produce is checked by the
;; org-manual-build step of run.el / run_all.py, not here.

(load (expand-file-name "check-book-lib.el" (file-name-directory load-file-name)) nil t)

(defvar dir (file-name-as-directory verify-file))
(defvar project (expand-file-name "../../../" (file-name-directory load-file-name)))

(defconst book-files (directory-files dir nil "\\.org\\'"))

(defun source-headings ()
  "Chapters (level 1) and headings of the kept chapters of org.org, in order."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "build/org-manual-book/org.org" project))
    ;; The manual's setup file (not vendored) makes TODO an ordinary word.
    (while (re-search-forward "^#\\+setupfile:.*$" nil t) (replace-match ""))
    (goto-char (point-min))
    (insert "#+todo: REVIEW FIXME | DONE\n")
    (org-mode)
    (let (chapters heads)
      (org-element-map (org-element-parse-buffer 'headline) 'headline
        (lambda (h)
          (let ((level (org-element-property :level h))
                (title (org-element-property :raw-value h)))
            (if (= level 1)
                (unless (or (org-element-property :INDEX h)
                            (org-element-property :COPYING h)
                            (member title '("Export Setup" "Footnotes")))
                  (push title chapters))
              (let ((chapter (org-element-lineage h '(headline))))
                (while (> (org-element-property :level chapter) 1)
                  (setq chapter (org-element-lineage chapter '(headline))))
                (unless (or (org-element-property :INDEX chapter)
                            (org-element-property :COPYING chapter)
                            (member (org-element-property :raw-value chapter) '("Export Setup" "Footnotes")))
                  ;; The book expands {{{kbd(KEYS)}}} to =KEYS=.
                  (push (cons (1- level) (replace-regexp-in-string "{{{kbd(\\(.*?\\))}}}" "=\\1=" title))
                        heads)))))))
      (list (nreverse chapters) (nreverse heads)))))

(defun book-headings (f)
  "Headings of book file F other than its Footnotes, as (LEVEL . TITLE)."
  (with-temp-buffer
    (insert-file-contents (expand-file-name f dir))
    (org-mode)
    (let (heads)
      (org-element-map (org-element-parse-buffer 'headline) 'headline
        (lambda (h)
          (let ((title (org-element-property :raw-value h)))
            (unless (and (= (org-element-property :level h) 1) (equal title "Footnotes"))
              (push (cons (org-element-property :level h) title) heads)))))
      (nreverse heads))))

(defun matches-title (f)
  (with-temp-buffer
    (insert-file-contents (expand-file-name f dir))
    (when (re-search-forward "^#\\+TITLE: \\(.*\\)$" nil t) (list (match-string 1)))))

(pcase-let* ((`(,chapters ,heads) (source-headings))
             (chapter-files (seq-remove (lambda (f) (equal f "index.org")) book-files)))
  (verify "one file per chapter and appendix, plus index.org"
          (length book-files) (1+ (length chapters)))
  (verify "each file's title is its chapter"
          (mapcar (lambda (f) (replace-regexp-in-string "\\`\\([0-9]+\\. \\|Appendix [A-Z]: \\)" ""
                                                        (car (matches-title f))))
                  chapter-files)
          chapters)
  (verify "every heading of the source is in the book, in order, one level up"
          (apply #'append (mapcar (lambda (f) (unless (string-match-p "gnu-free-documentation-license" f)
                                                (book-headings f)))
                                  chapter-files))
          heads))

(verify "every link resolves" (book-broken-links dir book-files t) nil)
(verify "org-lint finds nothing" (book-lint dir book-files) nil)

(let (leftovers)
  (dolist (f book-files)
    (let ((text (book-outside-blocks (book-text dir f))) (start 0))
      (while (string-match "{{{\\(kbd\\|var\\|cite\\|version\\)\\|^[ \t]*#\\+\\(cindex\\|vindex\\|kindex\\|findex\\|texinfo\\|attr_texinfo\\|begin_defun\\|begin_defopt\\)\\b\\|@@texinfo:" text start)
        (push (format "%s: %s" f (match-string 0 text)) leftovers)
        (setq start (match-end 0)))))
  (verify "no Texinfo-only markup is left outside the examples" (nreverse leftovers) nil))

(let ((index (book-text dir "index.org"))
      (gfdl (book-text dir (seq-find (lambda (f) (string-match-p "-gnu-free-documentation-license\\.org\\'" f)) book-files))))
  (dolist (s '("Modified Version" "A GNU Manual" "no Invariant Sections"
               "Permission is granted to copy, distribute and/or modify this document"
               "Copyright © 2004" "\n* History\n" "the emacs-exercise project"))
    (verify (format "index.org has %S" (string-trim s)) (and (string-search s index) t) t))
  (dolist (s '("Version 1.3, 3 November 2008" "0. PREAMBLE" "ADDENDUM: How to use this License"))
    (verify (format "the GFDL appendix has %S" s) (and (string-search s gfdl) t) t)))

(verify-finish "org-manual-book")
