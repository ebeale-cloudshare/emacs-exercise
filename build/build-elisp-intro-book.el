;;; build-elisp-intro-book.el --- build the Org edition of the Emacs Lisp Intro  -*- lexical-binding: t; coding: utf-8 -*-

;; Reads the Texinfo source in build/elisp-intro-book/ and the checked
;; exercises in elisp-intro-exercise/, and writes one Org file per
;; chapter plus index.org into elisp-intro-book/.
;; build-elisp-intro-book.py implements the same algorithm and must
;; produce byte-identical files: change both.  Functions here are in the
;; same order and have the same names as there.  The conversion itself
;; is in texi-org-lib.el (and texi_org_lib.py).
;;
;; Usage: emacs --batch -Q -l build/build-elisp-intro-book.el [OUTPUT-DIR]

(require 'cl-lib)
(require 'subr-x)

(defconst eib-here (file-name-directory (or load-file-name buffer-file-name)))
(load (expand-file-name "texi-org-lib.el" eib-here) nil t)

(defconst eib-root (file-name-directory (directory-file-name eib-here)))
(defconst eib-src (expand-file-name "elisp-intro-book" eib-here))
(defconst eib-course (expand-file-name "elisp-intro-exercise" eib-root))
(setq tol-src eib-src tol-program "build-elisp-intro-book")

(defconst eib-title "Programming in Emacs Lisp: an interactive Org edition")
(defconst eib-setup "#+PROPERTY: header-args:emacs-lisp :ei-setup (require 'elisp-intro (expand-file-name \"../elisp-intro-exercise/elisp-intro.el\"))")

(defconst eib-file-of
  '(("Preface" . "00-preface.org") ("Conclusion" . "18-conclusion.org")
    ("the-the" . "a-the-the.org") ("Kill Ring" . "b-kill-ring.org")
    ("Full Graph" . "c-full-graph.org")
    ("Free Software and Free Manuals" . "d-free-software.org")
    ("GNU Free Documentation License" . "gfdl.org")))
(defconst eib-course-of '(("a-the-the.org" . 18) ("c-full-graph.org" . 19)))
(defconst eib-appendix-letter
  '(("a-the-the.org" . "A") ("b-kill-ring.org" . "B")
    ("c-full-graph.org" . "C") ("d-free-software.org" . "D")))

(defun eib-course-files ()
  (sort (directory-files eib-course nil "\\`[0-9][0-9]-.*\\.org\\'") #'string<))

(defun eib-assign-files (nodes)
  "Give every node a file; return the ordered list of files."
  (let ((chapter-files (cl-remove-if-not (lambda (f) (<= (string-to-number (substring f 0 2)) 17))
                                         (eib-course-files)))
        files current (chapter 0))
    (dolist (nd nodes)
      (when (= (tol-level-of nd) 0)
        (let ((name (tol-node-name nd)))
          (setq current
                (cond ((member name '("Top" "Index" "About the Author"))
                       (if (equal name "Index") nil "index.org"))
                      ((and (equal (tol-node-cmd nd) "chapter") (not (equal name "Conclusion")))
                       (prog1 (nth chapter chapter-files) (setq chapter (1+ chapter))))
                      (t (cdr (assoc name eib-file-of)))))
          (when (and current (not (member current files)) (not (equal current "index.org")))
            (setq files (append files (list current))))))
      (setf (tol-node-file nd) current))
    files))

(defun eib-chapter-title (nd file ctx)
  (let ((tt (tol-heading-title ctx (tol-node-title nd))))
    (cond ((and (string-match "\\`[0-9][0-9]-" file) (not (equal file "00-preface.org")))
           (format "%d. %s" (string-to-number (substring file 0 2)) tt))
          ((assoc file eib-appendix-letter)
           (format "Appendix %s: %s" (cdr (assoc file eib-appendix-letter)) tt))
          (t tt))))

(defun eib-exercises-for (file)
  (let ((num (if (string-match "\\`[0-9][0-9]-" file)
                 (string-to-number (substring file 0 2))
               (cdr (assoc file eib-course-of)))))
    (if (or (null num) (= num 0) (> num 19) (equal file "18-conclusion.org"))
        nil
      (let* ((cf (car (cl-remove-if-not (lambda (f) (= (string-to-number (substring f 0 2)) num))
                                        (eib-course-files))))
             (lines (with-temp-buffer
                      (let ((coding-system-for-read 'utf-8))
                        (insert-file-contents (expand-file-name cf eib-course)))
                      (split-string (string-trim-right (buffer-string) "\n+") "\n")))
             (start (cl-position "* Exercises" lines :test #'equal)))
        (append (list "* Checked exercises"
                      (format "These come from the short course, [[file:../elisp-intro-exercise/%s][%s]];" cf cf)
                      "section numbers in them refer to it.  Passing one here counts there too.")
                (nthcdr (1+ start) lines))))))

(defun eib-convert-file (book file nds)
  (let* ((ctx (make-tol-ctx :book book :file file))
         (first (car nds)))
    (append
     (list (concat "#+TITLE: " (eib-chapter-title first file ctx)) "#+STARTUP: content" eib-setup ""
           (format "Part of /%s/; see [[file:index.org][index.org]] for the copyright and licence." eib-title)
           (format "In Info: [[info:eintr#%s][%s]]." (tol-node-name first) (tol-node-name first)) "")
     (tol-node-sections ctx nds)
     (let ((ex (eib-exercises-for file)))
       (when ex (cons "" ex)))
     (tol-footnote-section ctx))))

(defun eib-index-file (book files titles copying about)
  (let ((ctx (make-tol-ctx :book book :file "index.org")))
    (prog1
        (append
         (list (concat "#+TITLE: " eib-title) "#+STARTUP: showall" eib-setup ""
               "/An Introduction to Programming in Emacs Lisp/, by Robert J. Chassell,"
               "as an Org document: the whole text of the book, with its examples"
               "as source blocks you can run, and checked exercises at the end of"
               "each chapter.  The original is in Info: [[info:eintr#Top][Emacs Lisp Intro]]." ""
               "* How to use this edition"
               "- =C-c C-c= in a source block runs it; =C-x C-e= after an expression"
               "  evaluates just that expression, the way the book describes.  Not"
               "  every block is meant to run on its own: some are fragments of a"
               "  larger function, shown for reading."
               "- Each chapter ends with /Checked exercises/, shared with the short"
               "  course in [[file:../elisp-intro-exercise/index.org][elisp-intro-exercise/]]: write your code in the =ex-N.M="
               "  block, then run the check block under it.  Answers are in the"
               "  folded =Answers= heading.  Progress is shared between the two."
               "- This folder is generated from the book's Texinfo source by"
               "  =build/build-elisp-intro-book.el= (or =.py=).  Edits here are lost"
               "  when it is rebuilt; =git checkout elisp-intro-book= undoes them." ""
               "* Contents")
         (mapcar (lambda (f) (format "- [[file:%s][%s]]" f (gethash f titles))) files)
         (list "" "* Progress" "#+begin_src emacs-lisp" "(ei-progress)" "#+end_src" ""
               "* Copyright and licence")
         (tol-run-body ctx copying)
         (list ""
               "This edition is a /Modified Version/ of the book, as the GNU Free"
               "Documentation License defines it, published under the same license"
               "(version 1.3 or any later version; see [[file:gfdl.org][gfdl.org]]).  Copyright © 2026"
               "the emacs-exercise project, for the modifications: the conversion to"
               "Org and the checked exercises, which are part of this Modified"
               "Version.  It has no Invariant Sections; the Front-Cover Text is"
               "“A GNU Manual” and the Back-Cover Text is as in (a) above.  The"
               "original is distributed with GNU Emacs and at"
               "[[https://www.gnu.org/software/emacs/manual/eintr.html]]." ""
               "* History"
               (format "- 2026: /%s/, published by the emacs-exercise" eib-title)
               "  project.  Converted to Org from the Texinfo source of the GNU Emacs"
               "  31.0.50 development tree (commit 4047072c7d8); examples made into"
               "  runnable source blocks; checked exercises added at the end of each"
               "  chapter.  Author of the original: Robert J. Chassell." ""
               "* About the Author")
         (tol-run-body ctx about))
      (when (tol-ctx-footnotes ctx) (tol-die "footnote in index material")))))

(defun eib-build (outdir)
  (let ((flags (make-hash-table :test 'equal))
        (out (list nil)) (copying (list nil))
        (state (list (list :stack nil :copying nil))))
    (tol-preprocess "emacs-lisp-intro.texi" flags out copying state)
    (let* ((nodes (tol-split-nodes (nreverse (car out))))
           (copying (nreverse (car copying))))
      (dolist (nd nodes)
        (when (tol-node-name nd)
          (setf (tol-node-name nd) (tol-expand-value (tol-node-name nd) flags))))
      (let* ((files (eib-assign-files nodes))
             (book (list :flags flags :nodes (make-hash-table :test 'equal)
                         :anchors (make-hash-table :test 'equal)
                         :def-ids (make-hash-table :test 'equal)))
             (titles (make-hash-table :test 'equal)))
        (tol-anchors-and-nodes book nodes)
        (puthash "Index" (cons "index.org" nil) (plist-get book :nodes))
        (make-directory outdir t)
        (dolist (f files)
          (let* ((nds (cl-remove-if-not (lambda (nd) (equal (tol-node-file nd) f)) nodes))
                 (lines (eib-convert-file book f nds)))
            (puthash f (substring (car lines) (length "#+TITLE: ")) titles)
            (tol-write-file (expand-file-name f outdir) lines)))
        (let ((about (tol-node-body (cl-find "About the Author" nodes :key #'tol-node-name :test #'equal))))
          (tol-write-file (expand-file-name "index.org" outdir)
                          (eib-index-file book files titles copying about)))))))

(when noninteractive
  (eib-build (if command-line-args-left
                 (expand-file-name (car command-line-args-left))
               (expand-file-name "elisp-intro-book" eib-root)))
  (setq command-line-args-left nil))

;;; build-elisp-intro-book.el ends here
