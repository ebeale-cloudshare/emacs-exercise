;;; check-elisp-manual-book.el --- verify the Org edition of the Emacs Lisp Reference Manual  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of elisp-manual-book/.  Runs under
;; emacs -Q.
;;
;; - there is one file per chapter and appendix of the source, plus
;;   index.org and the image;
;; - every node of the Texinfo source is a file or a heading, each with
;;   its link to the same node in Info;
;; - every definition of the source (@defun, @defvar, ... and their x
;;   forms) is in the book, as a :def: heading with a unique CUSTOM_ID
;;   or as a signature line;
;; - every link resolves, across files too, and org-lint finds nothing;
;; - every emacs-lisp block reads as Lisp, and no Texinfo command is
;;   left outside the example blocks;
;; - the GNU FDL notices, the Invariant Section and the History are there.
;;
;; Whether the folder is what the converters produce is checked by the
;; elisp-manual-build step of run.el / run_all.py, not here.

(load (expand-file-name "check-book-lib.el" (file-name-directory load-file-name)) nil t)

(defvar dir (file-name-as-directory verify-file))
(defvar project (expand-file-name "../../../" (file-name-directory load-file-name)))
(defvar src (expand-file-name "build/elisp-manual-book/" project))

(defun src-text (f)
  "Source file F as Info sees it, near enough: without @ignore, @iftex and @tex text."
  (with-temp-buffer
    (insert-file-contents (expand-file-name f src))
    (dolist (env '("ignore" "iftex" "tex"))
      (goto-char (point-min))
      (while (re-search-forward (format "^@%s\\b" env) nil t)
        (let ((beg (match-beginning 0)))
          (re-search-forward (format "^@end %s\\b.*\n?" env))
          (delete-region beg (point)))))
    (buffer-string)))

(defconst src-files
  (let (files)
    (cl-labels ((walk (f)
                  (unless (member f '("docstyle.texi" "emacsver.texi"))
                    (push f files)
                    (let ((text (with-temp-buffer
                                  (insert-file-contents (expand-file-name f src)) (buffer-string)))
                          (start 0))
                      (while (string-match "^@include \\([a-z-]+\\.texi\\)" text start)
                        (setq start (match-end 0))
                        (walk (match-string 1 text)))))))
      (walk "elisp.texi"))
    (nreverse files))
  "The source files that make up the manual.")

(defun matches (regexp text &optional group)
  (let ((start 0) found)
    (while (string-match regexp text start)
      (push (match-string (or group 0) text) found)
      (setq start (match-end 0)))
    (nreverse found)))

(defconst book-files (directory-files dir nil "\\.org\\'"))

;; Files.
(let* ((tops (apply #'append (mapcar (lambda (f) (matches "^@\\(chapter\\|appendix\\) " (src-text f) 1))
                                     src-files))))
  (verify "one file per chapter and appendix, plus index.org"
          (length book-files) (1+ (length tops)))
  (verify "chapter files are numbered, appendix files lettered"
          (seq-remove (lambda (f) (string-match-p "\\`\\([0-9][0-9]\\|[a-z]\\)-[a-z0-9-]+\\.org\\'\\|\\`index\\.org\\'" f))
                      book-files)
          nil)
  (verify ".dir-locals.el lets imenu reach every definition"
          (with-temp-buffer
            (insert-file-contents (expand-file-name ".dir-locals.el" dir))
            (read (current-buffer)))
          '((org-mode . ((org-imenu-depth . 4)))))
  (verify "the type hierarchy image is there"
          (file-exists-p (expand-file-name "elisp_type_hierarchy.jpg" dir)) t))

;; Nodes.
(defconst src-nodes
  (mapcar #'string-trim
          (apply #'append (mapcar (lambda (f) (matches "^@node \\([^,\n]+\\)" (src-text f) 1)) src-files))))

(let* ((nodes (seq-remove (lambda (n) (member n '("Top" "Index"))) src-nodes))
       (linked (apply #'append (mapcar (lambda (f) (matches "^In Info: \\[\\[info:elisp#\\([^]]+\\)\\]" (book-text dir f) 1))
                                       book-files))))
  (verify "every node of the source has its file or heading, linked to Info"
          (seq-difference nodes linked) nil)
  (verify "and no node is there twice"
          (- (length linked) (length (delete-dups (copy-sequence linked)))) 0))

;; Definitions.
(let* ((defre "^@def\\(un\\|var\\|opt\\|mac\\|spec\\|fn\\|vr\\|tp\\|typefn\\|typefun\\)\\(x?\\) +\\(.*\\)$")
       (src-defs nil)
       (text (mapconcat (lambda (f) (book-text dir f)) book-files "\n"))
       (heads (matches "^\\*+ .* :def:$" text))
       (ids (matches "^:CUSTOM_ID: \\(def-.*\\)$" text 1)))
  (dolist (f src-files)
    (let ((s (src-text f)) (start 0))
      (while (string-match defre s start)
        (let* ((kind (match-string 1 s)) (rest (match-string 3 s)) (end (match-end 0))
               ;; Drop the category (deffn, defvr, deftp, deftypefn) and the type.
               (words (split-string (replace-regexp-in-string "{[^}]*}" "X" rest) " +" t)))
          (setq start end)
          (when (member kind '("fn" "vr" "tp" "typefn")) (setq words (cdr words)))
          (when (member kind '("typefn" "typefun")) (setq words (cdr words)))
          (push (replace-regexp-in-string "@\\(.\\)" "\\1" (car words)) src-defs)))))
  (verify "there are thousands of definition headings" (> (length heads) 3000) t)
  (verify "every definition heading has a CUSTOM_ID" (length ids) (length heads))
  (verify "definition CUSTOM_IDs are unique" (- (length ids) (length (delete-dups (copy-sequence ids)))) 0)
  (verify "every definition of the source is in the book"
          (seq-remove (lambda (name)
                        (or (string-search (concat "=" name "=") text)
                            (string-search (concat "~" name "~") text)))
                      (delete-dups src-defs))
          nil))

;; Links, lint, code, leftovers.
;; info:elisp links name nodes of this source, which may be newer than
;; the installed manual.
(verify "every link resolves"
        (book-broken-links dir book-files
                           (lambda (manual node)
                             (if (equal manual "elisp") (and (member node src-nodes) t) 'installed)))
        nil)
(verify "org-lint finds nothing" (book-lint dir book-files) nil)
(verify "every emacs-lisp block reads as Lisp" (book-unreadable-lisp dir book-files) nil)
(let (leftovers)
  (dolist (f book-files)
    (let ((text (book-outside-blocks (book-text dir f))))
      (dolist (m (matches "@[a-zA-Z]+{\\|^[ \t]*@[a-z]+\\b" text))
        (push (format "%s: %s" f m) leftovers))))
  (verify "no Texinfo command is left outside the examples" (nreverse leftovers) nil))

;; Licence.
(let ((index (book-text dir "index.org"))
      (gfdl (book-text dir (seq-find (lambda (f) (string-match-p "-gnu-free-documentation-license\\.org\\'" f)) book-files)))
      (gpl (book-text dir (seq-find (lambda (f) (string-match-p "-gpl\\.org\\'" f)) book-files))))
  (dolist (s '("Modified Version" "Bil Lewis" "A GNU Manual" "Invariant Section"
               "Permission is granted to copy, distribute and/or modify this document"
               "Free Software Foundation" "\n* History\n" "the emacs-exercise project"))
    (verify (format "index.org has %S" (string-trim s)) (and (string-search s index) t) t))
  (dolist (s '("Version 1.3, 3 November 2008" "0. PREAMBLE" "ADDENDUM: How to use this License"))
    (verify (format "the GFDL appendix has %S" s) (and (string-search s gfdl) t) t))
  (dolist (s '("Version 3, 29 June 2007" "TERMS AND CONDITIONS" "How to Apply These Terms"))
    (verify (format "the GPL appendix has %S" s) (and (string-search s gpl) t) t)))

(verify-finish "elisp-manual-book")
