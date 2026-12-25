;;; check-misc-manual-book.el --- verify an Org edition of a small Emacs manual  -*- lexical-binding: t -*-

;; Loaded by check-eieio-book.el and check-ert-book.el, which set
;; `mmb-book', `mmb-info', `mmb-texi', `mmb-author' and `mmb-defs'.
;; VERIFY_FILE is a scratch copy of the book.  Runs under emacs -Q.
;;
;; - there is one file per chapter and appendix of the source, plus
;;   index.org;
;; - every node of the Texinfo source is a file or a heading, each with
;;   its link to the same node in Info;
;; - every definition of the source (@defun, @defmethod, ... and their
;;   x forms) is in the book, as a :def: heading with a unique CUSTOM_ID
;;   or as a signature line, all within imenu's reach (a .dir-locals.el
;;   sets org-imenu-depth when a definition is deeper than level 2);
;; - every link resolves, across files too, and org-lint finds nothing;
;; - every emacs-lisp block reads as Lisp, and no Texinfo command is
;;   left outside the example blocks;
;; - the GNU FDL notices and the History are there.
;;
;; Whether the folder is what the converters produce is checked by the
;; BOOK-build step of run.el / run_all.py, not here.

(load (expand-file-name "check-book-lib.el" (file-name-directory load-file-name)) nil t)

(defvar mmb-book) (defvar mmb-info) (defvar mmb-texi) (defvar mmb-author) (defvar mmb-defs)

(defvar dir (file-name-as-directory verify-file))
(defvar project (expand-file-name "../../../" (file-name-directory load-file-name)))
(defvar src (expand-file-name (concat "build/" mmb-book "/") project))

(defun src-text ()
  "The source as Info sees it, near enough: without @ignore, @iftex and @tex text."
  (with-temp-buffer
    (insert-file-contents (expand-file-name mmb-texi src))
    (dolist (env '("ignore" "iftex" "tex"))
      (goto-char (point-min))
      (while (re-search-forward (format "^@%s\\b" env) nil t)
        (let ((beg (match-beginning 0)))
          (re-search-forward (format "^@end %s\\b.*\n?" env))
          (delete-region beg (point)))))
    (buffer-string)))

(defun matches (regexp text &optional group)
  (let ((start 0) found)
    (while (string-match regexp text start)
      (push (match-string (or group 0) text) found)
      (setq start (match-end 0)))
    (nreverse found)))

(defconst book-files (directory-files dir nil "\\.org\\'"))
(defconst source (src-text))

;; Files.
(verify "one file per chapter and appendix, plus index.org"
        (length book-files) (1+ (length (matches "^@\\(chapter\\|appendix\\) " source))))
(verify "chapter files are numbered, appendix files lettered"
        (seq-remove (lambda (f) (string-match-p "\\`\\([0-9][0-9]\\|[a-z]\\)-[a-z0-9-]+\\.org\\'\\|\\`index\\.org\\'" f))
                    book-files)
        nil)

;; Nodes.  Info names a node without its markup: @code{should} is should.
(defconst src-nodes
  (mapcar (lambda (n) (replace-regexp-in-string "@[a-z]+{\\([^{}]*\\)}" "\\1" (string-trim n)))
          (matches "^@node \\([^,\n]+\\)" source 1)))

(let* ((nodes (seq-remove (lambda (n) (or (equal n "Top") (string-suffix-p "Index" n))) src-nodes))
       (linked (apply #'append
                      (mapcar (lambda (f) (matches (format "^In Info: \\[\\[info:%s#\\([^]]+\\)\\]" mmb-info)
                                                   (book-text dir f) 1))
                              book-files))))
  (verify "every node of the source has its file or heading, linked to Info"
          (seq-difference nodes linked) nil)
  (verify "and no node is there twice"
          (- (length linked) (length (delete-dups (copy-sequence linked)))) 0))

;; Definitions.
(let* ((defre "^@def\\(un\\|var\\|opt\\|mac\\|spec\\|fn\\|vr\\|tp\\|typefn\\|typefun\\|method\\)\\(x?\\) +\\(.*\\)$")
       (src-defs nil)
       (text (mapconcat (lambda (f) (book-text dir f)) book-files "\n"))
       (heads (matches "^\\*+ .* :def:$" text))
       (ids (matches "^:CUSTOM_ID: \\(def-.*\\)$" text 1))
       (start 0))
  (while (string-match defre source start)
    (let* ((kind (match-string 1 source)) (rest (match-string 3 source)) (end (match-end 0))
           ;; Drop the category (deffn, defvr, deftp, deftypefn), the
           ;; type, and a method's class.
           (words (split-string (replace-regexp-in-string "{[^}]*}" "X" rest) " +" t)))
      (setq start end)
      (when (member kind '("fn" "vr" "tp" "typefn" "method")) (setq words (cdr words)))
      (when (member kind '("typefn" "typefun")) (setq words (cdr words)))
      (push (replace-regexp-in-string "@\\(.\\)" "\\1" (car words)) src-defs)))
  (verify (format "there are %d definitions in the source" mmb-defs) (length src-defs) mmb-defs)
  (verify "every definition heading has a CUSTOM_ID" (length ids) (length heads))
  (verify "definition CUSTOM_IDs are unique" (- (length ids) (length (delete-dups (copy-sequence ids)))) 0)
  (let* ((deepest (apply #'max 0 (mapcar (lambda (h) (- (length h) (length (string-trim-left h "\\*+")))) heads)))
         (locals (expand-file-name ".dir-locals.el" dir))
         (depth (if (file-exists-p locals)
                    (with-temp-buffer (insert-file-contents locals)
                                      (alist-get 'org-imenu-depth (cdar (read (current-buffer)))))
                  2)))
    (verify "imenu reaches every definition (.dir-locals.el when deeper than 2)"
            (list deepest depth) (list deepest (max 2 deepest))))
  (verify "every definition of the source is in the book"
          (seq-remove (lambda (name)
                        (or (string-search (concat "=" name "=") text)
                            (string-search (concat "~" name "~") text)))
                      (delete-dups src-defs))
          nil))

;; Links, lint, code, leftovers.  info: links to this manual name nodes
;; of this source, which may be newer than the installed manual.
(verify "every link resolves"
        (book-broken-links dir book-files
                           (lambda (manual node)
                             (if (equal manual mmb-info) (and (member node src-nodes) t) 'installed)))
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
      (gfdl (book-text dir (seq-find (lambda (f) (string-match-p "-gnu-free-documentation-license\\.org\\'" f)) book-files))))
  (dolist (s (list "Modified Version" mmb-author "A GNU Manual" "no Invariant Sections"
                   "Permission is granted to copy, distribute and/or modify this document"
                   "Free Software Foundation" "\n* History\n" "the emacs-exercise project"))
    (verify (format "index.org has %S" (string-trim s)) (and (string-search s index) t) t))
  (dolist (s '("Version 1.3, 3 November 2008" "0. PREAMBLE" "ADDENDUM: How to use this License"))
    (verify (format "the GFDL appendix has %S" s) (and (string-search s gfdl) t) t)))

(verify-finish mmb-book)
