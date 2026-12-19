;;; check-elisp-intro-book.el --- verify the Org edition of the Emacs Lisp Intro  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of elisp-intro-book/.  Runs under
;; emacs -Q.  The book's checks need elisp-intro-exercise/ next to it,
;; so a copy is made from the project if the scratch folder lacks one.
;;
;; - every file of the edition is there, and every node of the Texinfo
;;   source became a file or a heading with a CUSTOM_ID;
;; - every file: link (with ::#id or ::target) and #id link resolves;
;; - every info: link names a real node of that manual (when the
;;   manual is installed: the texinfo manual may not be);
;; - every emacs-lisp block reads as Lisp, and no Texinfo command is
;;   left in the book's own text;
;; - every chapter with exercises has the course's exercises, which
;;   fail as given and pass with their answers;
;; - the GNU FDL notices, the History section and gfdl.org are present.
;;
;; Whether the folder is what the converters produce is checked by the
;; book-build step of run.el / run_all.py, not here.

(load (expand-file-name "check-ei-lib.el" (file-name-directory load-file-name)) nil t)

(defvar dir (file-name-as-directory verify-file))
(defvar project (expand-file-name "../../../" (file-name-directory load-file-name)))

(let ((course (expand-file-name "../elisp-intro-exercise" dir)))
  (unless (file-directory-p course)
    (copy-directory (expand-file-name "elisp-intro-exercise" project) course nil t t)))

(defconst book-files
  '("00-preface.org" "01-list-processing.org" "02-practicing-evaluation.org"
    "03-writing-defuns.org" "04-buffer-walk-through.org" "05-more-complex.org"
    "06-narrowing-widening.org" "07-car-cdr-cons.org" "08-cutting-storing-text.org"
    "09-list-implementation.org" "10-yanking.org" "11-loops-recursion.org"
    "12-regexp-search.org" "13-counting-words.org" "14-words-in-defun.org"
    "15-readying-a-graph.org" "16-emacs-initialization.org" "17-debugging.org"
    "18-conclusion.org" "a-the-the.org" "b-kill-ring.org" "c-full-graph.org"
    "d-free-software.org" "gfdl.org" "index.org"))

(defun course-chapter (file)
  "The short-course chapter whose exercises FILE carries, or nil."
  (cond ((member file '("a-the-the.org")) 18)
        ((member file '("c-full-graph.org")) 19)
        ((string-match "\\`\\([0-9][0-9]\\)-" file)
         (let ((n (string-to-number (match-string 1 file))))
           (and (<= 1 n 17) n)))))

(defun file-text (f)
  (with-temp-buffer (insert-file-contents (expand-file-name f dir)) (buffer-string)))

(defun book-part (text)
  "TEXT up to the copied exercises (the book's own words)."
  (let ((k (string-search "\n* Checked exercises\n" text)))
    (if k (substring text 0 k) text)))

(defun custom-ids (text)
  (let ((start 0) ids)
    (while (string-match "^:CUSTOM_ID: \\(.+\\)$" text start)
      (push (match-string 1 text) ids)
      (setq start (match-end 0)))
    ids))

(defun info-exists-p (manual node)
  (with-temp-buffer
    (Info-mode)
    (condition-case nil (progn (Info-find-node manual node t) t) (error nil))))

(verify "every file of the edition exists"
        (seq-remove (lambda (f) (file-exists-p (expand-file-name f dir))) book-files) nil)
(verify "and nothing else"
        (seq-remove (lambda (f) (member f book-files)) (directory-files dir nil "\\.org\\'")) nil)

;; Nodes.  Each chapter-level node is a file (its title node, plus Top,
;; Index and About the Author, which live in index.org); every other
;; node is a heading with a CUSTOM_ID.
(let* ((texi (with-temp-buffer
               (insert-file-contents (expand-file-name "build/elisp-intro-book/emacs-lisp-intro.texi" project))
               (buffer-string)))
       (nodes (let ((start 0) (n 0))
                (while (string-match "^@node " texi start) (setq n (1+ n) start (match-end 0)))
                n))
       (ids (apply #'append (mapcar (lambda (f) (custom-ids (file-text f))) book-files)))
       (titled (seq-count (lambda (f) (string-match-p "^In Info: \\[\\[info:eintr#" (file-text f))) book-files)))
  (verify "every node of the source is a file or a heading" (+ (length ids) titled 3) nodes)
  (verify "CUSTOM_IDs are unique" (- (length ids) (length (delete-dups (copy-sequence ids)))) 0))

;; Links.
(let (broken)
  (dolist (f book-files)
    (let ((text (file-text f)) (start 0))
      (while (string-match "\\[\\[\\([^]]+\\)\\]" text start)
        (let ((target (match-string 1 text)))
          (setq start (match-end 0))
          (cond
           ((string-match "\\`file:\\([^:]+\\)\\(?:::\\(#?\\)\\(.+\\)\\)?\\'" target)
            (let* ((file (match-string 1 target)) (hash (match-string 2 target))
                   (anchor (match-string 3 target))
                   (path (expand-file-name file dir)))
              (cond ((not (file-exists-p path)) (push (format "%s: %s" f target) broken))
                    ((null anchor))
                    ((equal hash "#")
                     (unless (member anchor (custom-ids (with-temp-buffer (insert-file-contents path) (buffer-string))))
                       (push (format "%s: %s" f target) broken)))
                    (t (unless (string-search (format "<<%s>>" anchor)
                                              (with-temp-buffer (insert-file-contents path) (buffer-string)))
                         (push (format "%s: %s" f target) broken))))))
           ((string-prefix-p "#" target)
            (unless (member (substring target 1) (custom-ids text))
              (push (format "%s: %s" f target) broken)))
           ((string-match "\\`info:\\([^#]+\\)#\\(.+\\)\\'" target)
            ;; Only manuals installed here can be checked (texinfo may not be).
            (let ((manual (match-string 1 target)) (node (match-string 2 target)))
              (when (and (info-exists-p manual "Top") (not (info-exists-p manual node)))
                (push (format "%s: %s" f target) broken))))
           ((string-match-p "\\`\\(https?\\|mailto\\):" target))
           ((string-match-p "\\`fn:" target))
           (t (unless (string-search (format "<<%s>>" target) text)
                (push (format "%s: %s" f target) broken))))))))
  (verify "every link resolves" (nreverse broken) nil))

;; Code blocks and leftovers.
(let (unreadable leftovers)
  (dolist (f book-files)
    (with-temp-buffer
      (insert-file-contents (expand-file-name f dir))
      (org-mode)
      (org-babel-map-src-blocks nil
        (when (equal lang "emacs-lisp")
          (let ((b (substring-no-properties body)))
            (condition-case nil
                (with-temp-buffer
                  (set-syntax-table emacs-lisp-mode-syntax-table)
                  (insert b "\n")
                  (goto-char (point-min))
                  (while (progn (forward-comment (buffer-size)) (not (eobp)))
                    (read (current-buffer))))
              (error (push (format "%s:%d" f (line-number-at-pos beg-block)) unreadable))))))
      (let ((text (book-part (buffer-string))) (start 0))
        (while (string-match "@[a-zA-Z]+{\\|^@[a-z]+\\b" text start)
          (push (format "%s: %s" f (match-string 0 text)) leftovers)
          (setq start (match-end 0))))))
  (verify "every emacs-lisp block reads as Lisp" (nreverse unreadable) nil)
  (verify "no Texinfo command is left in the book's text" (nreverse leftovers) nil))

;; Exercises, shared with the course.
(let ((seen nil))
  (dolist (f book-files)
    (let ((chapter (course-chapter f)))
      (find-file (expand-file-name f dir))
      (verify-safely (format "%s: exercises" f)
        (verify (format "%s: the #+PROPERTY line points at the course's library" f)
                (and (string-search "#+PROPERTY: header-args:emacs-lisp :ei-setup (require 'elisp-intro (expand-file-name \"../elisp-intro-exercise/elisp-intro.el\"))"
                                    (buffer-string))
                     t)
                t)
        (verify (format "%s: has checked exercises exactly when the course chapter does" f)
                (and (string-search "\n* Checked exercises\n" (buffer-string)) t)
                (and chapter t))
        (when chapter
          (load-library-here f)
          (setq seen (append (verify-exercises f chapter) seen))))
      (set-buffer-modified-p nil)
      (kill-buffer)))
  (verify "every course exercise is in the book"
          (seq-remove (lambda (id) (member id seen)) ei--ids) nil))

;; Licence.
(let ((index (file-text "index.org")) (gfdl (file-text "gfdl.org")))
  (dolist (s '("Modified Version" "Robert J. Chassell" "A GNU Manual"
               "Permission is granted to copy, distribute and/or modify this document"
               "Copyright © 1990–1995" "\n* History\n" "[[file:gfdl.org]"))
    (verify (format "index.org has %S" (string-trim s)) (and (string-search s index) t) t))
  (dolist (s '("Version 1.3, 3 November 2008" "0. PREAMBLE" "ADDENDUM: How to use this License"))
    (verify (format "gfdl.org has %S" s) (and (string-search s gfdl) t) t)))

(verify-finish "elisp-intro-book")
