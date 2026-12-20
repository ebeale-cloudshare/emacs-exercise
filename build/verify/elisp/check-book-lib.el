;;; check-book-lib.el --- shared by check-elisp-manual-book.el and check-org-manual-book.el  -*- lexical-binding: t -*-

;; Helpers for checking a generated Org book folder with Org itself:
;; every link resolves (across files too), org-lint finds nothing in the
;; checkers that matter for a book, and every emacs-lisp block reads as
;; Lisp.  Loaded after check-lib.el.

(require 'org)
(require 'org-element)
(require 'org-lint)
(require 'info)

(setq make-backup-files nil
      debug-on-error nil
      org-startup-folded nil)

(defvar book-lint-checkers
  '(invalid-block unclosed-brackets-in-link-description incomplete-drawer
    extraneous-element-in-footnote-section unreferenced-footnote-definition
    undefined-footnote-reference duplicate-footnote-definition
    link-to-local-file invalid-fuzzy-link invalid-custom-id-link
    duplicate-target duplicate-custom-id misplaced-heading)
  "The org-lint checkers whose findings mean the book is broken.")

(defun book-text (dir f)
  (with-temp-buffer (insert-file-contents (expand-file-name f dir)) (buffer-string)))

(defvar book--targets (make-hash-table :test 'equal)
  "File name -> (CUSTOM-IDS HEADINGS TARGETS), from Org's own parse.")

(defun book-targets (dir f)
  "CUSTOM_IDs, heading titles and <<targets>> of F, as three lists."
  (or (gethash f book--targets)
      (puthash f
               (with-temp-buffer
                 (insert-file-contents (expand-file-name f dir))
                 (org-mode)
                 (let ((tree (org-element-parse-buffer)) ids heads targets)
                   (org-element-map tree 'headline
                     (lambda (h)
                       (push (org-element-property :raw-value h) heads)
                       (let ((id (org-element-property :CUSTOM_ID h))) (when id (push id ids)))))
                   (org-element-map tree 'target
                     (lambda (tg) (push (org-element-property :value tg) targets)))
                   (list ids heads targets)))
               book--targets)))

(defvar book--info-cache (make-hash-table :test 'equal))

(defun book-info-exists-p (manual node)
  "Whether NODE is in the Info MANUAL.  One Info buffer, answers cached."
  (let ((key (cons manual node)))
    (pcase (gethash key book--info-cache 'unknown)
      ('unknown
       (puthash key
                (with-current-buffer (get-buffer-create " *book-info*")
                  (unless (derived-mode-p 'Info-mode) (Info-mode))
                  (condition-case nil (progn (Info-find-node manual node t) t) (error nil)))
                book--info-cache))
      (v v))))

(defun book--resolves-p (dir f search)
  "Whether SEARCH (an Org search option: #id, *heading or text) finds something in F."
  (pcase-let ((`(,ids ,heads ,targets) (book-targets dir f)))
    (cond ((string-prefix-p "#" search) (member (substring search 1) ids))
          ((string-prefix-p "*" search) (member (substring search 1) heads))
          (t (or (member search targets) (member search heads))))))

(defun book-broken-links (dir files &optional info-manual-check)
  "Links in FILES (in DIR) whose target is missing, as \"file: link\" strings.
With INFO-MANUAL-CHECK, info: links to installed manuals are checked too;
if it is a function, it is called with MANUAL and NODE first, and its
answer stands unless it is the symbol `installed'."
  (let (broken)
    (dolist (f files)
      (with-temp-buffer
        (insert-file-contents (expand-file-name f dir))
        (org-mode)
        (org-element-map (org-element-parse-buffer) 'link
          (lambda (l)
            (let* ((type (org-element-property :type l))
                   (path (org-element-property :path l))
                   (search (org-element-property :search-option l))
                   (raw (org-element-property :raw-link l))
                   (ok (pcase type
                         ("file"
                          (let ((target (expand-file-name path dir)))
                            (and (file-exists-p target)
                                 (or (null search) (not (string-suffix-p ".org" path))
                                     (book--resolves-p dir (file-relative-name target dir) search)))))
                         ("custom-id" (book--resolves-p dir f (concat "#" path)))
                         ("fuzzy" (or (string-prefix-p "(" path)   ; coderefs: org-lint checks them
                                      (book--resolves-p dir f path)))
                         ("info"
                          (or (not info-manual-check)
                              (not (string-match "\\`\\([^#:]+\\)\\(?:#\\|::\\)\\(.+\\)\\'" path))
                              (let* ((manual (match-string 1 path)) (node (match-string 2 path))
                                     (own (if (functionp info-manual-check)
                                              (funcall info-manual-check manual node)
                                            'installed)))
                                (if (eq own 'installed)
                                    (or (not (book-info-exists-p manual "Top"))
                                        (book-info-exists-p manual node))
                                  own))))
                         (_ t))))
              (unless ok (push (format "%s: %s" f raw) broken)))))))
    (nreverse broken)))

(defun book-lint (dir files)
  "org-lint findings from `book-lint-checkers' in FILES, as strings."
  (let (found)
    (dolist (f files)
      (with-current-buffer (find-file-noselect (expand-file-name f dir))
        (dolist (r (org-lint (mapcar (lambda (name) (seq-find (lambda (c) (eq (org-lint-checker-name c) name))
                                                              org-lint--checkers))
                                     book-lint-checkers)))
          (let ((v (cadr r)))
            (push (format "%s:%s: %s" f (aref v 0) (aref v 2)) found)))
        (kill-buffer)))
    (nreverse found)))

(defun book-unreadable-lisp (dir files)
  "emacs-lisp blocks in FILES that do not read as Lisp, as file:line strings."
  (let (bad)
    (dolist (f files)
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
                (error (push (format "%s:%d" f (line-number-at-pos beg-block)) bad))))))))
    (nreverse bad)))

(defun book-outside-blocks (text)
  "TEXT with the lines of example, src and export blocks blanked."
  (let ((inside nil))
    (mapconcat (lambda (line)
                 (cond ((and (not inside) (string-match-p "\\`[ \t]*#\\+begin_\\(example\\|src\\|export\\)" line))
                        (setq inside t) "")
                       ((and inside (string-match-p "\\`[ \t]*#\\+end_\\(example\\|src\\|export\\)" line))
                        (setq inside nil) "")
                       (inside "")
                       (t line)))
               (split-string text "\n") "\n")))

(provide 'check-book-lib)

;;; check-book-lib.el ends here
