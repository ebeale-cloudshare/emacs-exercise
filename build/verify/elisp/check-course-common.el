;;; check-course-common.el --- verify the EIEIO or the ERT course  -*- lexical-binding: t -*-

;; Loaded by check-eieio-course.el and check-ert-course.el, which set
;; `cc-course' (the course name), `cc-book' (its book folder) and
;; `cc-info' (its manual's Info name, which is also its .texi name).
;; VERIFY_FILE is a scratch copy of the course folder; course-lib/, the
;; book and any other folder its ../ links name are copied next to it,
;; so links and the library load resolve as they do in the project.  Runs under emacs -Q.  For each
;; chapter file NN-*.org:
;;
;; - it loads the course the way the chapter does, through the
;;   :course-setup header argument in its #+PROPERTY line;
;; - every link resolves: file: links (into the book too), and info:
;;   links, the course's own manual against its vendored source;
;; - org-lint finds nothing;
;; - every example block runs without error; blocks named error-* must
;;   signal one, and blocks named manual-* are skipped (things to try
;;   by hand);
;; - every exercise ex-ID has a check block (course-check COURSE "ID")
;;   after it, a check defined in checks/NN.el, and an answer-ID block
;;   in the Answers section;
;; - the exercise's starting code FAILS its check, and the answer,
;;   copied into the exercise block, PASSES it.
;;
;; Then index.org: it links to every chapter, and its progress block
;; lists every exercise.  And progress is remembered and forgotten.

(load (expand-file-name "check-book-lib.el" (file-name-directory load-file-name)) nil t)
(require 'org)
(require 'ob-core)

(defvar cc-course) (defvar cc-book) (defvar cc-info)

(setq org-confirm-babel-evaluate nil
      make-backup-files nil
      debug-on-error nil)

(defvar dir (file-name-as-directory verify-file))
(defvar project (expand-file-name "../../../" (file-name-directory load-file-name)))

;; The library, the book and any other folder the course links to
;; (../NAME/...), next to the copy.
(dolist (d (delete-dups
            (append (list "course-lib" cc-book)
                    (let (names)
                      (dolist (f (directory-files dir t "\\.org\\'") names)
                        (with-temp-buffer
                          (insert-file-contents f)
                          (while (re-search-forward "\\[\\[file:\\.\\./\\([^]/]+\\)/" nil t)
                            (push (match-string 1) names))))))))
  (unless (file-directory-p (expand-file-name (concat "../" d) dir))
    (copy-directory (expand-file-name d project) (expand-file-name (concat "../" d "/") dir) nil t t)))

(defconst cc-feature (intern (concat cc-course "-course")))
(defconst cc-property
  (format "#+PROPERTY: header-args:emacs-lisp :course-setup (require '%s-course (expand-file-name \"%s-course.el\"))"
          cc-course cc-course))

(defconst cc-src-nodes
  (with-temp-buffer
    (insert-file-contents (expand-file-name (format "build/%s/%s.texi" cc-book cc-info) project))
    (let (nodes)
      (while (re-search-forward "^@node +\\([^,\n]+\\)" nil t)
        (push (replace-regexp-in-string "@[a-z]+{\\([^{}]*\\)}" "\\1" (string-trim (match-string 1)))
              nodes))
      nodes))
  "The nodes of the course's manual, from its vendored source.")

(defun chapter-files ()
  (directory-files dir nil "\\`[0-9][0-9]-.*\\.org\\'"))

(defun block-name ()
  (org-element-property :name (org-element-at-point)))

(defun all-blocks ()
  "List of (NAME BEGIN BODY) for every src block in the buffer."
  (let (blocks)
    (org-babel-map-src-blocks nil
      (push (list (save-excursion (goto-char beg-block) (block-name))
                  beg-block (substring-no-properties body))
            blocks))
    (nreverse blocks)))

(defun in-answers-p (pos)
  (save-excursion
    (goto-char pos)
    (let ((h (ignore-errors (org-back-to-heading t) (org-get-heading t t t t))))
      (equal h "Answers"))))

(defun run-block-at (pos)
  "Execute the src block at POS.  Return (ok VALUE) or (error ERR)."
  (save-excursion
    (goto-char pos)
    (condition-case err
        (list 'ok (org-babel-execute-src-block nil nil '((:results . "silent"))))
      (error (list 'error err)))))

(defun set-block-body (name body)
  "Replace the body of the src block named NAME with BODY."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t))
      (re-search-forward (format "^[ \t]*#\\+name:[ \t]*%s[ \t]*$" (regexp-quote name))))
    (forward-line 1)
    (let* ((el (org-element-at-point))
           (beg (save-excursion (goto-char (org-element-property :begin el))
                                (re-search-forward "^[ \t]*#\\+begin_src.*\n")
                                (point)))
           (end (save-excursion (goto-char (org-element-property :end el))
                                (re-search-backward "^[ \t]*#\\+end_src")
                                (point))))
      (delete-region beg end)
      (goto-char beg)
      (insert body (if (string-suffix-p "\n" body) "" "\n")))))

(defun check-block-p (body)
  (string-match-p (format "\\`(course-check %S \"" cc-course) (string-trim body)))

(defun verify-exercises (label chapter)
  "Check every exercise in the buffer; CHAPTER is its number.  Return the IDs."
  (let ((ids (delq nil (mapcar (lambda (b) (let ((n (car b)))
                                             (and n (string-match "\\`ex-\\(.+\\)\\'" n) (match-string 1 n))))
                               (all-blocks))))
        (checks (seq-filter (lambda (id) (= (course-chapter-of id) chapter))
                            (course--get cc-course :ids))))
    (verify (format "%s: has exercises" label) (and ids t) t)
    (verify (format "%s: exercises and checks/%02d.el match" label chapter)
            (sort (copy-sequence ids) #'string<) (sort (copy-sequence checks) #'string<))
    (dolist (id ids)
      (let* ((blocks (all-blocks))
             (ex (seq-find (lambda (b) (equal (car b) (concat "ex-" id))) blocks))
             (answer (seq-find (lambda (b) (equal (car b) (concat "answer-" id))) blocks))
             (check-block (seq-find (lambda (b) (and (> (cadr b) (cadr ex)) (check-block-p (nth 2 b))))
                                    blocks))
             (call (format "(course-check %S %S)" cc-course id)))
        (verify (format "%s: ex-%s is followed by its check block" label id)
                (and check-block (string-trim (nth 2 check-block))) call)
        (verify (format "%s: answer-%s exists, under Answers" label id)
                (and answer (in-answers-p (cadr answer))) t)
        (when (and answer check-block (equal (string-trim (nth 2 check-block)) call))
          (let ((start (run-block-at (cadr check-block))))
            (verify (format "%s: %s fails as given" label id)
                    (and (eq (car start) 'ok) (stringp (cadr start))
                         (string-prefix-p (format "FAIL %s:" id) (cadr start)))
                    t))
          (let ((original (nth 2 ex)))
            (set-block-body (concat "ex-" id) (nth 2 answer))
            (let ((r (run-block-at (cadr (seq-find (lambda (b) (equal (string-trim (nth 2 b)) call))
                                                   (all-blocks))))))
              (verify (format "%s: %s passes with the answer" label id)
                      (if (eq (car r) 'ok) (cadr r) (error-message-string (cadr r)))
                      (format "PASS %s: %s" id
                              (ert-test-documentation (gethash id (course--get cc-course :checks))))))
            (set-block-body (concat "ex-" id) original)))))
    ids))

(defvar seen-ids nil)

(dolist (file (chapter-files))
  (let* ((nn (substring file 0 2))
         (chapter (string-to-number nn))
         (label file))
    (find-file (expand-file-name file dir))
    (verify-safely (format "%s: loads" label)
      (verify (format "%s: the #+PROPERTY line sets up :course-setup" label)
              (and (string-search cc-property (buffer-string)) t) t)
      (goto-char (point-min))
      (org-babel-next-src-block)
      ;; Computing a block's header arguments evaluates :course-setup.
      (org-babel-get-src-block-info)
      (verify (format "%s: running a block loads the course" label) (featurep cc-feature) t)
      (setq course-save-progress nil)
      (verify (format "%s: checks/%s.el exists and loads" label nn)
              (and (file-exists-p (expand-file-name (format "checks/%s.el" nn) dir))
                   (cdr (assoc (format "%s.el" nn)
                               (mapcar #'cdr (seq-filter (lambda (e) (equal (car e) cc-course))
                                                         course--load-errors)))))
              nil))
    (let ((text (buffer-string))
          (bad-examples nil))
      (verify (format "%s: the Answers heading is tagged :noexport:" label)
              (and (string-match-p "^\\* Answers +:noexport:$" text) t) t)
      ;; Examples.
      (pcase-dolist (`(,name ,beg ,body) (all-blocks))
        (cond
         ((and name (string-match-p "\\`\\(ex\\|answer\\|manual\\)-" name)))
         ((check-block-p body))
         ((in-answers-p beg))
         ((and name (string-prefix-p "error-" name))
          (when (eq (car (run-block-at beg)) 'ok)
            (push (format "%s should signal an error but didn't" name) bad-examples)))
         (t (let ((r (run-block-at beg)))
              (when (eq (car r) 'error)
                (push (format "block at line %d (%s): %s"
                              (line-number-at-pos beg) (or name "unnamed")
                              (error-message-string (cadr r)))
                      bad-examples))))))
      (verify (format "%s: every example block runs as expected" label) (nreverse bad-examples) nil)
      (setq seen-ids (append (verify-exercises label chapter) seen-ids)))
    (set-buffer-modified-p nil)
    (kill-buffer)))

;; Links and lint, every file.
(let ((files (cons "index.org" (chapter-files))))
  (verify "every link resolves, info: links included"
          (book-broken-links dir files
                             (lambda (manual node)
                               (if (equal manual cc-info) (and (member node cc-src-nodes) t) 'installed)))
          nil)
  (verify "org-lint finds nothing" (book-lint dir files) nil))

(verify-safely "index.org"
  (find-file (expand-file-name "index.org" dir))
  (let ((text (buffer-string)))
    (verify "index.org links every chapter"
            (seq-remove (lambda (f) (string-search (concat "[[file:" f) text)) (chapter-files))
            nil)
    (verify "every exercise has been seen in a chapter"
            (seq-remove (lambda (id) (member id seen-ids)) (course--get cc-course :ids)) nil)
    (goto-char (point-min))
    (re-search-forward (format "^(course-progress %S)" cc-course))
    (let ((table (org-babel-execute-src-block)))
      (verify "the progress table lists every exercise"
              (length (cddr table)) (length (course--get cc-course :ids)))))
  (set-buffer-modified-p nil))

(verify-safely "progress is remembered"
  (let ((course-save-progress t)
        (file (car (chapter-files))))
    (course-forget-progress cc-course)
    (find-file (expand-file-name file dir))
    (let* ((id (car (seq-filter (lambda (i) (= (course-chapter-of i) (string-to-number (substring file 0 2))))
                                (course--get cc-course :ids))))
           (answer (save-excursion
                     (goto-char (point-min))
                     (re-search-forward (format "^#\\+NAME: answer-%s$" (regexp-quote id)))
                     (forward-line 1)
                     (nth 1 (org-babel-get-src-block-info t)))))
      (set-block-body (concat "ex-" id) answer)
      (course-check cc-course id)
      (verify "the passed exercise is in the progress file" (course--load-progress cc-course) (list id))
      (course-forget-progress cc-course)
      (verify "course-forget-progress empties it" (course--load-progress cc-course) nil))
    (set-buffer-modified-p nil)))

(verify-finish (concat cc-course "-course"))

;;; check-course-common.el ends here
