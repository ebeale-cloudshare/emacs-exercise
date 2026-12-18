;;; check-magit-golf.el --- replay magit-golf.txt with your config  -*- lexical-binding: t -*-

;; For each hole: the repository the harness builds matches the START
;; shown, the TARGET differs from it, and the claimed count equals the
;; keys and the par.  Holes whose solution writes a commit message (c c,
;; c w) need with-editor, which batch Emacs can't serve: the terminal
;; test (pty_harness.py / verify-pty.el) plays every hole, those too.

(load (expand-file-name "config-env.el" (file-name-directory load-file-name)) nil t)

(unless (config-env-available-p)
  (verify-skip "magit-golf" (format "no %s or %s" config-env-file config-env-packages)))

(defconst editor-holes '("01" "03")
  "Holes whose solution opens a commit message buffer.")

(config-env-load)
(require 'magit)
(transient-mark-mode 1)
(find-file verify-file)
(goto-char (point-max))
(search-backward "END-OF-HARNESS")
(save-excursion (backward-sexp) (eval (read (current-buffer)) nil))

(defun count-keys (keys)
  (let ((case-fold-search nil) (n 0))
    (dolist (tok (split-string keys) n)
      (setq n (+ n (if (string-match-p "\\`\\(?:[CMS]-.+\\|RET\\|SPC\\|TAB\\|DEL\\|ESC\\|<.*>\\)\\'" tok)
                       1 (length tok)))))))

(let* ((text (with-temp-buffer (insert-file-contents verify-file) (buffer-string)))
       (case-fold-search nil)
       (holes (let ((start 0) l)
                (while (string-match "^==\\[ HOLE \\([0-9][0-9]\\): .*? \\]== +Par: +\\([0-9]+\\)" text start)
                  (push (cons (match-string 1 text) (string-to-number (match-string 2 text))) l)
                  (setq start (match-end 0)))
                (nreverse l)))
       (sols (let ((start 0) l)
               (while (string-match "^HOLE \\([0-9][0-9]\\) \\[\\([0-9]+\\)\\][ \t]+\\(.*\\)$" text start)
                 (push (list (match-string 1 text) (string-to-number (match-string 2 text))
                             (string-trim (match-string 3 text)))
                       l)
                 (setq start (match-end 0)))
               (nreverse l))))
  (verify "seven holes" (length holes) 7)
  (pcase-dolist (`(,n . ,par) holes)
    (let* ((sol (assoc n sols))
           (keys (nth 2 sol)))
      (setq extended-command-history nil
            minibuffer-history nil)
      (mgolf-hole (string-to-number n))
      (verify (format "hole %s: built repository = START" n)
              (mgolf--state mgolf-dir) (nth 3 mgolf-current))
      (verify (format "hole %s: TARGET differs from START" n)
              (equal (nth 3 mgolf-current) (nth 4 mgolf-current)) nil)
      (verify (format "hole %s: claimed count = keys = par" n)
              (list (nth 1 sol) (count-keys keys)) (list par par))
      (if (member n editor-holes)
          (princ (format "--  hole %s writes a commit message: checked in the terminal test\n" n))
        (let ((err (condition-case e (progn (execute-kbd-macro (kbd keys)) nil)
                     (error (format "%S" e)))))
          (verify (format "hole %s: %s" n keys)
                  (list (mgolf--state mgolf-dir) err) (list (nth 4 mgolf-current) nil)))))))

(verify-safely "the harness refuses a sandbox it didn't make"
  (delete-file (expand-file-name mgolf-marker mgolf-root))
  (verify "no marker: mgolf-hole refuses"
          (condition-case e (progn (mgolf-hole 1) nil) (user-error (car e)))
          'user-error))

(verify-finish "magit-golf")
