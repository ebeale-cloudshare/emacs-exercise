;;; check-config-golf.el --- replay every hole of config-golf.txt  -*- lexical-binding: t -*-

;; Runs with your config loaded (see config-env.el).  For each hole:
;; start it with the harness, replay the spoiler solution, and require
;; the TARGET text and a key count equal to the spoiler's count and the
;; par.  Also checks the kill ring swap and C-c C-x from another buffer.
;;
;; Batch replay can't stand in for a terminal everywhere: query-replace
;; asks nothing in batch.  pty_harness.py / verify-pty.el play the holes
;; that a terminal can send in a real `emacs -nw'.

(load (expand-file-name "config-env.el" (file-name-directory load-file-name)) nil t)

(unless (config-env-available-p)
  (verify-skip "config-golf" (format "no %s or %s" config-env-file config-env-packages)))

(config-env-load)
(transient-mark-mode 1)
(find-file verify-file)
(goto-char (point-max))
(search-backward "END-OF-HARNESS")
(save-excursion (backward-sexp) (eval (read (current-buffer)) nil))

(defun count-keys (keys)
  (let ((case-fold-search nil) (n 0))
    (dolist (tok (split-string keys) n)
      (setq n (+ n (if (string-match-p "\\`\\(?:[CMS]-.+\\|RET\\|SPC\\|TAB\\|DEL\\|ESC\\|F[0-9]+\\|<.*>\\)\\'" tok)
                       1 (length tok)))))))

(defun file-text () (with-temp-buffer (insert-file-contents verify-file) (buffer-string)))

(let* ((text (file-text))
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
  (setq kill-ring (list "my own kill"))
  (pcase-dolist (`(,n . ,par) holes)
    (let* ((sol (assoc n sols))
           (keys (nth 2 sol)))
      (setq extended-command-history nil)
      (cgolf-hole (string-to-number n))
      (when (equal n "02")
        (verify "hole 02 swaps in its kill ring" (car kill-ring) "Remember to water the plants."))
      (when (equal n "03")
        (verify "hole 03 gives your kill ring back" kill-ring '("my own kill")))
      (let ((err (condition-case e (progn (execute-kbd-macro (kbd keys)) nil)
                   (error (format "%S" e)))))
        (verify (format "hole %s: %s" n keys)
                (list (with-current-buffer cgolf-buffer (buffer-string))
                      (count-keys keys) (nth 1 sol) err)
                (list (nth 4 cgolf-current) par par nil))))))

(verify-safely "C-c C-x checks the hole from another buffer"
  (cgolf-hole 1)
  (execute-kbd-macro (kbd "M-x ,dtw RET"))
  (with-temp-buffer
    (verify "C-c C-x is bound everywhere while playing" (key-binding (kbd "C-c C-x")) 'cgolf-check)
    (cgolf-check)
    (verify "and reports SOLVED"
            (with-current-buffer "*Messages*"
              (goto-char (point-max))
              (and (search-backward "Hole 1 SOLVED" nil t) t))
            t)))

(verify-safely "cgolf-quit"
  (setq kill-ring (list "my own kill"))
  (cgolf-hole 2)
  (cgolf-quit)
  (verify "cgolf-quit gives your kill ring back" kill-ring '("my own kill"))
  (verify "and turns the mode off" cgolf-mode nil))

(verify-finish "config-golf")
