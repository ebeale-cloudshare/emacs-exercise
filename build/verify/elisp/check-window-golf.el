;;; check-window-golf.el --- replay window-golf.txt with your config  -*- lexical-binding: t -*-

;; For each hole: the harness lays out the START exactly (checked by
;; reading the layout back), the TARGET differs from it, and replaying
;; the spoiler solution reaches the TARGET in the claimed number of
;; keys, which equals the par.
;;
;; ace-window does nothing in batch (it finds no visible frame), so
;; holes whose solution needs it are left to the terminal test in
;; pty_harness.py / verify-pty.el, which plays every hole.

(load (expand-file-name "config-env.el" (file-name-directory load-file-name)) nil t)

(unless (config-env-available-p)
  (verify-skip "window-golf" (format "no %s or %s" config-env-file config-env-packages)))

(defconst ace-window-holes '("05")
  "Holes whose solution uses ace-window: checked only in a terminal.")

(config-env-load)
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
  (switch-to-buffer "*scratch*")
  (delete-other-windows)
  (pcase-dolist (`(,n . ,par) holes)
    (let* ((sol (assoc n sols))
           (keys (nth 2 sol))
           (hole (wgolf--read-hole (string-to-number n)))
           (start (replace-regexp-in-string "\\*" "" (car (split-string (nth 3 hole) " zoomed")))))
      (wgolf-hole (string-to-number n))
      (if (string-match-p "zoomed" (nth 3 hole))
          (verify (format "hole %s starts zoomed in" n) (wgolf--layout) "A")
        (verify (format "hole %s lays out its START" n) (wgolf--layout) start))
      (verify (format "hole %s: TARGET differs from the screen at the start" n)
              (equal (wgolf--layout) (nth 4 hole)) nil)
      (verify (format "hole %s: claimed count = keys = par" n)
              (list (nth 1 sol) (count-keys keys)) (list par par))
      (if (member n ace-window-holes)
          (princ (format "--  hole %s needs ace-window: checked in the terminal test\n" n))
        (let ((err (condition-case e (progn (execute-kbd-macro (kbd keys)) nil)
                     (error (format "%S" e)))))
          (when (fboundp 'hydra-keyboard-quit) (hydra-keyboard-quit))
          (verify (format "hole %s: %s" n keys)
                  (list (wgolf--layout) err) (list (nth 4 hole) nil)))))))

(verify-safely "wgolf-quit puts your windows back"
  (wgolf-quit)
  (switch-to-buffer "*scratch*")
  (delete-other-windows)
  (split-window-right)
  (let ((before (wgolf--layout)))
    (wgolf-hole 6)
    (wgolf-hole 2)                      ; a second hole keeps the first save
    (wgolf-quit)
    (verify "same layout as before the first hole" (wgolf--layout) before)
    (verify "no *wg-* buffers left"
            (seq-filter (lambda (b) (string-prefix-p "*wg-" (buffer-name b))) (buffer-list))
            nil)
    (verify "mode off" wgolf-mode nil)))

(verify-finish "window-golf")
