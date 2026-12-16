;;; verify-dired-golf.el --- check every hole of dired-golf.txt  -*- lexical-binding: t -*-

;; Works on a copy of dired-golf.txt in a temp dir, so the harness builds
;; its dired-sandbox/ there.  For each hole, in a fresh batch Emacs: load
;; the harness, set the hole up with dgolf-hole, replay the spoiler
;; solution, and require that the sandbox then matches the hole's TARGET
;; spec, and that the key count equals both the spoiler line's count and
;; the hole's par.

(require 'verify-common)

(defun verify-dired-golf--holes (text)
  "List of (N TITLE PAR) for each hole in TEXT."
  (let ((case-fold-search nil) (start 0) holes)
    (while (string-match "^==\\[ HOLE \\([0-9][0-9]\\): \\(.*?\\) \\]== +Par: +\\([0-9]+\\)"
                         text start)
      (push (list (match-string 1 text) (match-string 2 text)
                  (string-to-number (match-string 3 text)))
            holes)
      (setq start (match-end 0)))
    (nreverse holes)))

(defun verify-dired-golf--replay (work n keys)
  "Play hole N of the harness in WORK with KEYS.  Return (MATCH SNAPSHOT KEYERR)."
  (verify-child
   `(progn
      (transient-mark-mode 1)
      (find-file ,work)
      (goto-char (point-max))
      (search-backward "END-OF-HARNESS")
      (save-excursion (backward-sexp) (eval (read (current-buffer)) nil))
      (dgolf-hole ,n)
      (let ((keyerr (condition-case e (progn (execute-kbd-macro (kbd ,keys)) nil)
                      (error (format "%S" e))))
            (dir (nth 1 dgolf-current))
            (hole (nth 0 dgolf-current)))
        (list (and (dgolf--matches-p dir (dgolf--parse (nth 4 hole))) t)
              (dgolf--snapshot dir)
              keyerr)))
   :timeout 30))

(defun verify-dired-golf (&optional only)
  "Check the holes of dired-golf.txt (or only those numbered in ONLY)."
  (verify-with-copy (work "dired-golf.txt")
    (let* ((text (verify-read-file work))
           (holes (verify-dired-golf--holes text))
           (sols (verify-solutions text)))
      (verify-with-report "dired-golf"
        (unless (= (length holes) 17)
          (verify-line nil "expected 17 holes, found" (length holes)))
        (pcase-dolist (`(,n ,_title ,par) holes)
          (when (verify-wanted-p n only)
            (let ((sol (cdr (assoc n sols))))
              (if (not sol)
                  (verify-line nil n "has no spoiler line")
                (let* ((claimed (car sol))
                       (keys (cdr sol))
                       (nk (verify-count-keys keys))
                       (r (verify-dired-golf--replay work (string-to-number n) keys))
                       (matched (and (consp r) (eq (car r) t))))
                  (verify-line (and matched (= nk claimed par))
                               n "par" par "claimed" claimed "counted" nk ":" keys
                               (cond (matched "")
                                     ((eq (car-safe r) 'verify-error)
                                      (format "\n  %s" (cdr r)))
                                     (t (format "\n  %s%S"
                                                (if (nth 2 r) (concat (nth 2 r) "\n  ") "")
                                                (nth 1 r))))))))))))))

(provide 'verify-dired-golf)
;;; verify-dired-golf.el ends here
