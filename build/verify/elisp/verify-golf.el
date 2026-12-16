;;; verify-golf.el --- check every hole of emacs-golf.txt  -*- lexical-binding: t -*-

;; For each hole: the spoiler solution, replayed on the START text in a
;; fresh batch Emacs, must give the TARGET text exactly, and its key count
;; must equal both the count in the spoiler line and the hole's par.
;;
;; F3/F4 keyboard macros can't be recorded in batch, so a solution of the
;; form "F3 body F4 [M-n F4]" is replayed as the body repeated (1 + n)
;; times, with F3 inside the body (insert counter) turned into C-x C-k TAB.

(require 'verify-common)

(defun verify-golf--holes (text)
  "List of (N TITLE PAR START TARGET) for each hole in TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((case-fold-search nil) holes)
      (while (re-search-forward "^==\\[ HOLE \\([0-9][0-9]\\): \\(.*?\\) \\]== +Par: +\\([0-9]+\\)"
                                nil t)
        (let ((n (match-string-no-properties 1))
              (title (match-string-no-properties 2))
              (par (string-to-number (match-string-no-properties 3)))
              start target)
          (re-search-forward "^--- START ---\n")
          (let ((b (point)))
            (re-search-forward "^--- TARGET ---\n")
            (setq start (buffer-substring-no-properties b (match-beginning 0))))
          (let ((b (point)))
            (re-search-forward "^--- END ---$")
            (setq target (buffer-substring-no-properties b (match-beginning 0))))
          (push (list n title par start target) holes)))
      (nreverse holes))))

(defun verify-golf--emulate (keys)
  "KEYS with an F3 ... F4 [M-n F4] macro unrolled for batch replay."
  (let ((k (split-string keys)))
    (if (not (equal (car k) "F3"))
        keys
      (let* ((i (cl-position "F4" k :test #'equal))
             (body (cl-subseq k 1 i))
             (rest (nthcdr (1+ i) k))
             (n (if rest (1+ (string-to-number (substring (car rest) 2))) 1)))
        (string-join (cl-loop repeat n
                              append (mapcar (lambda (x) (if (equal x "F3") "C-x C-k TAB" x))
                                             body))
                     " ")))))

(defun verify-golf (&optional only)
  "Check the holes of emacs-golf.txt (or only those numbered in ONLY)."
  (let* ((text (verify-read-file (verify-project-file "emacs-golf.txt")))
         (holes (verify-golf--holes text))
         (sols (verify-solutions text)))
    (verify-with-report "emacs-golf"
      (unless (= (length holes) 20)
        (verify-line nil "expected 20 holes, found" (length holes)))
      (pcase-dolist (`(,n ,_title ,par ,start ,target) holes)
        (when (verify-wanted-p n only)
          (let ((sol (cdr (assoc n sols))))
            (if (not sol)
                (verify-line nil n "has no spoiler line")
              (let* ((claimed (car sol))
                     (keys (cdr sol))
                     (nk (verify-count-keys keys))
                     (got (verify-child
                           `(progn (transient-mark-mode 1) (setq kmacro-counter 0)
                                   (switch-to-buffer (get-buffer-create "golf"))
                                   (fundamental-mode)
                                   (insert ,start) (goto-char (point-min))
                                   (execute-kbd-macro (kbd ,(verify-golf--emulate keys)))
                                   (buffer-substring-no-properties (point-min) (point-max)))
                           :timeout 15)))
                (verify-line (and (equal got target) (= nk claimed par))
                             n "par" par "claimed" claimed "counted" nk ":" keys
                             (if (equal got target) ""
                               (format "\n  got:  %S\n  want: %S" got target)))))))))))

(provide 'verify-golf)
;;; verify-golf.el ends here
