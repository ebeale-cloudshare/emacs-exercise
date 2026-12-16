;;; verify-dired-nav.el --- solve every lesson of dired-nav-exercise.txt  -*- lexical-binding: t -*-

;; The helper builds its sandbox next to the file it is loaded from, so
;; this runs entirely inside run_elisp.py's temp dir.

(require 'dired)
(require 'find-dired)

(find-file verify-file)
(goto-char (point-max))
(search-backward "END-OF-HELPER")
(save-excursion (backward-sexp) (eval (read (current-buffer)) nil))
(dnav-start)

(defun nav (rel) (switch-to-buffer (dired-noselect (expand-file-name rel dnav-dir))))
(defun sandbox (rel) (expand-file-name rel dnav-dir))
(defun code (f)
  (with-temp-buffer
    (insert-file-contents f)
    (if (string-match "CODE WORD: \\([A-Z]+\\)" (buffer-string))
        (match-string 1 (buffer-string))
      (string-trim (buffer-string)))))

(verify "sandbox is under the exercise file's dir"
        (file-in-directory-p dnav-dir (file-name-directory verify-file)) t)

(with-current-buffer (nav "")
  (verify "every key the lessons teach is bound in Dired"
          (cl-remove-if
           (lambda (k) (key-binding (kbd k)))
           '("n" "p" "<" ">" "j" "o" "C-o" "v" "^" "i" "$" "C-M-n" "C-M-p" "C-M-u"
             "s" "m" "u" "U" "% m" "% g" "M-}" "M-{" "F" "A" "w" "t" "C-x C-j"))
          nil))

(verify "L1 garden/shed/toolbox.txt" (code (sandbox "garden/shed/toolbox.txt")) "DAISY")

(verify-safely "L2"
  (nav "crowded")
  (dired-goto-file (sandbox "crowded/needle.txt"))
  (verify "L2 j needle.txt" (code (dired-get-filename)) "IGLOO")
  (goto-char (point-min))
  (let (l)
    (dotimes (_ 5) (dired-next-dirline 1) (push (dired-get-filename t t) l))
    (verify "L2 > visits . and .. first (the note in the lesson)" (nreverse l)
            '("." ".." "haystack-030-room" "haystack-055-room" "haystack-077-room"))))

(verify "L3 the two halves"
        (list (code (sandbox "twins/left.txt")) (code (sandbox "twins/right.txt")))
        '("First half of the code word:   R I" "Second half of the code word:  V E R"))

(verify-safely "L4"
  (nav "library")
  (dolist (s '("shelf-1" "shelf-2" "shelf-3" "shelf-4"))
    (dired-goto-file (sandbox (concat "library/" s)))
    (dired-maybe-insert-subdir (dired-get-filename))
    (dired-tree-up 1))
  ;; One letter per inserted subdir, from its book-X.txt.
  (let (letters)
    (dolist (s '("shelf-1" "shelf-2" "shelf-3" "shelf-4"))
      (dired-goto-subdir (file-name-as-directory (sandbox (concat "library/" s))))
      (let ((end (save-excursion (if (dired-next-subdir 1 t) (point) (point-max)))))
        (when (re-search-forward "book-\\([A-Z]\\)\\.txt" end t)
          (push (match-string-no-properties 1) letters))))
    (verify "L4 i on four shelves spells ECHO" (apply #'concat (nreverse letters)) "ECHO")))

(verify-safely "L5"
  (nav "clocktower")
  (dired-sort-toggle-or-edit)
  (goto-char (point-min))
  (dired-next-line 3)
  (verify "L5 s puts the newest bell first" (dired-get-filename t t) "bell-delta.txt")
  (verify "L5 code" (code (dired-get-filename)) "DUSK"))

(verify-safely "L6"
  (nav "cellar")
  (dired-sort-other "-l")
  (verify "L6 -l hides .secret.txt"
          (save-excursion (goto-char 1) (and (search-forward ".secret" nil t) t)) nil)
  (dired-sort-other "-al")
  (verify "L6 -al shows .secret.txt"
          (save-excursion (goto-char 1) (and (search-forward ".secret" nil t) t)) t)
  (verify "L6 code" (code (sandbox "cellar/.secret.txt")) "ROBIN"))

(verify-safely "L7"
  (nav "archive")
  (dired-mark-files-containing-regexp "platypus")
  (verify "L7 % g platypus marks one letter" (dired-get-marked-files t) '("letter-09.txt"))
  (goto-char (point-min))
  (dired-next-marked-file 1)
  (verify "L7 M-} code" (code (dired-get-filename)) "OPAL"))

(verify-safely "L8"
  (find-name-dired (sandbox "maze/") "*.key")
  (let ((p (get-buffer-process (current-buffer))))
    (while (and p (process-live-p p)) (accept-process-output p 0.2)))
  (goto-char (point-min))
  (verify "L8 find-name-dired finds the key"
          (and (search-forward "treasure.key" nil t)
               (progn (dired-move-to-filename) (dired-get-filename t)))
          "right/down/right/again/vault/treasure.key")
  (verify "L8 code" (code (sandbox "maze/right/down/right/again/vault/treasure.key")) "CRYPT"))

(verify-safely "L9"
  (find-file (sandbox "attic/trunk/diary.txt"))
  (dired-jump)
  (verify "L9 C-x C-j lands on diary.txt" (dired-get-filename t) "diary.txt")
  (dired-next-line 1)
  (verify "L9 the file below" (dired-get-filename t) "kite.txt")
  (verify "L9 code" (and (string-match-p "KITE" (code (dired-get-filename))) t) t))

(verify-safely "L10"
  (nav "workshop")
  (dired-mark-files-regexp "^part-")
  (verify "L10 % m ^part- marks five" (dired-get-marked-files t)
          '("part-1.txt" "part-2.txt" "part-3.txt" "part-4.txt" "part-5.txt"))
  (dired-do-find-marked-files)
  (verify "L10 F opens five windows" (length (window-list)) 5)
  (verify "L10 letters spell SPARK"
          (mapconcat (lambda (i) (substring (code (sandbox (format "workshop/part-%d.txt" i))) -1))
                     '(1 2 3 4 5) "")
          "SPARK"))

(verify "the ten codes spell DIRED ROCKS"
        (mapconcat (lambda (w) (substring w 0 1))
                   '("DAISY" "IGLOO" "RIVER" "ECHO" "DUSK" "ROBIN" "OPAL" "CRYPT" "KITE" "SPARK") "")
        "DIREDROCKS")

(verify-safely "answer"
  (dnav-answer "dired rocks")
  (verify "dnav-answer accepts DIRED ROCKS"
          (with-current-buffer "*Messages*"
            (goto-char (point-max))
            (and (search-backward "CORRECT!" nil t) t))
          t))

(verify-safely "safety"
  (delete-file (expand-file-name ".dired-exercise-sandbox" dnav-root))
  (verify "dnav-start refuses a sandbox without its marker"
          (condition-case e (progn (dnav-start) 'started)
            (user-error (and (string-match-p "Refusing to touch it" (cadr e)) 'refused)))
          'refused))

(verify-finish "dired-nav")
