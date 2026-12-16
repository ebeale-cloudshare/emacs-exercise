;;; verify-org.el --- check the clues in org-mode-nav-exercise.org  -*- lexical-binding: t -*-

(require 'org)
(require 'imenu)

(find-file verify-file)
(org-mode)

(defun heading () (org-get-heading t t t t))
(defun cell () (string-trim (org-table-get-field)))

(verify "tag search :clue: spells ASTEROID"
        (org-map-entries (lambda () (car (last (split-string (heading))))) "clue")
        '("A" "S" "T" "E" "R" "O" "I" "D"))
(verify "TODO list: 4 TODO + 1 NEXT"
        (org-map-entries #'org-get-todo-state "/!")
        '("TODO" "TODO" "TODO" "TODO" "NEXT"))
(verify "property search ROLE=Pilot"
        (org-map-entries #'heading "ROLE=\"Pilot\"")
        '("Lt. Vega"))

(verify-safely "blocks"
  (goto-char (point-min))
  (re-search-forward "^\\*\\* Hangar")
  (let (first-lines)
    (dotimes (_ 6)
      (org-next-block 1)
      (forward-line 1)
      (push (buffer-substring (line-beginning-position) (line-end-position)) first-lines))
    ;; Z E N I T H: crate five's letter is inside its poem.
    (verify "C-c M-f visits the six crates in order"
            (nreverse first-lines)
            '("Crate one is stamped with the letter Z."
              "Crate two:   E"
              "Crate three: N"
              ";; Crate four: I"
              "Crate five, a poem:"
              "Crate six: H.  (Comment blocks are not exported, but C-c M-f still"))))

(verify-safely "table moves"
  (goto-char (point-min))
  (search-forward "| Q |")
  (org-table-goto-column 1)
  (let (r)
    (org-table-next-field) (push (cell) r)
    (org-table-previous-field) (org-table-next-row) (push (cell) r)
    (dotimes (_ 3) (org-table-next-field)) (push (cell) r)
    (org-table-previous-field) (org-table-previous-field) (org-table-next-row) (push (cell) r)
    (org-table-previous-field) (org-table-next-row) (push (cell) r)
    (verify "TAB / S-TAB / RET path spells DWARF" (nreverse r) '("D" "W" "A" "R" "F"))))

(verify-safely "links"
  (goto-char (point-min))
  (search-forward "[[*Shelf") (org-open-at-point)
  (verify "link to heading" (heading) "Shelf of Secrets")
  (search-forward "[[#hidden") (org-open-at-point)
  (verify "link to CUSTOM_ID" (heading) "Archive")
  (search-forward "[[glowing") (org-open-at-point)
  (verify "link to <<target>>"
          (buffer-substring (point) (+ (point) (length "<<glowing card>>")))
          "<<glowing card>>")
  (let ((this-command 'org-mark-ring-goto) (last-command nil) back)
    (dotimes (_ 3)
      (org-mark-ring-goto 1)
      (push (heading) back)
      (setq last-command 'org-mark-ring-goto))
    (verify "C-c & x3 retraces the chain" (nreverse back)
            '("Archive" "Shelf of Secrets" "Library"))))

(verify-safely "footnote"
  (goto-char (point-min))
  (search-forward "reference[fn:1]")
  (backward-char 2)
  (org-footnote-action)
  (verify "C-c C-c on [fn:1] jumps to its definition"
          (buffer-substring (line-beginning-position) (+ 6 (line-beginning-position)))
          "[fn:1]"))

(verify-safely "imenu"
  (let* ((imenu-flatten nil)
         (idx (imenu--make-index-alist))
         (d3 (assoc "Deck 3: Science" idx)))
    (verify "imenu Deck 3 entries" (mapcar #'car (cdr d3))
            '("Laboratory" "Library" "Observatory"))))

(verify-safely "hidden heading"
  (goto-char (point-min))
  (verify "a heading named ORGANIZED exists for C-c / r"
          (and (re-search-forward "^\\*+ .*ORGANIZED" nil t) t) t))

(verify "speed keys the bonus mission uses are bound"
        (mapcar (lambda (k) (and (assoc k org-speed-commands) t))
                '("n" "p" "f" "b" "u" "j" "c" "C" "s" "?"))
        '(t t t t t t t t t t))

(verify-finish "org-mode-nav")
