;;; 18.el --- checks for 18-the-the.org  -*- lexical-binding: t -*-

(defun ei-18--after (text)
  "The position just after the first occurrence of TEXT in the buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (point)))

(ei-defcheck "18.1" "The regexp"
  (let ((re (ei-run)))
    (unless (stringp re)
      (ei-fail "Your code's value should be a regexp string, but it is %S" re))
    (dolist (c '(("one two two three" . "two")
                 ("six\nsix seven" . "six")
                 ("the  the" . "the")
                 ("a b\tb c" . "b")
                 ("with the" . nil)
                 ("the theory" . nil)
                 ("this is" . nil)
                 ("one two three" . nil)))
      (let ((got (ei-with-text (car c)
                   (condition-case err
                       (and (re-search-forward re nil t) (match-string 1))
                     (invalid-regexp (ei-fail "That isn't a valid regexp: %s" (cadr err)))))))
        (ei-expect (format "Searching %S, group 1" (car c)) got (cdr c))))))

(ei-defcheck "18.2" "Find the next double"
  (fmakunbound 'my-dup-next)
  (ei-need-function 'my-dup-next)
  (unless (commandp 'my-dup-next)
    (ei-fail "`my-dup-next' should be a command: add (interactive)"))
  (ei-with-text "-!-one two two three four five\nfive six"
    (ei-expect "The first call returned" (ei-call 'my-dup-next) "two")
    (ei-expect "After the first call, point" (point) (ei-18--after "two two"))
    (unless (mark t)
      (ei-fail "Set the mark with `push-mark' before searching"))
    (ei-expect "The second call returned" (ei-call 'my-dup-next) "five")
    (ei-expect "After the second call, point" (point) (ei-18--after "five\nfive"))
    (let (r)
      (unless (ei-messages (setq r (ei-call 'my-dup-next)))
        (ei-fail "When nothing is found, say so with `message'"))
      (ei-expect "The third call, with no doubles left, returned" r nil))
    (ei-expect "After a failed search, point" (point) (point-max)))
  (ei-with-text "the the cat -!-sat sat"
    (ei-expect "Starting after the first double, the call returned"
               (ei-call 'my-dup-next) "sat"))
  (ei-with-text "the theory -!-is this"
    (ei-expect "On text with no doubles, the call returned" (ei-call 'my-dup-next) nil)))

(ei-defcheck "18.3" "List them all"
  (fmakunbound 'my-dup-list)
  (ei-need-function 'my-dup-list)
  (dolist (c '(("the the cat sat sat on\non the mat-!-" . ("the" "sat" "on"))
               ("one -!-two two three" . ("two"))
               ("no doubles -!-in this theory" . nil)
               ("-!-" . nil)))
    (ei-with-text (car c)
      (let ((start (point)))
        (ei-expect (format "In %S, (my-dup-list)" (string-replace "-!-" "" (car c)))
                   (ei-call 'my-dup-list) (cdr c))
        (ei-expect "Afterwards, point" (point) start)))))

(ei-defcheck "18.4" "Remove them"
  (fmakunbound 'my-dup-remove)
  (ei-need-function 'my-dup-remove)
  (dolist (c '(("one two two three" "one two three" 1)
               ("the the cat sat\nsat on the mat-!-" "the cat sat on the mat" 2)
               ("five\nfive six" "five six" 1)
               ("nothing doubled -!-in this theory" "nothing doubled in this theory" 0)))
    (ei-with-text (nth 0 c)
      (let ((r (ei-call 'my-dup-remove)))
        (ei-expect (format "Removing from %S, the buffer" (string-replace "-!-" "" (nth 0 c)))
                   (buffer-string) (nth 1 c))
        (ei-expect (format "Removing from %S, the count returned" (string-replace "-!-" "" (nth 0 c)))
                   r (nth 2 c))))))

(ei-defcheck "18.5" "Any case"
  (fmakunbound 'my-dup-in-string)
  (ei-need-function 'my-dup-in-string)
  (dolist (c '(("The the cat" . "The")
               ("say it IS is so" . "IS")
               ("one two two" . "two")
               ("the theory" . nil)
               ("This is it" . nil)
               ("no doubles" . nil)))
    (let ((case-fold-search nil))
      (ei-expect (format "(my-dup-in-string %S)" (car c))
                 (ei-call 'my-dup-in-string (car c)) (cdr c)))))

;;; 18.el ends here
