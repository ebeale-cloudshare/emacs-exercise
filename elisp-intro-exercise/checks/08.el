;;; 08.el --- checks for 08-cutting-storing-text.org  -*- lexical-binding: t -*-

(defmacro ei-08--with-kill-ring (ring &rest body)
  "Run BODY with a private kill ring holding a copy of RING.
The clipboard is kept out of it, and `last-command' is nil."
  (declare (indent 1))
  `(let* ((kill-ring (copy-sequence ,ring))
          (kill-ring-yank-pointer kill-ring)
          (kill-ring-max 120)
          (interprogram-cut-function nil)
          (interprogram-paste-function nil)
          (save-interprogram-paste-before-kill nil)
          (kill-do-not-save-duplicates nil)
          (last-command nil)
          (this-command nil))
     ,@body))

(ei-defcheck "8.1" "Divide safely"
  (ei-need 'condition-case)
  (ei-need-function 'my-safe-divide)
  (pcase-dolist (`(,a ,b ,want) '((10 2 5) (7 2 3) (0 5 0) (1.0 4 0.25) (1 0 nil) (-6 0 nil)))
    (ei-expect (format "(my-safe-divide %S %S)" a b) (ei-call 'my-safe-divide a b) want)))

(ei-defcheck "8.2" "A variable with defvar"
  (makunbound 'my-clip-limit)
  (put 'my-clip-limit 'variable-documentation nil)
  (ei-run)
  (unless (boundp 'my-clip-limit)
    (ei-fail "Your code should give `my-clip-limit' a value"))
  (ei-expect "After your code, my-clip-limit" (symbol-value 'my-clip-limit) 10)
  (unless (stringp (documentation-property 'my-clip-limit 'variable-documentation t))
    (ei-fail "Give `my-clip-limit' a documentation string, after the value"))
  (set 'my-clip-limit 3)
  (ei-run)
  (ei-expect "Set to 3, then running your code again, my-clip-limit"
             (symbol-value 'my-clip-limit) 3))

(ei-defcheck "8.3" "Keep the first N"
  (ei-need-function 'my-keep-first)
  (pcase-dolist (`(,list ,n ,want) '(((1 2 3 4 5) 3 (1 2 3))
                                      ((x y z) 1 (x))
                                      ((a b) 5 (a b))
                                      ((a b c) 3 (a b c))))
    (let* ((l (copy-sequence list))
           (got (ei-call 'my-keep-first l n)))
      (ei-expect (format "(my-keep-first (list%s) %d)"
                         (mapconcat (lambda (x) (format " %S" x)) list "") n)
                 got want)
      (unless (equal l want)
        (ei-fail "After (my-keep-first L %d), L itself should be %S but is %S: change the list in place (setcdr)"
                 n want l)))))

(ei-defcheck "8.4" "Delete to a character"
  (ei-need-function 'my-delete-to-char)
  (unless (commandp 'my-delete-to-char)
    (ei-fail "Make `my-delete-to-char' a command: add (interactive \"cDelete to char: \")"))
  (ei-08--with-kill-ring '("keep me")
    (ei-with-text "Thus, if the -!-cursor were here"
      (ei-call 'my-delete-to-char ?r)
      (ei-expect "Deleting to ?r from the start of \"cursor\" left" (buffer-string)
                 "Thus, if the sor were here"))
    (ei-with-text "-!-a, b, c"
      (ei-call 'my-delete-to-char ?,)
      (ei-expect "Deleting to ?, in \"a, b, c\" left" (buffer-string) " b, c"))
    (ei-expect "After deleting, the kill ring" kill-ring '("keep me"))
    (ei-with-text "abc-!-def"
      (unless (condition-case nil (progn (my-delete-to-char ?z) nil) (error t))
        (ei-fail "When the character isn't there, signal an error"))
      (ei-expect "A failed search left" (buffer-string) "abcdef"))))

(ei-defcheck "8.5" "Found!"
  (ei-need-function 'my-test-search)
  (unless (commandp 'my-test-search)
    (ei-fail "Make `my-test-search' interactive, reading a string: (interactive \"sSearch for: \")"))
  (ei-with-text "-!-The quick brown fox jumps"
    (let ((msgs (ei-messages (ei-call 'my-test-search "fox"))))
      (ei-expect "Searching for \"fox\" left point at" (point) 20)
      (unless (seq-some (lambda (m) (string-match-p "Found!" m)) msgs)
        (ei-fail "When the string is found, show the message Found!"))))
  (ei-with-text "fox -!-and another fox, then more"
    (ei-call 'my-test-search "fox")
    (ei-expect "Searching for \"fox\" from after the first one left point at" (point) 20))
  (ei-with-text "The quick -!-brown fox"
    (let ((msgs (ei-messages (ei-call 'my-test-search "cat"))))
      (ei-expect "A search for \"cat\", which isn't there, left point at" (point) 11)
      (when (seq-some (lambda (m) (string-match-p "Found!" m)) msgs)
        (ei-fail "When the string isn't there, don't say Found!"))
      (unless msgs
        (ei-fail "When the string isn't there, say so in a message")))))

(ei-defcheck "8.6" "The third kill"
  (ei-need-function 'my-show-third-kill)
  (pcase-dolist (`(,ring ,third) '((("alpha" "bravo" "charlie" "delta") "charlie")
                                   (("x1" "y2" "z3") "z3")
                                   (("alpha" "bravo") nil)
                                   (nil nil)))
    (ei-08--with-kill-ring ring
      (let* ((msgs (ei-messages (ei-call 'my-show-third-kill)))
             (last (car (last msgs))))
        (cond
         ((null last)
          (ei-fail "With the kill ring %S, nothing was shown: use `message'" ring))
         (third
          (unless (string-match-p (regexp-quote third) last)
            (ei-fail "With the kill ring %S, you showed %S; it should show %S" ring last third)))
         ((member last '("" "nil"))
          (ei-fail "With the kill ring %S, you showed %S; say that there is no third element"
                   ring last)))
        (ei-expect (format "With the kill ring %S, the kill ring afterwards" ring)
                   kill-ring ring)))))

(ei-defcheck "8.7" "Copy the next word"
  (ei-need-function 'my-copy-next-word)
  (pcase-dolist (`(,text ,want) '(("-!-hello world" "hello")
                                  ("say -!-hello there" "hello")
                                  ("one-!-  spaced words" "  spaced")))
    (ei-08--with-kill-ring '("older kill")
      (ei-with-text text
        (let ((before (buffer-string))
              (pt (point)))
          (ei-call 'my-copy-next-word)
          (ei-expect (format "In %S, the kill ring" text) kill-ring (list want "older kill"))
          (ei-expect (format "In %S, the buffer afterwards" text) (buffer-string) before)
          (ei-expect (format "In %S, point afterwards" text) (point) pt))))))

;;; 08.el ends here
