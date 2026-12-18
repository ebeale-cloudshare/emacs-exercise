;;; 12.el --- checks for 12-regexp-search.org  -*- lexical-binding: t -*-

(defun ei-12--calls (fn text n &rest args)
  "In TEXT (point at -!-), call FN N times with ARGS.
Return a list of (VALUE . POINT) for each call."
  (ei-with-text text
    (let (results)
      (dotimes (_ n (nreverse results))
        (let ((value (apply #'ei-call fn args)))
          (push (cons value (point)) results))))))

(defun ei-12--show (text)
  "TEXT with its newlines and tabs made visible, for messages."
  (format "%S" text))

(defun ei-12--expect-calls (fn text want &rest args)
  "Call FN in TEXT once per element of WANT, a list of (VALUE . POINT)."
  (let ((got (apply #'ei-12--calls fn text (length want) args)))
    (cl-loop for g in got for w in want for i from 1 do
             (unless (equal (car g) (car w))
               (ei-fail "In %s, call number %d of `%s' returned %S, expected %S"
                        (ei-12--show text) i fn (car g) (car w)))
             (unless (equal (cdr g) (cdr w))
               (ei-fail "In %s, call number %d of `%s' left point at %d, expected %d"
                        (ei-12--show text) i fn (cdr g) (cdr w))))))

(ei-defcheck "12.1" "The next number"
  (ei-need-function 'my-next-number)
  (ei-12--expect-calls 'my-next-number "Page 12 of 340"
                       '((12 . 8) (340 . 15) (nil . 15)))
  (ei-12--expect-calls 'my-next-number "abc 4-!-56 and 007x"
                       '((56 . 8) (7 . 16)))
  (ei-12--expect-calls 'my-next-number "No digits -!-here."
                       '((nil . 11))))

(ei-defcheck "12.2" "Lines with a prefix"
  (ei-need-function 'my-count-prefixed-lines)
  (dolist (case '((";; a\n;;b\n;; c\nx ;; d\n;; " ";; " 3)
                  ("x\n;; a-!- b\n;; c\nd\n" ";; " 2)
                  ("*. one\n** two\n*.x\n" "*." 2)
                  ("1.5 a\n135 b\n1.5\n" "1.5" 2)
                  ("nothing\nhere\n" "#" 0)))
    (let ((got (ei-with-text (car case)
                 (ei-call 'my-count-prefixed-lines (nth 1 case)))))
      (unless (equal got (nth 2 case))
        (ei-fail "In %s (point at -!-, or the start), prefix %S gave %S, expected %S%s"
                 (ei-12--show (car case)) (nth 1 case) got (nth 2 case)
                 (if (string-match-p "[*.]" (nth 1 case))
                     " (did you use `regexp-quote'?)" ""))))))

(ei-defcheck "12.3" "Two or more blank lines"
  (ei-need-function 'my-find-blank-lines)
  (ei-12--expect-calls 'my-find-blank-lines "one\n\n\ntwo" '((5 . 5)))
  (ei-12--expect-calls 'my-find-blank-lines "a\n\nb\n  \n\t\nc" '((6 . 6)))
  (ei-12--expect-calls 'my-find-blank-lines "x\n\n\n\n\ny" '((3 . 3)))
  (ei-12--expect-calls 'my-find-blank-lines "a\n\nb\n\nc\n" '((nil . 1)))
  (ei-12--expect-calls 'my-find-blank-lines "one\n\n\ntw-!-o\nthree\n"
                       '((nil . 9))))

(ei-defcheck "12.4" "Duplicated words"
  (ei-need-function 'my-find-duplicate-word)
  (ei-12--expect-calls 'my-find-duplicate-word "this is is a test"
                       '(("is" . 11)))
  (ei-12--expect-calls 'my-find-duplicate-word "Paris in the\nthe spring"
                       '(("the" . 17)))
  (ei-12--expect-calls 'my-find-duplicate-word "say no no no more"
                       '(("no" . 10)))
  (ei-12--expect-calls 'my-find-duplicate-word "the theory is this"
                       '((nil . 1)))
  (ei-12--expect-calls 'my-find-duplicate-word "a cat at bat; isis"
                       '((nil . 1)))
  (ei-12--expect-calls 'my-find-duplicate-word "go go-!- then stop\tstop"
                       '(("stop" . 21))))

(ei-defcheck "12.5" "Your own forward-sentence"
  (ei-need-function 'my-sentence-end)
  (ei-12--expect-calls
   'my-sentence-end "First, e.g. this.  Second?  Third\n\nNext."
   '((18 . 18) (27 . 27) (34 . 34)))
  (ei-12--expect-calls
   'my-sentence-end "One.\n\n-!-New \"paragraph.\"  End!"
   '((23 . 23) (29 . 29)))
  (ei-12--expect-calls
   'my-sentence-end "Mr. Smith (left.)\nYes.\tNo.\n\nOther."
   '((18 . 18) (23 . 23) (27 . 27))))

;;; 12.el ends here
