;;; 03.el --- checks for 03-writing-defuns.org  -*- lexical-binding: t -*-

(defun ei-03--shows-number-p (msgs n)
  "Non-nil if one of the messages MSGS has the number N in it."
  (let ((re (format "\\(?:\\`\\|[^0-9.]\\)%d\\(?:\\'\\|[^0-9]\\)" n)))
    (seq-some (lambda (m) (string-match-p re m)) msgs)))

(ei-defcheck "3.1" "Double it"
  (ei-need-function 'my-double)
  (dolist (n '(0 7 -3 2.5))
    (ei-expect (format "(my-double %S)" n) (ei-call 'my-double n) (* 2 n))))

(ei-defcheck "3.2" "Double it, as a command"
  (ei-need-function 'my-double)
  (unless (commandp 'my-double)
    (ei-fail "`my-double' isn't a command yet: add an (interactive ...) form"))
  (pcase-dolist (`(,prefix ,keys ,want) '((5 "M-5" 10) (nil "no prefix" 2) ((4) "C-u" 8)))
    (let ((msgs (ei-messages (ei-call-interactively 'my-double prefix))))
      (unless msgs
        (ei-fail "M-x my-double with %s showed no message: use `message'" keys))
      (unless (ei-03--shows-number-p msgs want)
        (ei-fail "M-x my-double with %s showed %S; it should show %d"
                 keys (car (last msgs)) want)))))

(ei-defcheck "3.3" "Say hello"
  (ei-need-function 'my-greet)
  (unless (commandp 'my-greet)
    (ei-fail "`my-greet' isn't a command: add an (interactive ...) form"))
  (let ((spec (cadr (interactive-form 'my-greet))))
    (if (stringp spec)
        (unless (string-match-p "\\`[sM]" spec)
          (ei-fail "The interactive string %S doesn't read a string: start it with s" spec))
      (let ((msgs (ei-messages
                    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Grace"))
                              ((symbol-function 'read-from-minibuffer) (lambda (&rest _) "Grace")))
                             (ei-call-interactively 'my-greet)))))
        (unless (seq-some (lambda (m) (string-search "Hello, Grace!" m)) msgs)
          (ei-fail "M-x my-greet, answered with Grace, showed %S" (car (last msgs)))))))
  (dolist (name '("Ada" "Alan"))
    (let ((msgs (ei-messages (ei-call 'my-greet name)))
          (want (format "Hello, %s!" name)))
      (unless (seq-some (lambda (m) (string-search want m)) msgs)
        (ei-fail "(my-greet %S) showed %S, expected %S"
                 name (car (last msgs)) want)))))

(ei-defcheck "3.4" "Compare with fill-column"
  (ei-need-function 'my-compare-fill-column)
  (pcase-dolist (`(,fc ,n ,greater) '((70 60 t) (70 70 nil) (70 80 nil) (40 30 t) (40 55 nil)))
    (let* ((fill-column fc)
           (msgs (ei-messages (ei-call 'my-compare-fill-column n))))
      (cond ((and greater (null msgs))
             (ei-fail "With fill-column %d, (my-compare-fill-column %d) showed nothing; %d is greater than %d, so say so"
                      fc n fc n))
            ((and (not greater) msgs)
             (ei-fail "With fill-column %d, (my-compare-fill-column %d) showed %S; %d is not greater than %d, so show nothing"
                      fc n (car msgs) fc n))))))

(ei-defcheck "3.5" "Which side of zero?"
  (ei-need-function 'my-sign)
  (pcase-dolist (`(,n ,want) '((5 "positive") (-2 "negative") (0 "zero")
                               (0.5 "positive") (-1000 "negative")))
    (ei-expect (format "(my-sign %S)" n) (ei-call 'my-sign n) want)))

(ei-defcheck "3.6" "True or false?"
  (ei-need-function 'my-true-or-false)
  (pcase-dolist (`(,show ,value ,want)
                 `(("nil" nil false) ("()" () false) ("t" t true) ("0" 0 true)
                   ("\"\"" "" true) ("'false" false true) ("'(nil)" (nil) true)
                   ("(current-buffer)" ,(current-buffer) true)))
    (ei-expect (format "(my-true-or-false %s)" show)
               (ei-call 'my-true-or-false value) want)))

(ei-defcheck "3.7" "How big is the region?"
  (ei-need-function 'my-region-size)
  (let ((msgs (ei-messages
                (ei-expect "(my-region-size 3 10)" (ei-call 'my-region-size 3 10) 7))))
    (unless (ei-03--shows-number-p msgs 7)
      (ei-fail "(my-region-size 3 10) should also show 7 in the echo area")))
  (unless (commandp 'my-region-size)
    (ei-fail "`my-region-size' isn't a command: add an (interactive ...) form"))
  (pcase-dolist (`(,mark ,want) '((16 9) (1 6)))
    (ei-with-text "Hello -!-wonderful world"
      (set-mark mark)
      (ei-expect (format "M-x my-region-size, with point at 7 and mark at %d," mark)
                 (ei-call-interactively 'my-region-size) want))))

(ei-defcheck "3.8" "The first line, staying put"
  (ei-need-function 'my-first-line)
  (pcase-dolist (`(,text ,want) '(("First line\nSecond -!-line" "First line")
                                  ("-!-Only one line" "Only one line")
                                  ("\nabc-!-" "")
                                  ("A short one\nand-!- more\nand more" "A short one")))
    (ei-with-text text
      (let ((here (point)))
        (ei-expect (format "In a buffer holding %S, (my-first-line)" (buffer-string))
                   (ei-call 'my-first-line) want)
        (unless (= (point) here)
          (ei-fail "(my-first-line) moved point from %d to %d: put it back with `save-excursion'"
                   here (point)))))))

;;; 03.el ends here
