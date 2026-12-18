;;; 01.el --- checks for 01-list-processing.org  -*- lexical-binding: t -*-

(ei-defcheck "1.1" "A symbol with no value"
  (let ((forms (ei-forms)))
    (unless (and (= (length forms) 1) (car forms) (symbolp (car forms)))
      (ei-fail "Write just one symbol, with no parentheses around it"))
    (when (boundp (car forms))
      (ei-fail "`%s' has a value; pick a name that nothing uses" (car forms)))
    (ei-expect "Evaluating it" (car (ei-run-for-error)) 'void-variable)))

(ei-defcheck "1.2" "A list with no function"
  (let ((forms (ei-forms)))
    (unless (and (= (length forms) 1) (consp (car forms)) (symbolp (caar forms)))
      (ei-fail "Write one list, starting with a symbol"))
    (when (fboundp (caar forms))
      (ei-fail "`%s' is a function; pick a name that isn't" (caar forms)))
    (ei-expect "Evaluating it" (car (ei-run-for-error)) 'void-function)))

(ei-defcheck "1.3" "Count by twos"
  (set 'counter 0)
  (ei-run)
  (ei-run)
  (ei-expect "Running your code twice, from 0," (symbol-value 'counter) 4))

(ei-defcheck "1.4" "A message"
  (let ((shown (ei-messages (ei-run))))
    (unless shown (ei-fail "Nothing was shown in the echo area: use `message'"))))

(ei-defcheck "1.5" "Numbers into text"
  (dolist (n '(63 70))
    (let ((fill-column n))
      (ei-expect (format "With fill-column %d, your code" n) (ei-run) (format "fill-column is %d" n)))))

;;; 01.el ends here
