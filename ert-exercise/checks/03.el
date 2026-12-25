;;; 03.el --- checks for 03-tests-that-catch-bugs.org  -*- lexical-binding: t -*-

(course-deftest "ert" "3.1" "Every branch of clamp"
  (ert-course--forget 'ex3-clamp-test)
  (course-run)
  (ert-course--mutation
   'ex3-clamp-test 'ex3-clamp
   (lambda (n lo hi) (max lo (min hi n)))
   `(("forgets the lower limit" . ,(lambda (n _lo hi) (min hi n)))
     ("forgets the upper limit" . ,(lambda (n lo _hi) (max lo n)))
     ("returns LO for a number already in range"
      . ,(lambda (n lo hi) (if (> n hi) hi lo))))))

(course-deftest "ert" "3.2" "Leap years"
  (ert-course--forget 'ex3-leap-test)
  (course-run)
  (ert-course--mutation
   'ex3-leap-test 'ex3-leap-p
   (lambda (y) (and (= 0 (% y 4)) (or (/= 0 (% y 100)) (= 0 (% y 400)))))
   `(("calls every fourth year a leap year (forgets centuries)"
      . ,(lambda (y) (= 0 (% y 4))))
     ("forgets the 400-year rule"
      . ,(lambda (y) (and (= 0 (% y 4)) (/= 0 (% y 100)))))
     ("says every year is a leap year" . ,(lambda (_) t))
     ("says no year is a leap year" . ,(lambda (_) nil)))))

(course-deftest "ert" "3.3" "One behaviour per test"
  (ert-course--forget 'ex3-initials-words-test 'ex3-initials-empty-test)
  (course-run)
  (let* ((good (lambda (name)
                 (mapconcat (lambda (w) (upcase (substring w 0 1)))
                            (split-string name " " t) "")))
         (bad-empty (lambda (name)
                      (if (equal name "") nil (funcall good name))))
         (first-only (lambda (name)
                       (if (equal name "") "" (substring (funcall good name) 0 1)))))
    (ert-course--mutation
     'ex3-initials-words-test 'ex3-initials good
     `(("returns only the first initial" . ,first-only)
       ("does not upcase" . ,(lambda (name) (downcase (funcall good name))))))
    (ert-course--mutation
     'ex3-initials-empty-test 'ex3-initials good
     `(("returns nil for the empty string" . ,bad-empty)))
    (unless (ert-test-passed-p
             (ert-course--run-with 'ex3-initials-words-test 'ex3-initials bad-empty))
      (course-fail "`ex3-initials-words-test' also checks the empty string: leave that to the other test"))
    (unless (ert-test-passed-p
             (ert-course--run-with 'ex3-initials-empty-test 'ex3-initials first-only))
      (course-fail "`ex3-initials-empty-test' also checks names with words: check only the empty string"))))

;;; 03.el ends here
