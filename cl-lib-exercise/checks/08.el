;;; 08.el --- checks for 08-numbers-and-predicates.org  -*- lexical-binding: t -*-

(course-deftest "cl-lib" "8.1" "Splitting seconds"
  (fmakunbound 'ex8-hms)
  (course-run)
  (unless (fboundp 'ex8-hms) (course-fail "Define a function named ex8-hms"))
  (should (equal (ex8-hms 3725) '(1 2 5)))
  (should (equal (ex8-hms 59) '(0 0 59)))
  (should (equal (ex8-hms 7200) '(2 0 0))))

(course-deftest "cl-lib" "8.2" "Reducing a ratio"
  (fmakunbound 'ex8-ratio)
  (course-run)
  (unless (fboundp 'ex8-ratio) (course-fail "Define a function named ex8-ratio"))
  (should (equal (ex8-ratio "12:8") '(3 2)))
  (should (equal (ex8-ratio "7:5") '(7 5)))
  (should (equal (ex8-ratio "100:25") '(4 1)))
  (should-error (ex8-ratio "12:8px")))

(course-deftest "cl-lib" "8.3" "Checking an argument"
  (fmakunbound 'ex8-volume)
  (course-run)
  (unless (fboundp 'ex8-volume) (course-fail "Define a function named ex8-volume"))
  (should (equal (ex8-volume 0) 0))
  (should (equal (ex8-volume 100) 100))
  (dolist (bad '(101 -1 2.5 "5"))
    (should-error (ex8-volume bad) :type 'wrong-type-argument)))

;;; 08.el ends here
