;;; 01.el --- checks for 01-argument-lists.org  -*- lexical-binding: t -*-

(course-deftest "cl-lib" "1.1" "A greeting"
  (fmakunbound 'ex1-greet)
  (course-run)
  (unless (fboundp 'ex1-greet) (course-fail "Define a function named ex1-greet"))
  (should (equal (ex1-greet "Ada") "Hello, Ada!"))
  (should (equal (ex1-greet "Bo" "Hi") "Hi, Bo!")))

(course-deftest "cl-lib" "1.2" "A box"
  (fmakunbound 'ex1-box)
  (course-run)
  (unless (fboundp 'ex1-box) (course-fail "Define a function named ex1-box"))
  (should (equal (ex1-box) '(1 1)))
  (should (equal (ex1-box :width 4) '(4 4)))
  (should (equal (ex1-box :height 9) '(1 9)))
  (should (equal (ex1-box :height 2 :width 3) '(3 2))))

(course-deftest "cl-lib" "1.3" "Volume control"
  (fmakunbound 'ex1-volume)
  (course-run)
  (unless (fboundp 'ex1-volume) (course-fail "Define a function named ex1-volume"))
  (should (equal (ex1-volume) "unchanged"))
  (should (equal (ex1-volume :level nil) "muted"))
  (should (equal (ex1-volume :level 7) "level 7")))

;;; 01.el ends here
