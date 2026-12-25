;;; 04.el --- checks for 04-loop.org  -*- lexical-binding: t -*-

(defun cl-lib-04--ready (name)
  "Run the exercise after forgetting NAME; it must define NAME with cl-loop."
  (fmakunbound name)
  (course-run)
  (unless (fboundp name) (course-fail "Define a function named %s" name))
  (course-need 'cl-loop))

(course-deftest "cl-lib" "4.1" "Squares of the evens"
  (cl-lib-04--ready 'ex4-even-squares)
  (should (equal (ex4-even-squares '(1 2 3 4 5 6)) '(4 16 36)))
  (should (equal (ex4-even-squares '(1 3)) nil)))

(course-deftest "cl-lib" "4.2" "Word statistics"
  (cl-lib-04--ready 'ex4-word-stats)
  (should (equal (ex4-word-stats '("to" "lambda" "and")) '(11 6)))
  (should (equal (ex4-word-stats '("x")) '(1 1))))

(course-deftest "cl-lib" "4.3" "Doubling"
  (cl-lib-04--ready 'ex4-powers)
  (should (equal (ex4-powers 20) '(1 2 4 8 16)))
  (should (equal (ex4-powers 16) '(1 2 4 8)))
  (should (equal (ex4-powers 1) nil)))

(course-deftest "cl-lib" "4.4" "Turning an alist around"
  (cl-lib-04--ready 'ex4-invert)
  (should (equal (ex4-invert '((a . 1) (b . 2))) '((1 . a) (2 . b))))
  (should (equal (ex4-invert nil) nil)))

;;; 04.el ends here
