;;; 03.el --- checks for 03-control-structure.org  -*- lexical-binding: t -*-

(course-deftest "cl-lib" "3.1" "Naming the type"
  (fmakunbound 'ex3-kind)
  (course-run)
  (unless (fboundp 'ex3-kind) (course-fail "Define a function named ex3-kind"))
  (should (equal (mapcar #'ex3-kind (list nil 2 2.5 "a" '(1) [1] 'sym))
                 '(nothing whole decimal text pair other other))))

(course-deftest "cl-lib" "3.2" "How deep?"
  (fmakunbound 'ex3-depth)
  (course-run)
  (unless (fboundp 'ex3-depth) (course-fail "Define a function named ex3-depth"))
  (course-need 'cl-labels)
  (should (equal (ex3-depth 'a) 0))
  (should (equal (ex3-depth nil) 0))
  (should (equal (ex3-depth '(a b)) 1))
  (should (equal (ex3-depth '(a (b (c)) d)) 3))
  (should (equal (ex3-depth '(((x)) y)) 3)))

(course-deftest "cl-lib" "3.3" "Leaving early"
  (fmakunbound 'ex3-first-negative)
  (course-run)
  (unless (fboundp 'ex3-first-negative)
    (course-fail "Define a function named ex3-first-negative"))
  (should (equal (ex3-first-negative '((1 2) (3 -4) (-5))) -4))
  (should (equal (ex3-first-negative '((1) () (2))) nil))
  (condition-case nil
      (should (equal (ex3-first-negative '((1 -2 stop) (stop))) -2))
    (wrong-type-argument
     (course-fail "You looked past the first negative number: leave as soon as you find it"))))

(course-deftest "cl-lib" "3.4" "Unpacking a record"
  (fmakunbound 'ex3-full-name)
  (course-run)
  (unless (fboundp 'ex3-full-name) (course-fail "Define a function named ex3-full-name"))
  (course-need 'cl-destructuring-bind)
  (should (equal (ex3-full-name '("Ada" "Lovelace")) "Ada Lovelace"))
  (should (equal (ex3-full-name '("Ada" "Lovelace" :title "Countess"))
                 "Countess Ada Lovelace")))

;;; 03.el ends here
