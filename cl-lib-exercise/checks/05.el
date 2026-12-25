;;; 05.el --- checks for 05-sequences.org  -*- lexical-binding: t -*-

(course-deftest "cl-lib" "5.1" "Adults, youngest first"
  (fmakunbound 'ex5-adults)
  (course-run)
  (unless (fboundp 'ex5-adults) (course-fail "Define a function named ex5-adults"))
  (let* ((people (list (cons "Zed" 40) (cons "Kid" 9) (cons "Bea" 18)
                       (cons "Cy" 40) (cons "Al" 25)))
         (before (copy-tree people t)))
    (should (equal (ex5-adults people) '("Bea" "Al" "Zed" "Cy")))
    (unless (equal people before)
      (course-fail "Your function changed the list it was given: sort a copy"))))

(course-deftest "cl-lib" "5.2" "Order total"
  (fmakunbound 'ex5-total)
  (course-run)
  (unless (fboundp 'ex5-total) (course-fail "Define a function named ex5-total"))
  (course-need 'cl-reduce)
  (should (equal (ex5-total '((:qty 2 :price 5) (:price 3 :qty 4))) 22))
  (should (equal (ex5-total '((:qty 3 :price 7))) 21))
  (should (equal (ex5-total nil) 0)))

(course-deftest "cl-lib" "5.3" "Last occurrence"
  (fmakunbound 'ex5-last-index)
  (course-run)
  (unless (fboundp 'ex5-last-index) (course-fail "Define a function named ex5-last-index"))
  (let ((case-fold-search t))
    (should (equal (ex5-last-index ?a "banana") 5))
    (should (equal (ex5-last-index ?A "banana") 5))
    (should (equal (ex5-last-index ?b "aBc") 1))
    (should (equal (ex5-last-index ?z "abc") nil))))

;;; 05.el ends here
