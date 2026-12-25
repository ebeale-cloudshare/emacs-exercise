;;; 06.el --- checks for 06-lists.org  -*- lexical-binding: t -*-

(course-deftest "cl-lib" "6.1" "Have and missing"
  (fmakunbound 'ex6-compare)
  (course-run)
  (unless (fboundp 'ex6-compare) (course-fail "Define a function named ex6-compare"))
  (let ((r (ex6-compare (list "Magit" "org" "Vertico") (list "ORG" "magit" "eglot"))))
    (should (equal (length r) 2))
    (should (equal (sort (mapcar #'downcase (nth 0 r)) #'string<) '("magit" "org")))
    (should (equal (mapcar #'downcase (nth 1 r)) '("vertico")))))

(course-deftest "cl-lib" "6.2" "Dot product"
  (fmakunbound 'ex6-dot)
  (course-run)
  (unless (fboundp 'ex6-dot) (course-fail "Define a function named ex6-dot"))
  (course-need 'cl-mapcar)
  (should (equal (ex6-dot '(1 2 3) '(4 5 6)) 32))
  (should (equal (ex6-dot nil nil) 0)))

(course-deftest "cl-lib" "6.3" "Forgiving lookup"
  (fmakunbound 'ex6-lookup)
  (course-run)
  (unless (fboundp 'ex6-lookup) (course-fail "Define a function named ex6-lookup"))
  (let ((al '(("Org" . 1) ("Magit" . 2))))
    (should (equal (ex6-lookup "magit" al) 2))
    (should (equal (ex6-lookup "ORG" al) 1))
    (should (equal (ex6-lookup "vim" al) nil))))

;;; 06.el ends here
