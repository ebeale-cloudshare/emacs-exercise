;;; 02.el --- checks for 02-generalized-variables.org  -*- lexical-binding: t -*-

(course-deftest "cl-lib" "2.1" "Counting"
  (fmakunbound 'ex2-bump)
  (course-run)
  (unless (fboundp 'ex2-bump) (course-fail "Define a function named ex2-bump"))
  (let ((h (make-hash-table :test 'equal)))
    (should (equal (ex2-bump h "a") 1))
    (should (equal (ex2-bump h "a") 2))
    (should (equal (ex2-bump h "b") 1))
    (should (equal (gethash "a" h) 2))))

(course-deftest "cl-lib" "2.2" "Tags, once each"
  (fmakunbound 'ex2-add-tag)
  (course-run)
  (unless (fboundp 'ex2-add-tag) (course-fail "Define a function named ex2-add-tag"))
  (let ((e (list "init.el" "lisp")))
    (should (eq (ex2-add-tag e "config") e))
    (ex2-add-tag e (copy-sequence "lisp"))
    (should (equal (car e) "init.el"))
    (should (equal (sort (copy-sequence (cdr e)) #'string<) '("config" "lisp"))))
  (let ((bare (list "x")))
    (ex2-add-tag bare "t")
    (should (equal bare '("x" "t")))))

(course-deftest "cl-lib" "2.3" "Rotating seats"
  (fmakunbound 'ex2-rotate)
  (course-run)
  (unless (fboundp 'ex2-rotate) (course-fail "Define a function named ex2-rotate"))
  (let ((v (vector 'a 'b 'c 'd)))
    (should (eq (ex2-rotate v) v))
    (should (equal v [b c a d]))))

;;; 02.el ends here
