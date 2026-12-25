;;; 01.el --- checks for 01-first-tests.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body.  The reader writes tests; the check
;; runs them against a correct function and against broken ones.

(course-deftest "ert" "1.1" "Test a doubling function"
  (ert-course--forget 'ex1-double-test)
  (course-run)
  (ert-course--mutation
   'ex1-double-test 'ex1-double
   (lambda (n) (* 2 n))
   `(("returns its argument unchanged" . ,#'identity)
     ("adds 2 instead of doubling (try another number)" . ,(lambda (n) (+ n 2)))
     ("squares instead of doubling (try another number)" . ,(lambda (n) (* n n))))))

(course-deftest "ert" "1.2" "A function and its test"
  (ert-course--forget 'ex1-shout-test)
  (fmakunbound 'ex1-shout)
  (course-run)
  (unless (fboundp 'ex1-shout) (course-fail "Define a function named ex1-shout"))
  (should (equal (ex1-shout "hi") "HI!"))
  (should (equal (ex1-shout "Go now") "GO NOW!"))
  (ert-course--mutation
   'ex1-shout-test 'ex1-shout
   (symbol-function 'ex1-shout)
   `(("does not upcase" . ,(lambda (s) (concat s "!")))
     ("forgets the !" . ,#'upcase))))

(course-deftest "ert" "1.3" "Mend a wrong test"
  (ert-course--forget 'ex1-sum-test)
  (course-run)
  (ert-course--mutation
   'ex1-sum-test 'ex1-sum
   (lambda (list) (apply #'+ list))
   `(("always returns 0" . ,(lambda (_) 0))
     ("returns only the first number" . ,(lambda (l) (or (car l) 0)))
     ("leaves out the last number" . ,(lambda (l) (apply #'+ (butlast l)))))))

;;; 01.el ends here
