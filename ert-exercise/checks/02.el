;;; 02.el --- checks for 02-should-forms.org  -*- lexical-binding: t -*-

(course-deftest "ert" "2.1" "Both answers of a predicate"
  (ert-course--forget 'ex2-even-test)
  (course-run)
  (course-need 'should-not)
  (ert-course--mutation
   'ex2-even-test 'ex2-even-p
   (lambda (n) (= 0 (% n 2)))
   `(("always says yes" . ,(lambda (_) t))
     ("always says no" . ,(lambda (_) nil))
     ("says the opposite" . ,(lambda (n) (/= 0 (% n 2)))))))

(course-deftest "ert" "2.2" "The right kind of error"
  (ert-course--forget 'ex2-div-test)
  (course-run)
  (course-need 'should-error)
  (ert-course--mutation
   'ex2-div-test 'ex2-div
   (lambda (a b) (/ a b))
   `(("returns 0 instead of signalling when dividing by 0"
      . ,(lambda (a b) (if (= b 0) 0 (/ a b))))
     ("signals a plain error, not arith-error (give :type)"
      . ,(lambda (a b) (if (= b 0) (error "No") (/ a b))))
     ("multiplies instead of dividing"
      . ,(lambda (a b) (if (= b 0) (signal 'arith-error nil) (* a b)))))))

(course-deftest "ert" "2.3" "Looking inside the error"
  (ert-course--forget 'ex2-withdraw-test)
  (course-run)
  (course-need 'should-error)
  (ert-course--mutation
   'ex2-withdraw-test 'ex2-withdraw
   (lambda (balance amount)
     (if (> amount balance)
         (user-error "Short by %d" (- amount balance))
       (- balance amount)))
   `(("lets the balance go negative" . ,#'-)
     ("gets the shortfall in the message wrong"
      . ,(lambda (balance amount)
           (if (> amount balance)
               (user-error "Short by %d" amount)
             (- balance amount))))
     ("signals error instead of user-error"
      . ,(lambda (balance amount)
           (if (> amount balance)
               (error "Short by %d" (- amount balance))
             (- balance amount))))
     ("returns the wrong new balance"
      . ,(lambda (balance amount)
           (if (> amount balance)
               (user-error "Short by %d" (- amount balance))
             balance))))))

;;; 02.el ends here
