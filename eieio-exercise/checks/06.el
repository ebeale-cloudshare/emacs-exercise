;;; 06.el --- checks for 06-object-lifecycle.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body: `should' and `course-fail' fail it.

(defun eieio-06--forget (classes &optional functions)
  "Forget CLASSES and FUNCTIONS, so a check sees only the reader's code."
  (dolist (c classes)
    (when (find-class c nil) (setf (cl--find-class c) nil))
    (fmakunbound c)
    (fmakunbound (intern (format "%s-p" c))))
  (dolist (f functions)
    (fmakunbound f)
    ;; A generic function remembers its methods apart from its definition.
    (put f 'cl--generic nil)))

(defun eieio-06--need-classes (&rest classes)
  (dolist (c classes)
    (unless (find-class c nil)
      (course-fail "There is no class named %s: define it with defclass" c))))

(defun eieio-06--need-functions (&rest functions)
  (dolist (f functions)
    (unless (fboundp f) (course-fail "Define a function named %s" f))))

(defun eieio-06--drop-methods (generic class)
  "Remove GENERIC's methods specialized on CLASS, left by an earlier try."
  (let ((g (cl--generic generic)))
    (setf (cl--generic-method-table g)
          (seq-remove (lambda (m) (memq class (cl--generic-method-specializers m)))
                      (cl--generic-method-table g)))
    (defalias generic (cl--generic-make-function g))))

(course-deftest "eieio" "6.1" "A computed area"
  (eieio-06--drop-methods 'initialize-instance 'ex6-rect)
  (eieio-06--forget '(ex6-rect))
  (course-run)
  (eieio-06--need-classes 'ex6-rect)
  (let ((r (make-instance 'ex6-rect :width 3 :height 4)))
    (unless (slot-boundp r 'area)
      (course-fail "The slot `area' has no value after make-instance"))
    (should (equal (slot-value r 'area) 12))))

(course-deftest "eieio" "6.2" "No negative ages"
  (eieio-06--drop-methods 'initialize-instance 'ex6-person)
  (eieio-06--forget '(ex6-person))
  (course-run)
  (eieio-06--need-classes 'ex6-person)
  (should (equal (slot-value (make-instance 'ex6-person) 'age) 0))
  (should (equal (slot-value (make-instance 'ex6-person :age 30) 'age) 30))
  (unless (condition-case nil (progn (make-instance 'ex6-person :age -1) nil) (error t))
    (course-fail "Making a person with age -1 should signal an error")))

(course-deftest "eieio" "6.3" "Printing money"
  (require 'cl-print)
  (eieio-06--drop-methods 'cl-print-object 'ex6-money)
  (eieio-06--forget '(ex6-money))
  (course-run)
  (eieio-06--need-classes 'ex6-money)
  (should (equal (cl-prin1-to-string (make-instance 'ex6-money :amount 5)) "#<money 5>"))
  (should (equal (cl-prin1-to-string (make-instance 'ex6-money :amount 80)) "#<money 80>")))

(course-deftest "eieio" "6.4" "A richer copy"
  (unless (find-class 'ex6-money nil)
    (course-fail "Do exercise 6.3 first: there is no class ex6-money"))
  (eieio-06--forget nil '(ex6-add))
  (course-run)
  (eieio-06--need-functions 'ex6-add)
  (let* ((a (make-instance 'ex6-money :amount 5))
         (b (ex6-add a 3)))
    (should-not (eq a b))
    (should (equal (slot-value b 'amount) 8))
    (should (equal (slot-value a 'amount) 5))))

;;; 06.el ends here
