;;; 03.el --- checks for 03-inheritance.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body: `should' and `course-fail' fail it.

(defun eieio-03--forget (classes &optional functions)
  "Forget CLASSES and FUNCTIONS, so a check sees only the reader's code."
  (dolist (c classes)
    (when (find-class c nil) (setf (cl--find-class c) nil))
    (fmakunbound c)
    (fmakunbound (intern (format "%s-p" c))))
  (dolist (f functions)
    (fmakunbound f)
    ;; A generic function remembers its methods apart from its definition.
    (put f 'cl--generic nil)))

(defun eieio-03--need-classes (&rest classes)
  (dolist (c classes)
    (unless (find-class c nil)
      (course-fail "There is no class named %s: define it with defclass" c))))

(defun eieio-03--need-functions (&rest functions)
  (dolist (f functions)
    (unless (fboundp f) (course-fail "Define a function named %s" f))))

(course-deftest "eieio" "3.1" "Vehicles"
  (eieio-03--forget '(ex3-bike ex3-vehicle))
  (course-run)
  (eieio-03--need-classes 'ex3-vehicle 'ex3-bike)
  (unless (child-of-class-p 'ex3-bike 'ex3-vehicle)
    (course-fail "ex3-bike should be a child of ex3-vehicle"))
  (let ((v (make-instance 'ex3-vehicle))
        (b (make-instance 'ex3-bike :name "tandem")))
    (should (equal (list (slot-value v 'name) (slot-value v 'wheels)) '("vehicle" 4)))
    (should (equal (list (slot-value b 'name) (slot-value b 'wheels)) '("tandem" 2)))))

(course-deftest "eieio" "3.2" "An abstract animal"
  (eieio-03--forget '(ex3-dog ex3-cat ex3-animal))
  (course-run)
  (eieio-03--need-classes 'ex3-animal 'ex3-dog 'ex3-cat)
  (unless (condition-case nil (progn (funcall 'ex3-animal) nil) (error t))
    (course-fail "ex3-animal should be abstract: calling (ex3-animal) must fail"))
  (dolist (pair '((ex3-dog . "woof") (ex3-cat . "meow")))
    (unless (child-of-class-p (car pair) 'ex3-animal)
      (course-fail "%s should be a child of ex3-animal" (car pair)))
    (let ((a (make-instance (car pair) :name "Sam")))
      (should (equal (slot-value a 'name) "Sam"))
      (should (equal (slot-value a 'sound) (cdr pair))))))

(course-deftest "eieio" "3.3" "Counting vehicles"
  (unless (and (find-class 'ex3-vehicle nil) (find-class 'ex3-bike nil))
    (course-fail "Do exercise 3.1 first: the classes ex3-vehicle and ex3-bike are missing"))
  (eieio-03--forget nil '(ex3-count-vehicles))
  (course-run)
  (eieio-03--need-functions 'ex3-count-vehicles)
  (should (equal (ex3-count-vehicles nil) 0))
  (should (equal (ex3-count-vehicles
                  (list (make-instance 'ex3-vehicle) 4 "bike" (make-instance 'ex3-bike)))
                 2)))

;;; 03.el ends here
