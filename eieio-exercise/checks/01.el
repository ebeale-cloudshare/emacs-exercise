;;; 01.el --- checks for 01-classes-and-objects.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body: `should' and `course-fail' fail it.

(defun eieio-01--fresh ()
  "Forget ex1-point, so each check sees only the reader's definition."
  (when (find-class 'ex1-point nil)
    (setf (cl--find-class 'ex1-point) nil))
  (fmakunbound 'ex1-point)
  (fmakunbound 'ex1-point-p))

(course-deftest "eieio" "1.1" "A point class"
  (eieio-01--fresh)
  (course-run)
  (unless (find-class 'ex1-point nil)
    (course-fail "There is no class named ex1-point: define it with defclass"))
  (let ((p (make-instance 'ex1-point :x 3 :y 4))
        (origin (make-instance 'ex1-point)))
    (should (equal (list (slot-value p 'x) (slot-value p 'y)) '(3 4)))
    (should (equal (list (slot-value origin 'x) (slot-value origin 'y)) '(0 0)))))

(course-deftest "eieio" "1.2" "Moving a point"
  (unless (find-class 'ex1-point nil)
    (course-fail "Do exercise 1.1 first: there is no class ex1-point"))
  (course-run)
  (unless (fboundp 'ex1-move) (course-fail "Define a function named ex1-move"))
  (let* ((p (make-instance 'ex1-point :x 1 :y 2))
         (result (ex1-move p 10 -5)))
    (should (eq result p))
    (should (equal (list (slot-value p 'x) (slot-value p 'y)) '(11 -3)))))

(course-deftest "eieio" "1.3" "Points as lists"
  (unless (find-class 'ex1-point nil)
    (course-fail "Do exercise 1.1 first: there is no class ex1-point"))
  (course-run)
  (dolist (f '(ex1-point-to-list ex1-list-to-point))
    (unless (fboundp f) (course-fail "Define a function named %s" f)))
  (should (equal (ex1-point-to-list (make-instance 'ex1-point :x 5 :y 6)) '(5 6)))
  (let ((p (ex1-list-to-point '(7 8))))
    (should (ex1-point-p p))
    (should (equal (ex1-point-to-list p) '(7 8)))))

;;; 01.el ends here
