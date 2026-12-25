;;; 04.el --- checks for 04-generic-functions.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body: `should' and `course-fail' fail it.

(defun eieio-04--forget (classes &optional functions)
  "Forget CLASSES and FUNCTIONS, so a check sees only the reader's code."
  (dolist (c classes)
    (when (find-class c nil) (setf (cl--find-class c) nil))
    (fmakunbound c)
    (fmakunbound (intern (format "%s-p" c))))
  (dolist (f functions)
    (fmakunbound f)
    ;; A generic function remembers its methods apart from its definition.
    (put f 'cl--generic nil)))

(defun eieio-04--need-classes (&rest classes)
  (dolist (c classes)
    (unless (find-class c nil)
      (course-fail "There is no class named %s: define it with defclass" c))))

(defun eieio-04--need-functions (&rest functions)
  (dolist (f functions)
    (unless (fboundp f) (course-fail "Define a function named %s" f))))

(course-deftest "eieio" "4.1" "Describe by type"
  (eieio-04--forget nil '(ex4-describe))
  (course-run)
  (eieio-04--need-functions 'ex4-describe)
  (should (equal (ex4-describe 7) "number 7"))
  (should (equal (ex4-describe "hi") "string hi"))
  (should (equal (ex4-describe nil) "nothing"))
  (should (equal (ex4-describe 'a) "something"))
  (should (equal (ex4-describe 1.5) "something")))

(course-deftest "eieio" "4.2" "Areas"
  (eieio-04--forget '(ex4-square ex4-circle) '(ex4-area))
  (course-run)
  (eieio-04--need-classes 'ex4-square 'ex4-circle)
  (eieio-04--need-functions 'ex4-area)
  (should (= (ex4-area (make-instance 'ex4-square :side 3)) 9))
  (should (< (abs (- (ex4-area (make-instance 'ex4-circle :radius 2)) (* 4 float-pi)))
             1e-9)))

(course-deftest "eieio" "4.3" "A tiny command runner"
  (eieio-04--forget nil '(ex4-run))
  (course-run)
  (eieio-04--need-functions 'ex4-run)
  (should (equal (ex4-run 'quit) "bye"))
  (should (equal (ex4-run '(echo "hello")) "hello"))
  (should (equal (ex4-run 'dance) "unknown"))
  (should (equal (ex4-run '(shout "x")) "unknown")))

;;; 04.el ends here
