;;; 05.el --- checks for 05-method-combination.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body: `should' and `course-fail' fail it.

(defun eieio-05--forget (classes &optional functions)
  "Forget CLASSES and FUNCTIONS, so a check sees only the reader's code."
  (dolist (c classes)
    (when (find-class c nil) (setf (cl--find-class c) nil))
    (fmakunbound c)
    (fmakunbound (intern (format "%s-p" c))))
  (dolist (f functions)
    (fmakunbound f)
    ;; A generic function remembers its methods apart from its definition.
    (put f 'cl--generic nil)))

(defun eieio-05--need-classes (&rest classes)
  (dolist (c classes)
    (unless (find-class c nil)
      (course-fail "There is no class named %s: define it with defclass" c))))

(defun eieio-05--need-functions (&rest functions)
  (dolist (f functions)
    (unless (fboundp f) (course-fail "Define a function named %s" f))))

(course-deftest "eieio" "5.1" "Speaking up"
  (eieio-05--forget '(ex5-loud ex5-base) '(ex5-speak))
  (course-run)
  (eieio-05--need-classes 'ex5-base 'ex5-loud)
  (eieio-05--need-functions 'ex5-speak)
  (should (equal (ex5-speak (make-instance 'ex5-base)) "hello"))
  (should (equal (ex5-speak (make-instance 'ex5-loud)) "HELLO!")))

(defvar ex5-log)

(course-deftest "eieio" "5.2" "A door with a log"
  (eieio-05--forget '(ex5-door) '(ex5-open))
  (course-run)
  (eieio-05--need-classes 'ex5-door)
  (eieio-05--need-functions 'ex5-open)
  (unless (boundp 'ex5-log) (course-fail "Define the variable ex5-log with defvar"))
  (setq ex5-log nil)
  (should (eq (ex5-open (make-instance 'ex5-door)) 'opened))
  (should (equal (reverse ex5-log) '(unlock open creak))))

(course-deftest "eieio" "5.3" "No overdrafts"
  (eieio-05--forget '(ex5-account) '(ex5-withdraw))
  (course-run)
  (eieio-05--need-classes 'ex5-account)
  (eieio-05--need-functions 'ex5-withdraw)
  (let ((a (make-instance 'ex5-account :balance 100)))
    (should (equal (ex5-withdraw a 30) 70))
    (should (eq (ex5-withdraw a 71) 'refused))
    (should (equal (slot-value a 'balance) 70))
    (should (equal (ex5-withdraw a 70) 0))))

;;; 05.el ends here
