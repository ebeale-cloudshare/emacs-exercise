;;; 07.el --- checks for 07-introspection.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body: `should' and `course-fail' fail it.

(defun eieio-07--forget (classes &optional functions)
  "Forget CLASSES and FUNCTIONS, so a check sees only the reader's code."
  (dolist (c classes)
    (when (find-class c nil) (setf (cl--find-class c) nil))
    (fmakunbound c)
    (fmakunbound (intern (format "%s-p" c))))
  (dolist (f functions)
    (fmakunbound f)
    ;; A generic function remembers its methods apart from its definition.
    (put f 'cl--generic nil)))

(defun eieio-07--need-classes (&rest classes)
  (dolist (c classes)
    (unless (find-class c nil)
      (course-fail "There is no class named %s: define it with defclass" c))))

(defun eieio-07--need-functions (&rest functions)
  (dolist (f functions)
    (unless (fboundp f) (course-fail "Define a function named %s" f))))

(defclass eieio-07--point () ((x :initarg :x) (y :initarg :y :initform 2)))
(defclass eieio-07--a () ())
(defclass eieio-07--b () ())
(defclass eieio-07--ab (eieio-07--a eieio-07--b) ())
(defclass eieio-07--pair () ((left :initarg :left) (right :initarg :right)))

(course-deftest "eieio" "7.1" "An object as an alist"
  (eieio-07--forget nil '(ex7-to-alist))
  (course-run)
  (eieio-07--need-functions 'ex7-to-alist)
  (should (equal (ex7-to-alist (eieio-07--point :x 1)) '((x . 1) (y . 2))))
  (should (equal (ex7-to-alist (eieio-07--point)) '((x . :unbound) (y . 2))))
  (should (equal (ex7-to-alist (eieio-07--pair :left 'l :right 'r))
                 '((left . l) (right . r)))))

(course-deftest "eieio" "7.2" "Forgetting a slot"
  (eieio-07--forget nil '(ex7-clear))
  (course-run)
  (eieio-07--need-functions 'ex7-clear)
  (let ((p (eieio-07--point :x 1)))
    (should (eq (ex7-clear p 'x) t))
    (should-not (slot-boundp p 'x))
    (should-not (ex7-clear p 'z))))

(course-deftest "eieio" "7.3" "Parent names"
  (eieio-07--forget nil '(ex7-parent-names))
  (course-run)
  (eieio-07--need-functions 'ex7-parent-names)
  (should (equal (ex7-parent-names 'eieio-07--ab) '(eieio-07--a eieio-07--b)))
  (should (equal (ex7-parent-names 'eieio-07--a) nil)))

(course-deftest "eieio" "7.4" "Swapping with with-slots"
  (eieio-07--forget nil '(ex7-swap))
  (course-run)
  (eieio-07--need-functions 'ex7-swap)
  (let ((p (eieio-07--pair :left 1 :right 2)))
    (ex7-swap p)
    (should (equal (list (slot-value p 'left) (slot-value p 'right)) '(2 1)))))

;;; 07.el ends here
