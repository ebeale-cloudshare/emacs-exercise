;;; 08.el --- checks for 08-base-classes.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body: `should' and `course-fail' fail it.

(defun eieio-08--forget (classes &optional functions)
  "Forget CLASSES and FUNCTIONS, so a check sees only the reader's code."
  (dolist (c classes)
    (when (find-class c nil) (setf (cl--find-class c) nil))
    (fmakunbound c)
    (fmakunbound (intern (format "%s-p" c))))
  (dolist (f functions)
    (fmakunbound f)
    ;; A generic function remembers its methods apart from its definition.
    (put f 'cl--generic nil)))

(defun eieio-08--need-classes (&rest classes)
  (dolist (c classes)
    (unless (find-class c nil)
      (course-fail "There is no class named %s: define it with defclass" c))))

(defun eieio-08--need-functions (&rest functions)
  (dolist (f functions)
    (unless (fboundp f) (course-fail "Define a function named %s" f))))

(require 'eieio-base)
(defvar ex8-tasks)

(course-deftest "eieio" "8.1" "Tracked tasks"
  (eieio-08--forget '(ex8-task))
  (makunbound 'ex8-tasks)
  (course-run)
  (eieio-08--need-classes 'ex8-task)
  (unless (boundp 'ex8-tasks) (course-fail "Define the variable ex8-tasks with defvar"))
  (setq ex8-tasks nil)
  (let ((a (make-instance 'ex8-task :title "a"))
        (b (make-instance 'ex8-task :title "b")))
    (unless (and (memq a ex8-tasks) (memq b ex8-tasks) (= (length ex8-tasks) 2))
      (course-fail "New tasks should be collected in ex8-tasks"))))

(course-deftest "eieio" "8.2" "One set of settings"
  (eieio-08--forget '(ex8-settings))
  (course-run)
  (eieio-08--need-classes 'ex8-settings)
  ;; Your code may already have made the object: start from none.
  (let ((made (make-instance 'ex8-settings)))
    (unless (eq made (make-instance 'ex8-settings :theme "dark"))
      (course-fail "Two calls to make-instance should give the same object"))
    (should (member (slot-value made 'theme) '("light" "dark")))))

(course-deftest "eieio" "8.3" "Saving a note"
  (eieio-08--forget '(ex8-note) '(ex8-save-note ex8-load-note))
  (course-run)
  (eieio-08--need-classes 'ex8-note)
  (eieio-08--need-functions 'ex8-save-note 'ex8-load-note)
  (let ((file (make-temp-file "eieio-course-")))
    (unwind-protect
        (progn
          (ex8-save-note (make-instance 'ex8-note :text "buy tea") file)
          (when (zerop (file-attribute-size (file-attributes file)))
            (course-fail "Nothing was written to the file"))
          (let ((note (ex8-load-note file)))
            (should (cl-typep note 'ex8-note))
            (should (equal (slot-value note 'text) "buy tea"))))
      (delete-file file))))

(course-deftest "eieio" "8.4" "Styles that borrow"
  (eieio-08--forget '(ex8-style) '(ex8-bigger))
  (course-run)
  (eieio-08--need-classes 'ex8-style)
  (eieio-08--need-functions 'ex8-bigger)
  (let* ((base (make-instance 'ex8-style :colour "red" :size 10))
         (big (ex8-bigger base)))
    (should-not (eq base big))
    (should (equal (slot-value big 'size) 12))
    (should (equal (slot-value base 'size) 10))
    (slot-makeunbound base 'size)
    (should (equal (slot-value big 'size) 12))
    (setf (slot-value base 'colour) "blue")
    (unless (equal (slot-value big 'colour) "blue")
      (course-fail "Changing the parent's colour should show in the child"))))

;;; 08.el ends here
