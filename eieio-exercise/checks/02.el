;;; 02.el --- checks for 02-slot-options.org  -*- lexical-binding: t -*-

;; Each check is an ERT test body: `should' and `course-fail' fail it.

(defun eieio-02--forget (classes &optional functions)
  "Forget CLASSES and FUNCTIONS, so a check sees only the reader's code."
  (dolist (c classes)
    (when (find-class c nil) (setf (cl--find-class c) nil))
    (fmakunbound c)
    (fmakunbound (intern (format "%s-p" c))))
  (dolist (f functions)
    (fmakunbound f)
    ;; A generic function remembers its methods apart from its definition.
    (put f 'cl--generic nil)))

(defun eieio-02--need-classes (&rest classes)
  (dolist (c classes)
    (unless (find-class c nil)
      (course-fail "There is no class named %s: define it with defclass" c))))

(defun eieio-02--need-functions (&rest functions)
  (dolist (f functions)
    (unless (fboundp f) (course-fail "Define a function named %s" f))))

(course-deftest "eieio" "2.1" "A checked account"
  (eieio-02--forget '(ex2-account) '(ex2-balance))
  (course-run)
  (eieio-02--need-classes 'ex2-account)
  (eieio-02--need-functions 'ex2-balance)
  (let ((a (make-instance 'ex2-account))
        (b (make-instance 'ex2-account :balance 40)))
    (should (equal (list (ex2-balance a) (ex2-balance b)) '(0 40)))
    (setf (ex2-balance a) 7)
    (should (equal (ex2-balance a) 7))
    (should-error (make-instance 'ex2-account :balance "lots") :type 'invalid-slot-type)
    (should-error (setf (ex2-balance a) 1.5) :type 'invalid-slot-type)))

(course-deftest "eieio" "2.2" "Numbered tickets"
  (eieio-02--forget '(ex2-ticket) '(ex2-ticket-number ex2-new-ticket))
  (course-run)
  (eieio-02--need-classes 'ex2-ticket)
  (eieio-02--need-functions 'ex2-new-ticket 'ex2-ticket-number)
  (let* ((a (ex2-new-ticket))
         (b (ex2-new-ticket)))
    (should (equal (list (ex2-ticket-number a) (ex2-ticket-number b)) '(1 2)))
    (unless (equal (oref-default 'ex2-ticket last) 2)
      (course-fail "The class's `last' slot should be 2 after two tickets"))
    (oset a last 10)
    (unless (equal (oref b last) 10)
      (course-fail "`last' should be shared by the class (:allocation :class)"))))

(course-deftest "eieio" "2.3" "A documented lamp"
  (eieio-02--forget '(ex2-lamp) '(ex2-lamp-on-p ex2-set-lamp))
  (course-run)
  (eieio-02--need-classes 'ex2-lamp)
  (eieio-02--need-functions 'ex2-lamp-on-p 'ex2-set-lamp)
  (let ((lamp (make-instance 'ex2-lamp)))
    (should-not (ex2-lamp-on-p lamp))
    (ex2-set-lamp lamp t)
    (should (eq (ex2-lamp-on-p lamp) t))
    (should-error (ex2-set-lamp lamp "on") :type 'invalid-slot-type))
  (let* ((slot (seq-find (lambda (s) (eq (eieio-slot-descriptor-name s) 'on))
                         (eieio-class-slots 'ex2-lamp)))
         (doc (and slot (alist-get :documentation (cl--slot-descriptor-props slot)))))
    (unless (and (stringp doc) (> (length doc) 0))
      (course-fail "Give the slot `on' a :documentation string"))))

;;; 02.el ends here
