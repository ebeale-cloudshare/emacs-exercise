;;; 07.el --- checks for 07-structures.org  -*- lexical-binding: t -*-

(defun cl-lib-07--forget (name &rest slots)
  "Forget the structure NAME with SLOTS, so only the reader's definition counts."
  (setf (cl--find-class name) nil)
  (dolist (f (append (list (format "make-%s" name) (format "copy-%s" name)
                           (format "%s" name) (format "%s-p" name))
                     (mapcar (lambda (s) (format "%s-%s" name s)) slots)))
    (fmakunbound (intern f))))

(defun cl-lib-07--need (name exercise)
  (unless (cl--find-class name)
    (course-fail "Do exercise %s first: there is no structure %s" exercise name)))

(course-deftest "cl-lib" "7.1" "An item"
  (cl-lib-07--forget 'ex7-item 'name 'price 'qty)
  (course-run)
  (unless (cl--find-class 'ex7-item)
    (course-fail "There is no structure named ex7-item: define it with cl-defstruct"))
  (let ((a (make-ex7-item))
        (b (make-ex7-item :name "tea" :price 3 :qty 4)))
    (should (equal (list (ex7-item-name a) (ex7-item-price a) (ex7-item-qty a)) '(nil 0 1)))
    (should (equal (list (ex7-item-name b) (ex7-item-price b) (ex7-item-qty b)) '("tea" 3 4)))))

(course-deftest "cl-lib" "7.2" "A vector by position"
  (cl-lib-07--forget 'ex7-vec 'x 'y)
  (course-run)
  (unless (cl--find-class 'ex7-vec)
    (course-fail "There is no structure named ex7-vec"))
  (unless (fboundp 'ex7-vec)
    (course-fail "There is no constructor named ex7-vec: use the :constructor option"))
  (let ((v (ex7-vec 2 5))
        (w (ex7-vec 3)))
    (should (ex7-vec-p v))
    (should (equal (list (ex7-vec-x v) (ex7-vec-y v)) '(2 5)))
    (should (equal (list (ex7-vec-x w) (ex7-vec-y w)) '(3 3)))))

(course-deftest "cl-lib" "7.3" "A perishable item"
  (cl-lib-07--need 'ex7-item "7.1")
  (cl-lib-07--forget 'ex7-perishable 'days)
  (course-run)
  (unless (cl--find-class 'ex7-perishable)
    (course-fail "There is no structure named ex7-perishable"))
  (let ((p (make-ex7-perishable :name "milk" :price 2)))
    (unless (ex7-item-p p)
      (course-fail "An ex7-perishable should also be an ex7-item: use :include"))
    (should (equal (list (ex7-item-name p) (ex7-item-qty p) (ex7-perishable-days p))
                   '("milk" 1 7)))))

(course-deftest "cl-lib" "7.4" "What is it worth?"
  (cl-lib-07--need 'ex7-item "7.1")
  (cl-lib-07--need 'ex7-perishable "7.3")
  (fmakunbound 'ex7-worth)
  (put 'ex7-worth 'cl--generic nil)
  (course-run)
  (unless (fboundp 'ex7-worth) (course-fail "Define methods named ex7-worth"))
  (should (equal (ex7-worth (make-ex7-item :price 3 :qty 4)) 12))
  (should (equal (ex7-worth (make-ex7-perishable :price 2 :qty 5)) 10))
  (should (equal (ex7-worth (make-ex7-perishable :price 2 :qty 5 :days 0)) 0)))

;;; 07.el ends here
