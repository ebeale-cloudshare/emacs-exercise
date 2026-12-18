;;; 17.el --- checks for 17-debugging.org  -*- lexical-binding: t -*-

(defun ei-17--target (x)
  "A function for Exercise 17.6 to turn `debug-on-entry' on and off for."
  x)

(ei-defcheck "17.1" "Fix the triangle"
  (fmakunbound 'my-debug-triangle)
  (ei-need-function 'my-debug-triangle)
  (dolist (c '((1 . 1) (4 . 10) (5 . 15) (0 . 0)))
    (ei-expect (format "(my-debug-triangle %d)" (car c))
               (ei-call 'my-debug-triangle (car c)) (cdr c))))

(ei-defcheck "17.2" "Off by one"
  (fmakunbound 'my-debug-sum-first)
  (ei-need-function 'my-debug-sum-first)
  (dolist (c '(((1 '(7 8 9)) . 7)
               ((3 '(1 2 3 4)) . 6)
               ((4 '(1 2 3 4)) . 10)
               ((10 '(1 2)) . 3)
               ((0 '(5 6)) . 0)
               ((2 nil) . 0)))
    (let ((args (list (car (car c)) (eval (cadr (car c)) t))))
      (ei-expect (format "(my-debug-sum-first %S '%S)" (car args) (cadr args))
                 (apply #'ei-call 'my-debug-sum-first args) (cdr c)))))

(ei-defcheck "17.3" "A breakpoint by hand"
  (fmakunbound 'my-debug-walk)
  (ei-need-function 'my-debug-walk)
  (dolist (c '(((1 2 3) . 6) ((5) . 5) (nil . 0) ((1 1 1 1) . 4)))
    (let ((stops 0) value)
      (cl-letf (((symbol-function 'debug)
                 (lambda (&rest _) (setq stops (1+ stops)) nil)))
        (setq value (ei-call 'my-debug-walk (car c))))
      (ei-expect (format "(my-debug-walk '%S)" (car c)) value (cdr c))
      (ei-expect (format "The number of times (my-debug-walk '%S) started the debugger"
                         (car c))
                 stops (length (car c))))))

(ei-defcheck "17.4" "Catch a division by zero"
  (fmakunbound 'my-debug-safe-div)
  (ei-need-function 'my-debug-safe-div)
  (ei-need 'condition-case)
  (dolist (c '(((7 2) . 3) ((6 3) . 2) ((1 0) . div-by-zero) ((0 0) . div-by-zero)
               ((5.0 2) . 2.5) ((1 x) . nil) (("6" 3) . nil)))
    (ei-expect (format "(my-debug-safe-div %S %S)" (car (car c)) (cadr (car c)))
               (apply #'ei-call 'my-debug-safe-div (car c)) (cdr c))))

(ei-defcheck "17.5" "Try and report"
  (fmakunbound 'my-debug-try)
  (ei-need-function 'my-debug-try)
  (cl-flet ((expected (fn &rest args)
              (condition-case err
                  (cons 'ok (apply fn args))
                (error (cons 'error (error-message-string err))))))
    (dolist (c (list (list #'+ 1 2)
                     (list #'list)
                     (list #'car 5)
                     (list #'error "Boom %d" 7)
                     (list #'/ 1 0)
                     (list #'ignore)))
      (ei-expect (format "(my-debug-try %S)" c)
                 (apply #'ei-call 'my-debug-try c)
                 (apply #'expected c)))))

(ei-defcheck "17.6" "Toggle debug-on-entry"
  (require 'debug)
  (fmakunbound 'my-debug-toggle-entry)
  (ei-need-function 'my-debug-toggle-entry)
  (unwind-protect
      (progn
        (cancel-debug-on-entry 'ei-17--target)
        (let ((r (ei-call 'my-debug-toggle-entry 'ei-17--target)))
          (unless (memq 'ei-17--target (debug--function-list))
            (ei-fail "When debug-on-entry was off, your function didn't turn it on"))
          (ei-expect "Turning it on, your function returned" r t))
        (let ((r (ei-call 'my-debug-toggle-entry 'ei-17--target)))
          (when (memq 'ei-17--target (debug--function-list))
            (ei-fail "When debug-on-entry was on, your function didn't turn it off"))
          (ei-expect "Turning it off, your function returned" r nil))
        (ei-call 'my-debug-toggle-entry 'ei-17--target)
        (unless (memq 'ei-17--target (debug--function-list))
          (ei-fail "The third call should turn it on again")))
    (cancel-debug-on-entry 'ei-17--target)))

;;; 17.el ends here
