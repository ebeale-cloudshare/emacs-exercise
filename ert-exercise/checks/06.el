;;; 06.el --- checks for 06-test-environment.org  -*- lexical-binding: t -*-

(require 'ert-x)

(defvar ex6-polite nil)

(course-deftest "ert" "6.1" "A test with its own buffer"
  (ert-course--forget 'ex6-count-test)
  (course-run)
  (course-need 'with-temp-buffer)
  (let ((count (lambda (limit)
                 (save-excursion
                   (goto-char (point-min))
                   (let ((n 0))
                     (while (and (< n limit) (search-forward "TODO" nil t))
                       (setq n (1+ n)))
                     n)))))
    (ert-course--mutation
     'ex6-count-test 'ex6-count-todos
     (lambda () (funcall count 1000))
     `(("counts only the first TODO" . ,(lambda () (funcall count 1)))
       ("counts only from point to the end"
        . ,(lambda () (save-excursion
                        (let ((n 0))
                          (while (search-forward "TODO" nil t) (setq n (1+ n)))
                          n))))))))

(course-deftest "ert" "6.2" "A test that owns its settings"
  (ert-course--forget 'ex6-greeting-test)
  (course-run)
  (let ((good (lambda () (if ex6-polite "Good day" "Hi"))))
    ;; The reader's session may have either value: the test must not care.
    (dolist (ex6-polite '(nil t))
      (ert-course--mutation
       'ex6-greeting-test 'ex6-greeting good
       `(("is never polite (check the t case)" . ,(lambda () "Hi"))
         ("is always polite (check the nil case)" . ,(lambda () "Good day"))
         ("gets it backwards" . ,(lambda () (if ex6-polite "Hi" "Good day"))))))))

(course-deftest "ert" "6.3" "Stubbing a slow function"
  (ert-course--forget 'ex6-title-test)
  (course-run)
  (cl-letf (((symbol-function 'ex6-fetch)
             (lambda (_) (error "ex6-fetch really ran: stub it with cl-letf"))))
    (let ((real (symbol-function 'ex6-fetch)))
      (ert-course--mutation
       'ex6-title-test 'ex6-title
       (lambda (id) (car (split-string (ex6-fetch id) "\n")))
       `(("returns the whole page" . ,(lambda (id) (ex6-fetch id)))
         ("returns the last line"
          . ,(lambda (id) (car (last (split-string (ex6-fetch id) "\n")))))
         ("ignores the id it was given (make your stub depend on the id)"
          . ,(lambda (_) (car (split-string (ex6-fetch 0) "\n"))))))
      (unless (eq (symbol-function 'ex6-fetch) real)
        (course-fail "Your test left ex6-fetch redefined: use cl-letf, which restores it")))))

(course-deftest "ert" "6.4" "A temporary file"
  (ert-course--forget 'ex6-lines-test)
  (course-run)
  (course-need 'ert-with-temp-file)
  (let ((good (lambda (file)
                (with-temp-buffer
                  (insert-file-contents file)
                  (count-lines (point-min) (point-max))))))
    (ert-course--mutation
     'ex6-lines-test 'ex6-lines good
     `(("is one too high" . ,(lambda (f) (1+ (funcall good f))))
       ("always says 1" . ,(lambda (_) 1))))))

;;; 06.el ends here
