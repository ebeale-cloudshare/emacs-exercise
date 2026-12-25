;;; 07.el --- checks for 07-explanations-and-debugging.org  -*- lexical-binding: t -*-

(defun ert-07--run (body)
  "Run BODY, a function, as an anonymous ERT test; return the result."
  (let ((ert-debug-on-error nil))
    (ert-run-test (make-ert-test :body body))))

(defun ert-07--plist (result)
  "The property list of the failed `should' in RESULT."
  (cdr (cadr (ert-test-result-with-condition-condition result))))

(course-deftest "ert" "7.1" "An explainer of your own"
  (put 'ex7-near-p 'ert-explainer nil)
  (fmakunbound 'ex7-explain-near)
  (course-run)
  (unless (fboundp 'ex7-explain-near)
    (course-fail "Define a function named ex7-explain-near"))
  (unless (eq (get 'ex7-near-p 'ert-explainer) 'ex7-explain-near)
    (course-fail "Register it: (put 'ex7-near-p 'ert-explainer 'ex7-explain-near)"))
  (cl-letf (((symbol-function 'ex7-near-p)
             (lambda (a b) (< (abs (- a b)) 0.5))))
    (should-not (ex7-explain-near 1.0 1.25))
    (should (equal (ex7-explain-near 1.0 3.0) '(off-by 2.0)))
    (let ((result (ert-07--run (lambda () (should (ex7-near-p 5.0 2.0))))))
      (should (equal (plist-get (ert-07--plist result) :explanation)
                     '(off-by 3.0))))))

(course-deftest "ert" "7.2" "Saying which case failed"
  (ert-course--forget 'ex7-slug-test)
  (course-run)
  (course-need 'ert-info)
  (let ((good (lambda (s) (downcase (string-replace " " "-" s))))
        (first-space-only
         (lambda (s)
           (downcase (replace-regexp-in-string "\\` *[^ ]*\\( \\)" "-" s t t 1)))))
    (ert-course--mutation
     'ex7-slug-test 'ex7-slug good
     `(("replaces only the first space" . ,first-space-only)
       ("does not downcase" . ,(lambda (s) (string-replace " " "-" s)))))
    (let* ((result (ert-course--run-with 'ex7-slug-test 'ex7-slug first-space-only))
           (infos (mapcar (lambda (info)
                            (let ((m (cdr info)))
                              (format "%s" (if (functionp m) (funcall m) m))))
                          (ert-test-result-with-condition-infos result))))
      (unless (seq-some (lambda (m) (string-search "A B C" m)) infos)
        (course-fail "When the \"A B C\" case fails, the ert-info message should show that input")))))

(course-deftest "ert" "7.3" "Fetching the explanation"
  (fmakunbound 'ex7-why)
  (course-run)
  (unless (fboundp 'ex7-why) (course-fail "Define a function named ex7-why"))
  (unwind-protect
      (progn
        (ert-delete-test 'ex7-fixture-test)
        (ert-set-test 'ex7-fixture-test
                      (make-ert-test
                       :name 'ex7-fixture-test
                       :body (lambda () (should (equal (list 1 2 3) (list 1 9 3))))))
        (should (equal (ex7-why 'ex7-fixture-test)
                       '(list-elt 1 (different-atoms (2 "#x2" "?\C-b")
                                                     (9 "#x9" "?\t"))))))
    (ert-delete-test 'ex7-fixture-test)))

;;; 07.el ends here
