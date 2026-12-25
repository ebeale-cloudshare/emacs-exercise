;;; 08.el --- checks for 08-batch-and-test-files.org  -*- lexical-binding: t -*-

(require 'ert-x)

(defun ert-08--emacs (&rest files)
  "Load FILES in a batch Emacs and run their tests; return the exit status."
  (apply #'call-process
         (expand-file-name invocation-name invocation-directory)
         nil nil nil "-Q" "-batch" "-l" "ert"
         (append (mapcan (lambda (f) (list "-l" f)) files)
                 (list "-f" "ert-run-tests-batch-and-exit"))))

(course-deftest "ert" "8.1" "Running a test file"
  (fmakunbound 'ex8-run-file)
  (course-run)
  (unless (fboundp 'ex8-run-file) (course-fail "Define a function named ex8-run-file"))
  (ert-with-temp-file good
    :suffix ".el"
    :text "(ert-deftest ex8-a () (should t))\n"
    (ert-with-temp-file bad
      :suffix ".el"
      :text "(ert-deftest ex8-b () (should nil))\n"
      (should (equal (ex8-run-file good) 0))
      (should (equal (ex8-run-file bad) 1)))))

(course-deftest "ert" "8.2" "A test file of your own"
  (makunbound 'ex8-test-source)
  (course-run)
  (unless (and (boundp 'ex8-test-source) (stringp (symbol-value 'ex8-test-source)))
    (course-fail "Set ex8-test-source to a string: the text of your test file"))
  (let ((source (symbol-value 'ex8-test-source)))
    (ert-with-temp-file tests
      :suffix ".el"
      :text source
      (cl-flet ((status (definition)
                  (ert-with-temp-file code
                    :suffix ".el"
                    :text (prin1-to-string definition)
                    (ert-08--emacs code tests))))
        (unless (eql (status '(defun ex8-inc (n) (+ n 1))) 0)
          (course-fail "Your test file does not pass with a correct ex8-inc"))
        (when (eql (status '(defun ex8-inc (n) n)) 0)
          (course-fail "Your test file still passes when ex8-inc returns N unchanged (does it define a test?)"))
        (when (eql (status '(defun ex8-inc (_) 2)) 0)
          (course-fail "Your test file still passes when ex8-inc always returns 2"))))))

(course-deftest "ert" "8.3" "An erts file"
  (makunbound 'ex8-erts)
  (course-run)
  (unless (and (boundp 'ex8-erts) (stringp (symbol-value 'ex8-erts)))
    (course-fail "Set ex8-erts to a string: the text of your erts file"))
  (ert-with-temp-file file
    :suffix ".erts"
    :text (symbol-value 'ex8-erts)
    (cl-flet ((run (transform)
                (let ((ert-debug-on-error nil))
                  (ert-run-test
                   (make-ert-test
                    :body (lambda () (ert-test-erts-file file transform)))))))
      (let* ((squeeze (lambda ()
                        (while (re-search-forward "  +" nil t)
                          (replace-match " "))))
             (result (run squeeze)))
        (unless (ert-test-passed-p result)
          (course-fail "Your erts file does not pass with a correct ex8-squeeze: check the =-= lines and the expected text"))
        (when (ert-test-passed-p (run #'ignore))
          (course-fail "Your erts file still passes when ex8-squeeze does nothing (is there a test with a run of spaces?)"))
        (when (ert-test-passed-p
               (run (lambda ()
                      (while (re-search-forward " +" nil t) (replace-match "")))))
          (course-fail "Your erts file still passes when ex8-squeeze deletes every space"))))))

;;; 08.el ends here
