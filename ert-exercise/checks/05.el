;;; 05.el --- checks for 05-expected-failures-and-skipping.org  -*- lexical-binding: t -*-

(defvar ex5-offline nil)

(course-deftest "ert" "5.1" "Recording a known bug"
  (ert-course--forget 'ex5-half-test)
  (course-run)
  (let* ((buggy (ert-course--run-with 'ex5-half-test 'ex5-half
                                      (lambda (n) (/ n 2))))
         (fixed (ert-course--run-with 'ex5-half-test 'ex5-half
                                      (lambda (n) (/ n 2.0))))
         (test (ert-get-test 'ex5-half-test)))
    (unless (ert-test-result-type-p buggy :failed)
      (course-fail "Your test should fail against the buggy ex5-half: expect the right answer, 3.5"))
    (unless (ert-test-passed-p fixed)
      (course-fail "Your test should pass once ex5-half returns 3.5 for 7"))
    (unless (ert-test-result-expected-p test buggy)
      (course-fail "The failure is still unexpected: add :expected-result :failed"))))

(course-deftest "ert" "5.2" "Skipping without the tool"
  (ert-course--forget 'ex5-tool-test)
  (course-run)
  (cl-letf (((symbol-function 'ex5-tool-p) (lambda () nil)))
    (unless (ert-test-skipped-p
             (ert-course--run-with 'ex5-tool-test 'ex5-tool-version
                                   (lambda () (error "No tool"))))
      (course-fail "When (ex5-tool-p) is nil the test should be skipped: use skip-unless first")))
  (cl-letf (((symbol-function 'ex5-tool-p) (lambda () t)))
    (ert-course--mutation
     'ex5-tool-test 'ex5-tool-version
     (lambda () 2)
     `(("returns the wrong version" . ,(lambda () 1))))))

(course-deftest "ert" "5.3" "Skipping with a reason"
  (ert-course--forget 'ex5-ping-test)
  (course-run)
  (let* ((ex5-offline t)
         (result (ert-course--run-with 'ex5-ping-test 'ex5-ping
                                       (lambda () (error "No network")))))
    (unless (ert-test-skipped-p result)
      (course-fail "When ex5-offline is t the test should be skipped"))
    (unless (string-match-p "offline" (format "%S" (ert-test-result-with-condition-condition result)))
      (course-fail "Call ert-skip with a reason that contains the word offline")))
  (let ((ex5-offline nil))
    (ert-course--mutation
     'ex5-ping-test 'ex5-ping
     (lambda () "pong")
     `(("answers something else" . ,(lambda () "ping"))))))

;;; 05.el ends here
