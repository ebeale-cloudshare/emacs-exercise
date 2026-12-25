;;; ert-course.el --- set up the ERT course  -*- lexical-binding: t -*-

;; Every chapter's #+PROPERTY line loads this file through the
;; :course-setup header argument.  The machinery is in
;; ../course-lib/course.el; the checks are in checks/NN.el.

(defvar ert-course-dir (file-name-directory (or load-file-name buffer-file-name))
  "The folder of the ERT course.")

(load (expand-file-name "../course-lib/course.el" ert-course-dir) nil t)
(course-define "ert" ert-course-dir)

;;;; Testing the reader's tests (mutation testing), used by checks/*.el

(defun ert-course--forget (&rest names)
  "Delete the ERT tests NAMES, so that only the reader's code defines them.
It also lets `ert-deftest' run again in batch, where redefining a
test is an error."
  (mapc #'ert-delete-test names))

(defun ert-course--run-with (test fn impl)
  "Run the reader's TEST with function FN temporarily defined as IMPL."
  (cl-letf (((symbol-function fn) impl))
    (course-run-test test)))

(defun ert-course--why (result)
  "A short reason why the reader's test did not pass, from its RESULT."
  (if (not (ert-test-result-with-condition-p result))
      "it did not finish"
    (let ((condition (ert-test-result-with-condition-condition result)))
      (cond ((ert-test-skipped-p result) "it was skipped")
            ((eq (car condition) 'ert-test-failed) (course--explain condition))
            (t (format "it signalled an error: %s"
                       (error-message-string condition)))))))

(defun ert-course--mutation (test fn correct mutants)
  "Fail unless TEST passes with CORRECT as FN and fails with every mutant.
MUTANTS is a list of (WHAT-IS-WRONG . FUNCTION)."
  (let ((result (ert-course--run-with test fn correct)))
    (unless (ert-test-passed-p result)
      (course-fail "`%s' does not pass against a correct `%s': %s"
                   test fn
                   (ert-course--why result))))
  (pcase-dolist (`(,bug . ,impl) mutants)
    (when (ert-test-passed-p (ert-course--run-with test fn impl))
      (course-fail "`%s' still passes when `%s' %s" test fn bug))))

(provide 'ert-course)

;;; ert-course.el ends here
