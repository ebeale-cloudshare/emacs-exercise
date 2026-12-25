;;; 04.el --- checks for 04-selectors-and-tags.org  -*- lexical-binding: t -*-

(defconst ert-04--fixtures
  '((ex4-db-read-test ex4-fast)
    (ex4-db-write-test ex4-slow ex4-disk)
    (ex4-db-close-test)
    (ex4-ui-draw-test ex4-fast))
  "Tests the checks select from: (NAME TAGS...).")

(defun ert-04--define-fixtures ()
  "Define the fixture tests; return them as a list of test objects."
  (mapcar (lambda (spec)
            (ert-delete-test (car spec))
            (ert-set-test (car spec)
                          (make-ert-test :name (car spec) :tags (cdr spec)
                                         :body #'ignore))
            (ert-get-test (car spec)))
          ert-04--fixtures))

(defun ert-04--delete-fixtures ()
  (mapc (lambda (spec) (ert-delete-test (car spec))) ert-04--fixtures))

(defun ert-04--names (tests)
  (sort (mapcar (lambda (test) (symbol-name (ert-test-name test))) tests)
        #'string<))

(course-deftest "ert" "4.1" "A tagged test"
  (ert-course--forget 'ex4-add-test)
  (course-run)
  (ert-course--mutation
   'ex4-add-test 'ex4-add
   #'+
   `(("subtracts" . ,#'-)
     ("multiplies (try other numbers)" . ,#'*)))
  (unless (memq 'ex4-fast (ert-test-tags (ert-get-test 'ex4-add-test)))
    (course-fail "Give ex4-add-test the tag ex4-fast with :tags")))

(course-deftest "ert" "4.2" "Writing a selector"
  (let ((selector (course-run)))
    (unwind-protect
        (let* ((tests (ert-04--define-fixtures))
               (got (condition-case err
                        (ert-04--names (ert-select-tests selector tests))
                      (error (course-fail "That is not a selector ERT accepts: %s"
                                          (error-message-string err))))))
          (unless (equal got '("ex4-db-close-test" "ex4-db-read-test"))
            (course-fail "Your selector picks %S; it should pick ex4-db-close-test and ex4-db-read-test" got)))
      (ert-04--delete-fixtures))))

(course-deftest "ert" "4.3" "Listing tests by tag"
  (fmakunbound 'ex4-tagged)
  (course-run)
  (unless (fboundp 'ex4-tagged) (course-fail "Define a function named ex4-tagged"))
  (unwind-protect
      (progn
        (ert-04--define-fixtures)
        ;; Other tagged tests may exist: look only at the fixtures' names.
        (let ((pick (lambda (tag)
                      (seq-filter (lambda (name) (assq name ert-04--fixtures))
                                  (ex4-tagged tag)))))
          (should (equal (funcall pick 'ex4-disk) '(ex4-db-write-test)))
          (should (equal (funcall pick 'ex4-fast)
                         '(ex4-db-read-test ex4-ui-draw-test)))))
    (ert-04--delete-fixtures)))

;;; 04.el ends here
