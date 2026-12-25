;;; 09.el --- checks for 09-macros-and-declarations.org  -*- lexical-binding: t -*-

(defvar cl-lib-09--count 0)

(course-deftest "cl-lib" "9.1" "A counting loop"
  (fmakunbound 'ex9-for)
  (course-run)
  (unless (macrop 'ex9-for) (course-fail "Define a macro named ex9-for"))
  (should (equal (eval '(let (seen)
                          (ex9-for (i 2 5) (push i seen))
                          (nreverse seen))
                       t)
                 '(2 3 4 5)))
  (should (equal (eval '(let ((n 0))
                          (ex9-for (k 3 1) (setq n (1+ n)))
                          n)
                       t)
                 0))
  (setq cl-lib-09--count 0)
  (eval '(ex9-for (i 1 (progn (setq cl-lib-09--count (1+ cl-lib-09--count)) 3))
           (ignore i))
        t)
  (unless (= cl-lib-09--count 1)
    (course-fail "TO was evaluated %d times; it must be evaluated once" cl-lib-09--count)))

(course-deftest "cl-lib" "9.2" "A local shorthand"
  (fmakunbound 'ex9-page)
  (course-run)
  (unless (fboundp 'ex9-page) (course-fail "Define a function named ex9-page"))
  (course-need 'cl-macrolet)
  (should (equal (ex9-page "Hi" "there") "<h1>Hi</h1><p>there</p>")))

(course-deftest "cl-lib" "9.3" "A short name for a place"
  (fmakunbound 'ex9-score-up)
  (course-run)
  (unless (fboundp 'ex9-score-up) (course-fail "Define a function named ex9-score-up"))
  (course-need 'cl-symbol-macrolet)
  (let ((game (make-hash-table)))
    (should (equal (ex9-score-up game 5) 5))
    (should (equal (ex9-score-up game 3) 8))
    (should (equal (gethash 'score game) 8))))

;;; 09.el ends here
