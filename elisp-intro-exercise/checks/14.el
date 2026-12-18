;;; 14.el --- checks for 14-words-in-defun.org  -*- lexical-binding: t -*-

(defun ei-14--data (name)
  "The full name of NAME under the chapter's data/14 folder."
  (expand-file-name (concat "data/14/" name) ei-dir))

(defun ei-14--ensure (pairs)
  "For each (FUNCTION . ID) in PAIRS, in order: if FUNCTION is not
defined yet, quietly run exercise ID's code, which should define it."
  (pcase-dolist (`(,fn . ,id) pairs)
    (unless (fboundp fn)
      (condition-case nil (ei-run id) (error nil)))))

(defconst ei-14--earlier
  '((my-count-words-in-defun . "14.3")
    (my-lengths-in-file . "14.4")
    (my-lengths-in-files . "14.5")
    (my-el-files-below . "14.6")
    (my-defuns-per-range . "14.7"))
  "Functions from this chapter's exercises that later ones may use.")

(defconst ei-14--two-defuns
  "(defun multiply-by-seven (number)
  \"Multiply NUMBER by seven.\"
  (* 7 number))

(defun my-greeting (name)
  \"Return a greeting for NAME.\"
  (concat \"Hello, \" name))
"
  "Text with two definitions: 10 and 11 words and symbols.")

(defmacro ei-14--in-lisp (text &rest body)
  "Run BODY in a temp buffer holding TEXT, with Lisp syntax."
  (declare (indent 1))
  `(ei-with-text ,text
     (set-syntax-table emacs-lisp-mode-syntax-table)
     ,@body))

(ei-defcheck "14.1" "Join lists"
  (ei-need-function 'my-join-lists)
  (let* ((a (list 1 2)) (b (list 3)) (c (list 4 5))
         (lists (list a b nil c)))
    (ei-expect "(my-join-lists '((1 2) (3) () (4 5)))"
               (ei-call 'my-join-lists lists) '(1 2 3 4 5))
    (unless (and (equal a '(1 2)) (equal b '(3)) (equal c '(4 5)))
      (ei-fail "my-join-lists changed the lists it was given: use `append', \
not `nconc'")))
  (ei-expect "(my-join-lists '((a) (b c)))"
             (ei-call 'my-join-lists (list (list 'a) (list 'b 'c))) '(a b c))
  (ei-expect "(my-join-lists '(() ()))" (ei-call 'my-join-lists (list nil nil)) nil)
  (ei-expect "(my-join-lists nil)" (ei-call 'my-join-lists nil) nil))

(ei-defcheck "14.2" "Count the symbols in a string"
  (ei-need-function 'my-count-symbols)
  (pcase-dolist (`(,s ,n) `(("multiply-by-seven" 1)
                            ("(* 7 number)" 3)
                            ("Multiply NUMBER by seven." 4)
                            ("" 0)
                            ("  (setq   count (1+ count))  " 4)
                            (,(car (split-string ei-14--two-defuns "\n\n")) 10)))
    (ei-expect (format "(my-count-symbols %S)" s) (ei-call 'my-count-symbols s) n)))

(ei-defcheck "14.3" "Count the definition at point"
  (ei-need-function 'my-count-words-in-defun)
  (pcase-dolist (`(,where ,n ,what)
                 '(("(* 7" 10 "inside the first definition")
                   ("Multiply NUMBER" 10 "in the first definition's doc string")
                   ("(concat" 11 "inside the second definition")
                   ("my-greeting" 11 "just after \"(defun\" in the second one")))
    (ei-14--in-lisp ei-14--two-defuns
      (search-forward where)
      (goto-char (match-beginning 0))
      (ei-expect (format "With point %s, (my-count-words-in-defun)" what)
                 (ei-call 'my-count-words-in-defun) n))))

(ei-defcheck "14.4" "The lengths in a file"
  (ei-14--ensure (list (car ei-14--earlier)))
  (ei-need-function 'my-lengths-in-file)
  (pcase-dolist (`(,f ,want) '(("shapes.el" (16 16 24))
                               ("colors.el" (14 25))
                               ("more/counting.el" (16 9))
                               ("more/settings.el" nil)))
    (let* ((file (ei-14--data f))
           (open-before (get-file-buffer file))
           (here (current-buffer))
           (pos (point))
           (got (ei-call 'my-lengths-in-file file)))
      (ei-expect (format "(my-lengths-in-file \"data/14/%s\")" f) got want)
      (unless (and (eq (current-buffer) here) (= (point) pos))
        (ei-fail "my-lengths-in-file moved to another buffer or moved point: \
wrap the work in `save-excursion' or `with-temp-buffer'"))
      (when (and (not open-before) (get-file-buffer file))
        (kill-buffer (get-file-buffer file))
        (ei-fail "my-lengths-in-file left a buffer visiting %s: kill it \
when done, or read the file into a temporary buffer" f)))))

(ei-defcheck "14.5" "The lengths in many files"
  (ei-need-function 'my-lengths-in-files)
  (let* ((asked nil)
         (fake (lambda (file)
                 (let ((name (file-name-nondirectory file)))
                   (push name asked)
                   (copy-sequence
                    (cdr (assoc name '(("a.el" 1 2) ("b.el") ("c.el" 3 4 5)))))))))
    (cl-letf (((symbol-function 'my-lengths-in-file) fake))
      (ei-expect "With files a.el (1 2), b.el () and c.el (3 4 5), \
(my-lengths-in-files '(\"a.el\" \"b.el\" \"c.el\"))"
                 (ei-call 'my-lengths-in-files (list "a.el" "b.el" "c.el"))
                 '(1 2 3 4 5))
      (unless (equal (sort asked #'string<) '("a.el" "b.el" "c.el"))
        (ei-fail "my-lengths-in-files should call my-lengths-in-file once \
for each file; it asked for %S" (reverse asked)))
      (ei-expect "(my-lengths-in-files '(\"c.el\" \"a.el\"))"
                 (ei-call 'my-lengths-in-files (list "c.el" "a.el")) '(3 4 5 1 2))
      (ei-expect "(my-lengths-in-files nil)" (ei-call 'my-lengths-in-files nil) nil))))

(ei-defcheck "14.6" "Find the Lisp files"
  (ei-need-function 'my-el-files-below)
  (let ((top (ei-14--data "")))
    (dolist (case `((,(directory-file-name top)
                     "colors.el" "more/counting.el" "more/settings.el" "shapes.el")
                    (,(ei-14--data "more") "more/counting.el" "more/settings.el")))
      (let* ((dir (car case))
             (want (mapcar (lambda (f) (expand-file-name f top)) (cdr case)))
             (got (ei-call 'my-el-files-below dir)))
        (unless (and (listp got) (seq-every-p #'stringp got))
          (ei-fail "my-el-files-below should return a list of file names, \
not %S" got))
        (unless (seq-every-p #'file-name-absolute-p got)
          (ei-fail "Return full file names (directory-files and \
directory-files-and-attributes give them with a non-nil second argument); \
got %S" got))
        ;; Compare the names under data/14, to keep messages short.
        (ei-expect (format "(my-el-files-below \"%s\"), as names under \
data/14/, sorted,"
                           (file-relative-name dir ei-dir))
                   (sort (mapcar (lambda (f) (file-relative-name f top)) got)
                         #'string<)
                   (sort (mapcar (lambda (f) (file-relative-name f top)) want)
                         #'string<)))))
  (let ((empty (make-temp-file "ei-14-" t)))
    (unwind-protect
        (ei-expect "On an empty folder, my-el-files-below"
                   (ei-call 'my-el-files-below empty) nil)
      (delete-directory empty t))))

(ei-defcheck "14.7" "Count per band"
  (ei-need-function 'my-defuns-per-range)
  (pcase-dolist (`(,lengths ,tops ,want)
                 '(((5 10 15 25) (10 20) (1 2 1))
                   ((85 86 110 116 122 129 154 176 179 200 265 300 300)
                    (110 120 130 140 150 160 170 180 190 200)
                    (2 2 2 0 0 1 0 2 0 0 4))
                   (() (10 20) (0 0 0))
                   ((1 2 3) (10 20 30) (3 0 0 0))
                   ((50 60) (10 20) (0 0 2))
                   ((1 2 3) () (3))))
    (ei-expect (format "(my-defuns-per-range '%S '%S)" lengths tops)
               (ei-call 'my-defuns-per-range (copy-sequence lengths)
                        (copy-sequence tops))
               want)))

(ei-defcheck "14.8" "All together"
  (ei-14--ensure ei-14--earlier)
  (ei-need-function 'my-length-histogram)
  ;; The lengths under data/14 are 9 14 16 16 16 24 25.
  (pcase-dolist (`(,dir ,tops ,want) '(("" (10 20 30) (1 4 2 0))
                                       ("" (15) (2 5))
                                       ("more" (10 20) (1 1 0))))
    (ei-expect (format "(my-length-histogram \"data/14/%s\" '%S)" dir tops)
               (ei-call 'my-length-histogram
                        (directory-file-name (ei-14--data dir))
                        (copy-sequence tops))
               want)))

;;; 14.el ends here
