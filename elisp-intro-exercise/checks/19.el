;;; 19.el --- checks for 19-full-graph.org  -*- lexical-binding: t -*-

;; The chapter defines these too, with the same values.  Defining them
;; here makes them special, so the checks can bind them with `let'.
(defvar lgraph-symbol "*" "String that fills one cell of a bar.")
(defvar lgraph-blank " " "String for an empty cell; as wide as `lgraph-symbol'.")
(defvar lgraph-y-spacing 5 "Number of rows from one Y axis label to the next.")
(defvar lgraph-y-tic " - " "String that follows the number in a Y axis label.")
(defvar lgraph-x-spacing 5 "Number of columns from one X axis label to the next.")
(defvar lgraph-x-tic "|" "String that marks a column on the X axis.")

(defun ei-19--ensure (pairs)
  "For each (FUNCTION . ID) in PAIRS, in order: if FUNCTION is not
defined yet, quietly run exercise ID's code, which should define it."
  (pcase-dolist (`(,fn . ,id) pairs)
    (unless (fboundp fn)
      (condition-case nil (ei-run id) (error nil)))))

(defconst ei-19--earlier
  '((my-round-up . "19.2") (my-y-label . "19.3") (my-y-column . "19.4")
    (my-x-tic-line . "19.5") (my-x-number-line . "19.6"))
  "Functions from this chapter's exercises that later ones may use.")

(defun ei-19--settings ()
  "Describe the label variables, if they differ from the defaults."
  (let ((changed (seq-filter
                  (lambda (v) (not (equal (symbol-value (car v)) (cdr v))))
                  '((lgraph-y-spacing . 5) (lgraph-y-tic . " - ")
                    (lgraph-x-spacing . 5) (lgraph-x-tic . "|")))))
    (if changed
        (concat "With "
                (mapconcat (lambda (v) (format "%s %S" (car v) (symbol-value (car v))))
                           changed " and ")
                ", ")
      "")))

;;;; Reference versions, written differently from the chapter's.

(defun ei-19--round-up (n step)
  (* step (ceiling n step)))

(defun ei-19--y-label (number width)
  (let ((s (format "%d%s" number lgraph-y-tic)))
    (concat (make-string (max 0 (- width (length s))) ?\s) s)))

(defun ei-19--y-column (height width step)
  (mapcar (lambda (row)
            (if (or (= row 1) (zerop (% row lgraph-y-spacing)))
                (ei-19--y-label (* row step) width)
              (make-string width ?\s)))
          (number-sequence height 1 -1)))

(defun ei-19--x-line (count indent text-for)
  "An X axis line: TEXT-FOR gives the text for a labelled column."
  (let* ((last (ei-19--round-up count lgraph-x-spacing))
         (line (make-string (+ indent last 1) ?\s)))
    (dolist (col (number-sequence 1 last))
      (when (or (= col 1) (zerop (% col lgraph-x-spacing)))
        (let ((text (funcall text-for col)))
          (store-substring line (- (+ indent col) (length text)) text))))
    (string-trim-right line)))

(defun ei-19--graph (numbers vstep hstep)
  (let* ((height (ei-19--round-up (apply #'max numbers) lgraph-y-spacing))
         (width (length (format "%d%s" (* height vstep) lgraph-y-tic)))
         (labels (ei-19--y-column height width vstep))
         (rows (seq-map-indexed
                (lambda (label i)
                  (concat label
                          (mapconcat (lambda (n)
                                       (if (>= n (- height i)) lgraph-symbol lgraph-blank))
                                     numbers "")))
                labels)))
    (ei-19--normalize
     (string-join
      (append rows
              (list (ei-19--x-line (length numbers) width
                                   (lambda (_) lgraph-x-tic))
                    (ei-19--x-line (length numbers) width
                                   (lambda (c) (number-to-string (* c hstep))))))
      "\n"))))

(defun ei-19--normalize (text)
  "TEXT with tabs made spaces, no trailing whitespace on any line,
and no empty lines at the start or end."
  (let ((lines (with-temp-buffer
                 (insert text)
                 (untabify (point-min) (point-max))
                 (mapcar #'string-trim-right
                         (split-string (buffer-string) "\n")))))
    (while (and lines (string-empty-p (car lines))) (pop lines))
    (setq lines (reverse lines))
    (while (and lines (string-empty-p (car lines))) (pop lines))
    (string-join (reverse lines) "\n")))

;;;; Checks

(ei-defcheck "19.1" "Scale down"
  (ei-need-function 'my-scale)
  (ei-need 'mapcar)
  (let ((l (list 100 249 50)))
    (ei-expect "(my-scale '(100 249 50) 50)" (ei-call 'my-scale l 50) '(2 4 1))
    (unless (equal l '(100 249 50))
      (ei-fail "my-scale changed the list it was given; return a new one")))
  (ei-expect "(my-scale '(7 8 9) 2)" (ei-call 'my-scale (list 7 8 9) 2) '(3 4 4))
  (ei-expect "(my-scale '(537 1027 13) 50)" (ei-call 'my-scale (list 537 1027 13) 50)
             '(10 20 0))
  (ei-expect "(my-scale nil 5)" (ei-call 'my-scale nil 5) nil))

(ei-defcheck "19.2" "Round up"
  (ei-need-function 'my-round-up)
  (pcase-dolist (`(,n ,step) '((7 5) (10 5) (12 5) (1 5) (5 5) (3 1)
                               (20 10) (21 10) (0 5) (99 50)))
    (ei-expect (format "(my-round-up %d %d)" n step)
               (ei-call 'my-round-up n step) (ei-19--round-up n step))))

(ei-defcheck "19.3" "A Y axis label"
  (ei-need-function 'my-y-label)
  (dolist (tic '(" - " "|" " +-"))
    (let ((lgraph-y-tic tic))
      (pcase-dolist (`(,n ,w) '((5 5) (10 5) (1 6) (1000 7) (50 7) (7 4)))
        (when (>= w (length (format "%d%s" n tic)))
          (ei-expect (format "%s(my-y-label %d %d)" (ei-19--settings) n w)
                     (ei-call 'my-y-label n w) (ei-19--y-label n w)))))))

(ei-defcheck "19.4" "The Y axis column"
  (ei-19--ensure (seq-take ei-19--earlier 2))
  (ei-need-function 'my-y-column)
  (ei-expect "(my-y-column 5 4)" (ei-call 'my-y-column 5 4)
             '("5 - " "    " "    " "    " "1 - "))
  (ei-expect "(my-y-column 10 5)" (ei-call 'my-y-column 10 5) (ei-19--y-column 10 5 1))
  (ei-expect "(my-y-column 10 5 2)" (ei-call 'my-y-column 10 5 2) (ei-19--y-column 10 5 2))
  (ei-expect "(my-y-column 20 7 50)" (ei-call 'my-y-column 20 7 50)
             (ei-19--y-column 20 7 50))
  (let ((lgraph-y-spacing 2) (lgraph-y-tic "|"))
    (ei-expect (format "%s(my-y-column 4 2)" (ei-19--settings))
               (ei-call 'my-y-column 4 2) (ei-19--y-column 4 2 1))))

(defun ei-19--check-x-line (fn args want-fn)
  "Compare (FN ARGS...) with WANT-FN's line, ignoring trailing spaces."
  (let ((got (apply #'ei-call fn args))
        (want (apply want-fn args)))
    (unless (stringp got)
      (ei-fail "%s should return a string, not %S" fn got))
    (ei-expect (format "%s(%s%s)" (ei-19--settings) fn
                       (mapconcat (lambda (a) (format " %S" a)) args ""))
               (string-trim-right got) want)))

(ei-defcheck "19.5" "The tic line"
  (ei-19--ensure (seq-take ei-19--earlier 1))
  (ei-need-function 'my-x-tic-line)
  (let ((want (lambda (count indent &rest _)
                (ei-19--x-line count indent (lambda (_) lgraph-x-tic)))))
    (dolist (args '((13 2) (13 5) (16 5) (3 0) (5 0) (6 1) (31 7)))
      (ei-19--check-x-line 'my-x-tic-line args want))
    (let ((lgraph-x-spacing 2) (lgraph-x-tic "+"))
      (ei-19--check-x-line 'my-x-tic-line '(5 1) want))
    (let ((lgraph-x-spacing 4) (lgraph-x-tic "^"))
      (ei-19--check-x-line 'my-x-tic-line '(9 3) want))))

(ei-defcheck "19.6" "The number line"
  (ei-19--ensure (seq-take ei-19--earlier 1))
  (ei-need-function 'my-x-number-line)
  (let ((want (lambda (count indent &optional step)
                (ei-19--x-line count indent
                               (lambda (c) (number-to-string (* c (or step 1))))))))
    (ei-19--check-x-line 'my-x-number-line '(13 2) want)
    (ei-19--check-x-line 'my-x-number-line '(13 2 10) want)
    (dolist (args '((16 5) (3 0) (31 7 10) (20 3 2) (13 4 100)))
      (ei-19--check-x-line 'my-x-number-line args want))
    (let ((lgraph-x-spacing 3))
      (ei-19--check-x-line 'my-x-number-line '(7 2) want))))

(ei-defcheck "19.7" "The whole graph"
  (ei-19--ensure ei-19--earlier)
  (ei-need-function 'my-labeled-graph)
  (let ((indent-tabs-mode nil))
    (pcase-dolist (`(,numbers ,vstep ,hstep ,before)
                   '(((3 2 5 6 7 5 3 4 6 4 3 2 1) nil nil nil)
                     ((3 2 5 6 7 5 3 4 6 4 3 2 1) 2 nil nil)
                     ((1 2 3) nil nil nil)
                     ((5 1) nil nil nil)
                     ((12) nil nil nil)
                     ((10 20 19 15 11 9 6 5 4 3 3 2 2 1) 50 10 nil)
                     ((2 4 1) nil nil "A graph:\n")))
      (let ((got (with-temp-buffer
                   (when before (insert before))
                   (ei-call 'my-labeled-graph numbers vstep hstep)
                   (ei-19--normalize (buffer-string))))
            (want (ei-19--normalize
                   (concat (or before "")
                           (ei-19--graph numbers (or vstep 1) (or hstep 1))))))
        (unless (equal got want)
          (ei-fail "(my-labeled-graph '%S%s)%s drew:\n%s\nbut it should be:\n%s"
                   numbers
                   (cond (hstep (format " %S %S" vstep hstep))
                         (vstep (format " %S" vstep))
                         (t ""))
                   (if before " after a line of text" "")
                   got want))))))

;;; 19.el ends here
