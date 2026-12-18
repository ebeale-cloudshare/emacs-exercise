;;; 15.el --- checks for 15-readying-a-graph.org  -*- lexical-binding: t -*-

;; The chapter defines these too, with the same values.  Defining them
;; here makes them special, so the checks can bind them with `let'.
(defvar bars-symbol "*"
  "String that fills one cell of a bar in a graph.")
(defvar bars-blank " "
  "String for an empty cell in a graph.
It must be as wide as `bars-symbol'.")

(defun ei-15--ensure (pairs)
  "For each (FUNCTION . ID) in PAIRS, in order: if FUNCTION is not
defined yet, quietly run exercise ID's code, which should define it."
  (pcase-dolist (`(,fn . ,id) pairs)
    (unless (fboundp fn)
      (condition-case nil (ei-run id) (error nil)))))

(defun ei-15--normalize (text)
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

(defun ei-15--picture (numbers kind)
  "The graph of NUMBERS, as text.  KIND is `bars' or `line'."
  (let ((height (apply #'max numbers))
        rows)
    (dotimes (i height)
      (let ((row (- height i)))
        (push (mapconcat (lambda (n)
                           (if (if (eq kind 'bars) (>= n row) (= n row))
                               bars-symbol
                             bars-blank))
                         numbers "")
              rows)))
    (ei-15--normalize (string-join (nreverse rows) "\n"))))

(defun ei-15--draw (fn numbers &optional before)
  "What FN draws for NUMBERS in a fresh buffer holding BEFORE."
  (with-temp-buffer
    (when before (insert before))
    (ei-call fn numbers)
    (ei-15--normalize (buffer-string))))

(defun ei-15--expect-drawing (fn kind numbers &optional before)
  "Fail unless FN draws NUMBERS as a KIND graph (after text BEFORE)."
  (let ((got (ei-15--draw fn numbers before))
        (want (ei-15--normalize (concat (or before "")
                                        (ei-15--picture numbers kind)))))
    (unless (equal got want)
      (ei-fail "(%s '%S)%s%s drew:\n%s\nbut it should be:\n%s"
               fn numbers
               (if before " after a line of text" "")
               (if (equal bars-symbol "*") ""
                 (format " with bars-symbol %S and bars-blank %S"
                         bars-symbol bars-blank))
               got want))))

(defun ei-15--expect-column (fn kind height value)
  "Fail unless (FN HEIGHT VALUE) is the right KIND column."
  (let ((want (mapcar (lambda (i)
                        (let ((row (- height i)))
                          (if (if (eq kind 'bars) (<= row value) (= row value))
                              bars-symbol
                            bars-blank)))
                      (number-sequence 0 (1- height)))))
    (ei-expect (format "With bars-symbol %S and bars-blank %S, (%s %d %d)"
                       bars-symbol bars-blank fn height value)
               (ei-call fn height value) want)))

(ei-defcheck "15.1" "The tallest bar"
  (dolist (l '((3 9 4) (7) (1 2 3 4 6 4 3 5 7 6 5 2 3) (0 0)))
    (cl-progv '(heights) (list l)
      (ei-expect (format "With heights set to %S, your code" l) (ei-run) (apply #'max l)))))

(ei-defcheck "15.2" "One column"
  (ei-need-function 'my-graph-column)
  (ei-15--expect-column 'my-graph-column 'bars 5 3)
  (let ((bars-symbol "#") (bars-blank "."))
    (dolist (hv '((5 3) (4 4) (3 0) (1 1)))
      (ei-15--expect-column 'my-graph-column 'bars (car hv) (cadr hv)))))

(ei-defcheck "15.3" "Draw the bars"
  (ei-15--ensure '((my-graph-column . "15.2")))
  (ei-need-function 'my-bars-draw)
  (dolist (l '((1 2 3) (3 1 2) (1 2 3 4 6 4 3 5 7 6 5 2 3) (2) (0 2 0 1)))
    (ei-15--expect-drawing 'my-bars-draw 'bars l))
  (ei-15--expect-drawing 'my-bars-draw 'bars '(2 1 3) "A graph:\n")
  (let ((bars-symbol "##") (bars-blank ".."))
    (ei-15--expect-drawing 'my-bars-draw 'bars '(1 3 2))))

(ei-defcheck "15.4" "Draw the bars, recursively"
  (ei-15--ensure '((my-graph-column . "15.2")))
  (ei-need-function 'my-bars-draw-rec)
  (unless (fboundp 'my-bars-draw-rec-columns)
    (ei-fail "Your code should define a function named `my-bars-draw-rec-columns'"))
  (let* ((calls 0)
         (counter (lambda (f &rest args) (setq calls (1+ calls)) (apply f args))))
    (advice-add 'my-bars-draw-rec-columns :around counter)
    (unwind-protect
        (progn
          (dolist (l '((1 2 3) (3 2 5 6 7 5 3 4 6 4 3 2 1) (2)))
            (ei-15--expect-drawing 'my-bars-draw-rec 'bars l))
          (let ((bars-symbol "##") (bars-blank ".."))
            (ei-15--expect-drawing 'my-bars-draw-rec 'bars '(1 3 2)))
          (setq calls 0)
          (ei-15--draw 'my-bars-draw-rec '(1 2 3 4))
          (when (< calls 4)
            (ei-fail "Drawing 4 columns called my-bars-draw-rec-columns %d \
time%s: it should call itself once for each of the rest of the numbers"
                     calls (if (= calls 1) "" "s"))))
      (advice-remove 'my-bars-draw-rec-columns counter))))

(ei-defcheck "15.5" "A column for a line graph"
  (ei-need-function 'my-line-column)
  (ei-15--expect-column 'my-line-column 'line 5 3)
  (let ((bars-symbol "#") (bars-blank "."))
    (dolist (hv '((5 3) (4 4) (3 1) (3 0) (1 1)))
      (ei-15--expect-column 'my-line-column 'line (car hv) (cadr hv)))))

(ei-defcheck "15.6" "Draw a line graph"
  (ei-15--ensure '((my-line-column . "15.5")))
  (ei-need-function 'my-line-draw)
  (dolist (l '((1 3 2 4) (3 1 2) (1 2 3 4 6 4 3 5 7 6 5 2 3) (2) (2 0 1)))
    (ei-15--expect-drawing 'my-line-draw 'line l))
  (ei-15--expect-drawing 'my-line-draw 'line '(2 1 3) "A graph:\n")
  (let ((bars-symbol "##") (bars-blank ".."))
    (ei-15--expect-drawing 'my-line-draw 'line '(1 3 2))))

;;; 15.el ends here
