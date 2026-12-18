;;; 06.el --- checks for 06-narrowing-widening.org  -*- lexical-binding: t -*-

(defconst ei-06--text "one\ntwo two\nthree\nfour four\nfive\nsix\n"
  "Six lines.  Line starts: 1 5 13 19 29 34; ends at 38.")

(defun ei-06--state ()
  "Point and the narrowing of the current buffer."
  (list :point (point) :narrowed-to (list (point-min) (point-max))))

(defmacro ei-06--keeps-state (what &rest body)
  "Run BODY; fail unless point and narrowing are unchanged.  Return BODY's value."
  (declare (indent 1))
  (let ((before (make-symbol "before")) (value (make-symbol "value")))
    `(let* ((,before (ei-06--state))
            (,value (progn ,@body)))
       (unless (equal (ei-06--state) ,before)
         (ei-fail "%s changed point or the narrowing: before %S, after %S (use save-excursion and save-restriction)"
                  ,what ,before (ei-06--state)))
       ,value)))

(defun ei-06--describe ()
  (if (and (= (point-min) 1) (= (point-max) (1+ (buffer-size))))
      (format "with point at %d, not narrowed" (point))
    (format "with point at %d, narrowed to %d-%d" (point) (point-min) (point-max))))

(defun ei-06--Describe ()
  (let ((s (ei-06--describe))) (concat (upcase (substring s 0 1)) (substring s 1))))

(ei-defcheck "6.1" "How much can you see?"
  (ei-need-function 'my-accessible-size)
  (with-temp-buffer
    (insert ei-06--text)
    (ei-expect "Not narrowed, (my-accessible-size)" (ei-call 'my-accessible-size) 37)
    (narrow-to-region 5 19)
    (ei-expect "Narrowed to 5-19, (my-accessible-size)" (ei-call 'my-accessible-size) 14)
    (narrow-to-region 7 7)
    (ei-expect "Narrowed to nothing at 7, (my-accessible-size)" (ei-call 'my-accessible-size) 0)))

(ei-defcheck "6.2" "Narrow to this line"
  (ei-need-function 'my-narrow-to-line)
  (unless (commandp 'my-narrow-to-line)
    (ei-fail "`my-narrow-to-line' should be a command: give it (interactive)"))
  (with-temp-buffer
    (insert ei-06--text)
    (dolist (case '((7 5 12) (5 5 12) (12 5 12) (1 1 4) (35 34 37) (38 38 38)))
      (widen)
      (goto-char (car case))
      (ei-call 'my-narrow-to-line)
      (ei-expect (format "With point at %d, the narrowed part" (car case))
                 (list (point-min) (point-max)) (cdr case))
      (ei-expect (format "With point at %d, point afterwards" (car case))
                 (point) (car case)))))

(ei-defcheck "6.3" "Count every line"
  (ei-need-function 'my-count-all-lines)
  (dolist (text (list ei-06--text "no newline\nat the end" ""))
    (with-temp-buffer
      (insert text)
      (let ((want (count-lines 1 (point-max))))
        (dolist (narrow '(nil (5 19) (13 13)))
          (widen)
          (when (and narrow (<= (cadr narrow) (point-max)))
            (apply #'narrow-to-region narrow))
          (goto-char (point-min))
          (let ((what (format "In a buffer of %d lines %s, (my-count-all-lines)"
                              want (ei-06--describe))))
            (ei-expect what (ei-06--keeps-state what (ei-call 'my-count-all-lines)) want)))))))

(ei-defcheck "6.4" "The real line number"
  (ei-need-function 'my-line-number)
  (with-temp-buffer
    (insert ei-06--text)
    (dolist (case '((nil 1 1) (nil 7 2) (nil 38 7) ((13 34) 13 3) ((13 34) 22 4)
                    ((13 34) 34 6) ((19 38) 30 5)))
      (widen)
      (when (car case) (apply #'narrow-to-region (car case)))
      (goto-char (nth 1 case))
      (let ((what (format "%s, (my-line-number)" (ei-06--Describe))))
        (ei-expect what (ei-06--keeps-state what (ei-call 'my-line-number)) (nth 2 case))))))

(ei-defcheck "6.5" "The first 60 characters"
  (ei-need-function 'my-show-start)
  (let* ((head "The quick brown fox jumps over the lazy dog; then it naps.!!")
         (long (concat head "#" (make-string 100 ?z) "\nThe second half.\n")))
    (unless (= (length head) 60) (error "Bad test text"))
    (dolist (case `((,long (90 140) 100 70 ,head)
                    (,long nil 30 10 ,head)
                    ("Short and sweet.\nTwo lines." (18 28) 20 19 "Short and sweet.\nTwo lines.")))
      (with-temp-buffer
        (insert (nth 0 case))
        (set-mark (nth 3 case))
        (when (nth 1 case) (apply #'narrow-to-region (nth 1 case)))
        (goto-char (nth 2 case))
        (let* ((what (format "%s, (my-show-start)" (ei-06--Describe)))
               (mark (mark t))
               (shown (ei-messages (ei-06--keeps-state what (ei-call 'my-show-start))))
               (all (mapconcat #'identity shown "\n"))
               (want (nth 4 case)))
          (unless shown (ei-fail "%s showed no message" what))
          (unless (string-search want all)
            (ei-fail "%s showed %S; it should show %S" what all want))
          (when (and (> (length (nth 0 case)) 60) (string-search "#" all))
            (ei-fail "%s showed more than the first 60 characters: %S" what all))
          (unless (equal (mark t) mark)
            (ei-fail "%s moved the mark from %s to %s" what mark (mark t))))))))

(ei-defcheck "6.6" "Search the whole buffer"
  (ei-need-function 'my-find-anywhere)
  (with-temp-buffer
    (insert ei-06--text)
    (dolist (case '((nil 1 "one" 1) (nil 20 "two" 5) ((19 38) 30 "two" 5)
                    ((19 38) 30 "four" 19) ((1 12) 3 "six" 34)
                    ((5 19) 10 "seven" nil) ((5 19) 10 "ix\nfo" nil)))
      (widen)
      (when (car case) (apply #'narrow-to-region (car case)))
      (goto-char (nth 1 case))
      (let ((what (format "%s, (my-find-anywhere %S)" (ei-06--Describe) (nth 2 case))))
        (ei-expect what (ei-06--keeps-state what (ei-call 'my-find-anywhere (nth 2 case)))
                   (nth 3 case))))))

;;; 06.el ends here
