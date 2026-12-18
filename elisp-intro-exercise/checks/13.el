;;; 13.el --- checks for 13-counting-words.org  -*- lexical-binding: t -*-

(defun ei-13--mentions (symbol tree)
  "Non-nil if SYMBOL appears anywhere in TREE."
  (cond ((eq tree symbol) t)
        ((consp tree) (or (ei-13--mentions symbol (car tree))
                          (ei-13--mentions symbol (cdr tree))))))

(defun ei-13--recursive-p (fn)
  "Non-nil if FN calls itself, or calls a function of the block that does."
  (let ((defs (delq nil (mapcar (lambda (f)
                                  (and (consp f)
                                       (memq (car f) '(defun cl-defun defsubst))
                                       (symbolp (nth 1 f))
                                       (cons (nth 1 f) (nthcdr 3 f))))
                                (ei-forms))))
        (seen nil))
    (cl-labels ((rec (f)
                  (unless (memq f seen)
                    (push f seen)
                    (let ((body (cdr (assq f defs))))
                      (or (ei-13--mentions f body)
                          (cl-some (lambda (d)
                                     (and (ei-13--mentions (car d) body)
                                          (rec (car d))))
                                   defs))))))
      (rec fn))))

(defun ei-13--need-recursion (fn)
  "Fail unless FN is recursive and the code has no loops."
  (dolist (s '(while dolist dotimes cl-loop cl-dolist cl-dotimes
               mapc mapcar mapconcat how-many count-matches
               count-words count-words-region))
    (when (ei-uses s)
      (ei-fail "Do it with recursion: no `%s' this time" s)))
  (unless (ei-13--recursive-p fn)
    (ei-fail "`%s' should be recursive: it (or a helper) calls itself" fn)))

(defmacro ei-13--in-region (text &rest body)
  "Run BODY in a buffer holding TEXT, whose region is marked {like this}.
The braces are removed; BEG and END are bound to the region's ends.
Point is put elsewhere, and BODY fails if point has moved."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (goto-char (point-min))
     (search-forward "{")
     (replace-match "")
     (let ((beg (point)))
       (search-forward "}")
       (replace-match "")
       (let* ((end (point))
              (here (if (> beg (point-min)) (point-min) (point-max))))
         (goto-char here)
         (prog1 (progn ,@body)
           (unless (= (point) here)
             (ei-fail "In %S, your function moved point: use `save-excursion'"
                      ,text)))))))

(defun ei-13--counts (fn cases)
  "Call FN on each of CASES, a list of (TEXT WANT)."
  (pcase-dolist (`(,text ,want) cases)
    (let ((got (ei-13--in-region text (ei-call fn beg end))))
      (unless (equal got want)
        (ei-fail "In %S, the region in {braces} gave %S, expected %S"
                 text got want)))))

(defvar ei-13--word-cases
  '(("{one two three}" 3)
    ("{word}" 1)
    ("{   }one two" 0)
    ("one{   }two" 0)
    ("one two{   }" 0)
    ("{   one, two;  three!   }" 3)
    ("{alpha\nbeta\n\ngamma}\n" 3)
    ("abc{}" 0)))

(ei-defcheck "13.1" "Count words with while"
  (ei-need-function 'my-word-count)
  (ei-need 'while)
  (ei-13--counts 'my-word-count ei-13--word-cases))

(ei-defcheck "13.2" "Count words recursively"
  (ei-need-function 'my-word-count-r)
  (ei-13--need-recursion 'my-word-count-r)
  (ei-13--counts 'my-word-count-r ei-13--word-cases))

(ei-defcheck "13.3" "Say it properly"
  (ei-need-function 'my-word-count-command)
  (pcase-dolist (`(,text ,want ,unwanted)
                 '(("{one two three}" "\\b3 words\\b" nil)
                   ("x {word} y" "\\b1 word\\b" "\\b1 words\\b")
                   ("{   }one" "\\bno words\\b" nil)
                   ("one{   }" "\\bno words\\b" nil)))
    (let ((shown (ei-13--in-region text
                   (let ((here (point)))
                     (set-mark beg)
                     (goto-char end)
                     (prog1 (ei-messages
                              (ei-call-interactively 'my-word-count-command))
                       (goto-char here))))))
      (unless shown
        (ei-fail "With the region on {%s}, nothing was shown: use `message'"
                 text))
      (let ((last (car (last shown))))
        (unless (string-match-p want last)
          (ei-fail "In %S, with the region in {braces}, the message %S should say %S"
                   text last (replace-regexp-in-string "\\\\b" "" want)))
        (when (and unwanted (string-match-p unwanted last))
          (ei-fail "The message %S should say \"1 word\", not \"1 words\""
                   last))))))

(defvar ei-13--punctuation-cases
  '(("{Hi, there! Is it; ok: yes? No.}" 6)
    ("a.b{.c.}d." 2)
    ("{(a) - 'b' \"c\" [d] @e}" 0)
    ("{...}" 3)
    ("end.{   }" 0)
    ("{}" 0)
    ("one{, two;\nthree:}" 3)))

(ei-defcheck "13.4" "Count punctuation with while"
  (ei-need-function 'my-count-punctuation)
  (ei-need 'while)
  (ei-13--counts 'my-count-punctuation ei-13--punctuation-cases))

(ei-defcheck "13.5" "Count punctuation recursively"
  (ei-need-function 'my-count-punctuation-r)
  (ei-13--need-recursion 'my-count-punctuation-r)
  (ei-13--counts 'my-count-punctuation-r ei-13--punctuation-cases))

;;; 13.el ends here
