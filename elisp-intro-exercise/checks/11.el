;;; 11.el --- checks for 11-loops-recursion.org  -*- lexical-binding: t -*-

(defun ei-11--mentions (symbol tree)
  "Non-nil if SYMBOL appears anywhere in TREE."
  (cond ((eq tree symbol) t)
        ((consp tree) (or (ei-11--mentions symbol (car tree))
                          (ei-11--mentions symbol (cdr tree))))))

(defun ei-11--defuns ()
  "Alist (NAME . BODY) of the functions the exercise's code defines."
  (let (defs)
    (dolist (f (ei-forms) (nreverse defs))
      (when (and (consp f) (memq (car f) '(defun cl-defun defsubst))
                 (symbolp (nth 1 f)))
        (push (cons (nth 1 f) (nthcdr 3 f)) defs)))))

(defun ei-11--recursive-p (fn)
  "Non-nil if FN calls itself, or calls a function of the block that does."
  (let ((defs (ei-11--defuns)) (seen nil))
    (cl-labels ((rec (f)
                  (unless (memq f seen)
                    (push f seen)
                    (let ((body (cdr (assq f defs))))
                      (or (ei-11--mentions f body)
                          (cl-some (lambda (d)
                                     (and (ei-11--mentions (car d) body)
                                          (rec (car d))))
                                   defs))))))
      (rec fn))))

(defun ei-11--need-recursion (&rest fns)
  "Fail unless each of FNS is recursive and the code has no loops."
  (dolist (s '(while dolist dotimes cl-loop cl-dolist cl-dotimes
               mapc mapcar mapcan mapconcat apply number-sequence
               seq-reduce cl-reduce seq-filter seq-remove
               cl-remove-if cl-remove-if-not))
    (when (ei-uses s)
      (ei-fail "Do it with recursion: no `%s' this time" s)))
  (dolist (fn fns)
    (unless (ei-11--recursive-p fn)
      (ei-fail "`%s' should be recursive: it (or a helper) calls itself"
               fn))))

(defun ei-11--squares (n)
  (let ((total 0)) (dotimes (i n total) (setq total (+ total (* (1+ i) (1+ i)))))))

(defun ei-11--product (n)
  (let ((p 1)) (dotimes (i n p) (setq p (* p (1+ i))))))

(defun ei-11--try (fn reference inputs)
  "Compare FN with REFERENCE on each of INPUTS."
  (dolist (n inputs)
    (ei-expect (format "(%s %d)" fn n) (ei-call fn n) (funcall reference n))))

(ei-defcheck "11.1" "A triangle of squares"
  (ei-need-function 'my-square-triangle)
  (ei-need 'while)
  (ei-11--try 'my-square-triangle #'ei-11--squares '(1 2 3 4 10 0)))

(ei-defcheck "11.2" "A triangle that multiplies"
  (ei-need-function 'my-product-triangle)
  (ei-11--try 'my-product-triangle #'ei-11--product '(1 2 4 5 10)))

(ei-defcheck "11.3" "Total length with dolist"
  (ei-need-function 'my-total-length)
  (ei-need 'dolist)
  (ei-expect "(my-total-length '(\"ab\" \"cde\"))"
             (ei-call 'my-total-length '("ab" "cde")) 5)
  (ei-expect "(my-total-length '(\"hello\"))"
             (ei-call 'my-total-length '("hello")) 5)
  (ei-expect "(my-total-length '(\"\" \"x\" \"\"))"
             (ei-call 'my-total-length '("" "x" "")) 1)
  (ei-expect "(my-total-length nil)" (ei-call 'my-total-length nil) 0))

(ei-defcheck "11.4" "Both triangles, recursively"
  (ei-need-function 'my-square-triangle-r)
  (unless (fboundp 'my-product-triangle-r)
    (ei-fail "Define `my-product-triangle-r' too"))
  (ei-11--need-recursion 'my-square-triangle-r 'my-product-triangle-r)
  (ei-11--try 'my-square-triangle-r #'ei-11--squares '(1 2 3 4 10 0))
  (ei-11--try 'my-product-triangle-r #'ei-11--product '(1 2 4 5 10)))

(ei-defcheck "11.5" "Both triangles, with cond"
  (ei-need-function 'my-square-triangle-c)
  (unless (fboundp 'my-product-triangle-c)
    (ei-fail "Define `my-product-triangle-c' too"))
  (ei-need 'cond)
  (ei-11--need-recursion 'my-square-triangle-c 'my-product-triangle-c)
  (ei-11--try 'my-square-triangle-c #'ei-11--squares '(1 2 3 4 10 0))
  (ei-11--try 'my-product-triangle-c #'ei-11--product '(1 2 4 5 10 0)))

(ei-defcheck "11.6" "Keep the long words"
  (ei-need-function 'my-keep-long)
  (ei-11--need-recursion 'my-keep-long)
  (dolist (case '((("an" "apple" "is" "tasty") ("apple" "tasty"))
                  (("abcd" "abc") ("abcd"))
                  (("a" "bb" "ccc") nil)
                  (nil nil)
                  (("longer" "words" "only") ("longer" "words" "only"))))
    (ei-expect (format "(my-keep-long '%S)" (car case))
               (ei-call 'my-keep-long (car case)) (cadr case))))

(defun ei-11--index-test (before after)
  "Run `my-index-dfns' on BEFORE (point at -!-); expect AFTER."
  (let ((got (ei-with-text before
               (ei-call 'my-index-dfns)
               (buffer-string))))
    (unless (equal got after)
      (ei-fail "With point at -!- in:\n%s\nthe buffer became:\n%s\nbut should be:\n%s"
               before got after))))

(ei-defcheck "11.7" "Index the definitions in a paragraph"
  (ei-need-function 'my-index-dfns)
  (ei-11--index-test
   "@node Lists\n\nA @dfn{list} holds -!-@dfn{atoms}\nand other lists.\n\nMore @dfn{text}.\n"
   "@node Lists\n\n@cindex list\n@cindex atoms\nA @dfn{list} holds @dfn{atoms}\nand other lists.\n\nMore @dfn{text}.\n")
  ;; The first paragraph of the buffer; point on its last line.
  (ei-11--index-test
   "Each @dfn{symbol} has a name,\na value and a @dfn{function cell}.\nSee -!-below.\n\nNext @dfn{one}.\n"
   "@cindex symbol\n@cindex function cell\nEach @dfn{symbol} has a name,\na value and a @dfn{function cell}.\nSee below.\n\nNext @dfn{one}.\n")
  ;; The last paragraph, with point on its first line.
  (ei-11--index-test
   "First @dfn{one}.\n\nA @dfn{reg-!-ion} is between\npoint and mark.\n"
   "First @dfn{one}.\n\n@cindex region\nA @dfn{region} is between\npoint and mark.\n")
  ;; No @dfn: nothing changes.
  (ei-11--index-test
   "First @dfn{one}.\n\nNo defini-!-tions\nhere at all.\n\nLast @dfn{two}.\n"
   "First @dfn{one}.\n\nNo definitions\nhere at all.\n\nLast @dfn{two}.\n"))

;;; 11.el ends here
