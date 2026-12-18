;;; 09.el --- checks for 09-list-implementation.org  -*- lexical-binding: t -*-

(defun ei-09--quoted-lists (forms)
  "The quoted lists (\\='(...) forms with a cons inside) in FORMS."
  (let (found)
    (cl-labels ((walk (x)
                  (when (consp x)
                    (if (and (eq (car x) 'quote) (consp (cdr x)) (consp (cadr x)))
                        (push (cadr x) found)
                      (walk (car x))
                      (walk (cdr x))))))
      (walk forms))
    found))

(ei-defcheck "9.1" "A dotted pair"
  (ei-expect "Your expression" (ei-run) '(rose . thorn)))

(ei-defcheck "9.2" "Cell by cell"
  (ei-need 'cons)
  (when (ei-uses 'list)
    (ei-fail "Don't use `list': build each cell with `cons'"))
  (when (ei-09--quoted-lists (ei-forms))
    (ei-fail "Don't quote a list, like %S: quote only the symbols"
             (car (ei-09--quoted-lists (ei-forms)))))
  (ei-expect "Your expression" (ei-run) '(rose violet buttercup)))

(ei-defcheck "9.3" "Open the drawers"
  (ei-need-function 'my-drawers)
  (let ((both (make-symbol "both-drawers"))
        (empty (make-symbol "empty-drawers")))
    (set both 42)
    (fset both #'ignore)
    (pcase-dolist (`(,sym ,want) `((car ("car" nil t))
                                    (fill-column ("fill-column" t nil))
                                    (,both ("both-drawers" t t))
                                    (,empty ("empty-drawers" nil nil))))
      (ei-expect (format "(my-drawers '%s)" sym) (ei-call 'my-drawers sym) want))))

(ei-defcheck "9.4" "A fish among the flowers"
  (let* ((forms (ei-forms))
         (last (car (last forms))))
    (when (ei-uses (intern "..."))
      (ei-fail "Fill in every gap marked ... first"))
    (unless (and (consp last) (eq (car last) 'quote))
      (ei-fail "End with your prediction as a quoted list, like '(a b c d), not code that computes it"))
    (makunbound 'flowers)
    (makunbound 'more-flowers)
    (let ((prediction (ei-run)))
      (unless (and (boundp 'flowers) (boundp 'more-flowers))
        (ei-fail "Your code should set both `flowers' and `more-flowers'"))
      (let ((flowers (symbol-value 'flowers))
            (more (symbol-value 'more-flowers)))
        (unless (and (proper-list-p flowers) (= (length flowers) 2)
                     (eq (cadr flowers) 'buttercup))
          (ei-fail "flowers should be a two-element list ending in buttercup, but is %S" flowers))
        (when (eq (car flowers) 'violet)
          (ei-fail "flowers still starts with violet: set its car to a fish with `setcar'"))
        (unless (and (proper-list-p more) (= (length more) 4))
          (ei-fail "more-flowers should have four elements (two new ones on flowers), but is %S" more))
        (unless (eq (nthcdr 2 more) flowers)
          (ei-fail "more-flowers should be made by consing two flowers on to flowers itself, so they share cells"))
        (unless (equal prediction more)
          (ei-fail "You predicted %S, but more-flowers is %S.  Which cells do the two lists share?"
                   prediction more))))))

(ei-defcheck "9.5" "Change the second element"
  (ei-need-function 'my-set-second)
  (let* ((tail (list 'b 'c))
         (l (cons 'a tail))
         (got (ei-call 'my-set-second l 'x)))
    (ei-expect "(my-set-second '(a b c) 'x)" got '(a x c))
    (unless (eq got l)
      (ei-fail "Return the list you were given, changed, not a new one"))
    (unless (eq (car tail) 'x)
      (ei-fail "Change the list's own cells (with `setcar'), so lists sharing them see it too")))
  (let ((l (list 1 2)))
    (ei-call 'my-set-second l 20)
    (ei-expect "After (my-set-second L 20) with L = (1 2), L" l '(1 20))))

;;; 09.el ends here
