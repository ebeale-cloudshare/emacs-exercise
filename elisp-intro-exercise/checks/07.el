;;; 07.el --- checks for 07-car-cdr-cons.org  -*- lexical-binding: t -*-

(defun ei-07--count (symbol forms)
  "How many times SYMBOL appears in FORMS."
  (cond ((eq forms symbol) 1)
        ((consp forms) (+ (ei-07--count symbol (car forms))
                          (ei-07--count symbol (cdr forms))))
        (t 0)))

(defun ei-07--quoted-data-p (forms)
  "Non-nil if FORMS quote a non-empty list."
  (cond ((and (consp forms) (memq (car forms) '(quote \`))
              (consp (cadr forms)))
         t)
        ((consp forms) (or (ei-07--quoted-data-p (car forms))
                           (ei-07--quoted-data-p (cdr forms))))))

(defun ei-07--fresh-birds (list)
  "Set the global `birds' to LIST; return LIST."
  (set 'birds list))

(ei-defcheck "7.1" "The second element"
  (ei-need-function 'my-second)
  (dolist (case '(((a b c) . b) ((a (b c) d) . (b c)) ((a nil c) . nil) ((a) . nil) (nil . nil)))
    (ei-expect (format "(my-second '%S)" (car case)) (ei-call 'my-second (car case)) (cdr case))))

(ei-defcheck "7.2" "Four birds"
  (ei-07--fresh-birds nil)
  (ei-run)
  (let ((birds (symbol-value 'birds))
        (forms (ei-forms)))
    (unless (and (proper-list-p birds) (= (length birds) 4))
      (ei-fail "`birds' is %S: it should be a list of four birds" birds))
    (unless (and (cl-every #'symbolp birds) (= (length (delete-dups (copy-sequence birds))) 4))
      (ei-fail "`birds' is %S: use four different symbols, one per bird" birds))
    (when (ei-07--quoted-data-p forms)
      (ei-fail "Build the list with `cons' only, starting from (): no quoted lists"))
    (when (< (ei-07--count 'cons forms) 4)
      (ei-fail "Use `cons' once for each bird, four times in all"))))

(ei-defcheck "7.3" "A list consed onto itself"
  (ei-need-function 'my-cons-onto-itself)
  (dolist (list (list (list 'a 'b) (list 'robin 'wren 'jay 'owl) nil))
    (let ((got (ei-call 'my-cons-onto-itself list)))
      (ei-expect (format "(my-cons-onto-itself '%S)" list) got (cons (copy-sequence list) (copy-sequence list)))
      (unless (and (eq (car got) list) (eq (cdr got) list))
        (ei-fail "(my-cons-onto-itself '%S) should use the list itself, not a copy" list)))))

(ei-defcheck "7.4" "A fish among the birds"
  (let ((original (ei-07--fresh-birds (list 'robin 'wren 'jay 'owl))))
    (ei-run)
    (let ((birds (symbol-value 'birds)))
      (unless (eq birds original)
        (ei-fail "`birds' now holds a different list (%S): change the list itself, with `setcar'" birds))
      (when (memq (car birds) '(robin wren jay owl))
        (ei-fail "The first element is still %S, a bird: replace it with a fish" (car birds)))
      (unless (and (car birds) (symbolp (car birds)))
        (ei-fail "The first element is %S: make it a fish, a symbol like `trout'" (car birds)))
      (ei-expect "The rest of `birds'" (cdr birds) '(wren jay owl)))))

(ei-defcheck "7.5" "More fish"
  (let* ((original (ei-07--fresh-birds (list 'trout 'wren 'jay 'owl))))
    (ei-run)
    (let ((birds (symbol-value 'birds)))
      (unless (eq birds original)
        (ei-fail "`birds' now holds a different list (%S): change the list itself, with `setcdr'" birds))
      (ei-expect "The first element of `birds'" (car birds) 'trout)
      (let ((rest (cdr birds)))
        (unless (and (consp rest) (proper-list-p rest) (cl-every #'symbolp rest))
          (ei-fail "The rest of `birds' is %S: make it a list of fish (symbols)" rest))
        (when (cl-some (lambda (s) (memq s '(wren jay owl nil trout))) rest)
          (ei-fail "The rest of `birds' is %S: it should hold only other fish, no birds" rest))))))

(ei-defcheck "7.6" "The last element"
  (ei-need-function 'my-last)
  (dolist (case '(((a b c) . c) ((a) . a) ((a b (c d)) . (c d)) ((a b nil) . nil) (nil . nil)))
    (ei-expect (format "(my-last '%S)" (car case)) (ei-call 'my-last (car case)) (cdr case))))

(ei-defcheck "7.7" "Change the last element"
  (ei-need-function 'my-set-last)
  (dolist (case '(((a b c) . (a b z)) ((a) . (z)) ((a b) . (a z))))
    (let* ((list (copy-sequence (car case)))
           (got (ei-call 'my-set-last list 'z)))
      (unless (equal list (cdr case))
        (ei-fail "After (my-set-last LIST 'z) on a list %S, LIST is %S: change LIST itself, in place"
                 (car case) list))
      (unless (eq got list)
        (ei-fail "(my-set-last LIST 'z) returned %S: return LIST itself" got)))))

;;; 07.el ends here
