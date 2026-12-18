;;; 10.el --- checks for 10-yanking.org  -*- lexical-binding: t -*-

(defmacro ei-10--with-kill-ring (ring &rest body)
  "Run BODY with a private kill ring holding a copy of RING.
The yank pointer is at its start; the clipboard is kept out of it."
  (declare (indent 1))
  `(let* ((kill-ring (copy-sequence ,ring))
          (kill-ring-yank-pointer kill-ring)
          (kill-ring-max 120)
          (interprogram-cut-function nil)
          (interprogram-paste-function nil)
          (save-interprogram-paste-before-kill nil)
          (kill-do-not-save-duplicates nil)
          (yank-pop-change-selection nil)
          (last-command nil)
          (this-command nil))
     ,@body))

(defconst ei-10--ring '("alpha" "bravo" "charlie" "delta")
  "The kill ring the checks use.")

(defconst ei-10--moves
  ;; (START N WANT): pointer at (nthcdr START ring), move N, get WANT.
  '((0 0 0) (0 1 1) (0 5 1) (0 -1 3) (2 0 2) (2 1 3) (2 2 0) (2 -3 3) (3 4 3))
  "Moves round `ei-10--ring' and where they end up.")

(ei-defcheck "10.1" "First to fourth"
  (ei-need 'nthcdr)
  (when (ei-uses 'nth)
    (ei-fail "Use `car' and `nthcdr' here, not `nth'"))
  (let ((forms (ei-forms)))
    (unless (= (length forms) 4)
      (ei-fail "Write four expressions, one for each element; you wrote %d" (length forms)))
    (dolist (list '((rose violet daisy buttercup lily) ("w" "x" "y" "z")))
      (cl-progv '(my-ring) (list list)
        (let ((i 0))
          (dolist (f forms)
            (let ((got (condition-case err (eval f t)
                         (error (ei-fail "%S signalled an error: %s" f (error-message-string err))))))
              (ei-expect (format "With my-ring = %S, expression %d" list (1+ i))
                         got (nth i list)))
            (setq i (1+ i))))))))

(ei-defcheck "10.2" "Room for more"
  (ei-need-function 'my-kill-ring-room)
  (pcase-dolist (`(,ring ,max ,want) '((("a" "b" "c") 10 7)
                                       (nil 120 120)
                                       (("a" "b" "c" "d") 4 0)
                                       (("a") 60 59)))
    (ei-10--with-kill-ring ring
      (let ((kill-ring-max max))
        (ei-expect (format "With %d kills and kill-ring-max %d, (my-kill-ring-room)"
                           (length ring) max)
                   (ei-call 'my-kill-ring-room) want)))))

(ei-defcheck "10.3" "Yank the second kill"
  (ei-need-function 'my-yank-second)
  (unless (commandp 'my-yank-second)
    (ei-fail "Make `my-yank-second' a command: add (interactive)"))
  (ei-10--with-kill-ring ei-10--ring
    (ei-with-text "Before -!- after"
      (ei-call 'my-yank-second)
      (ei-expect "In \"Before -!- after\", the buffer" (buffer-string) "Before bravo after")
      (ei-expect "Point after yanking" (point) 13)))
  (ei-10--with-kill-ring '("newest" "second newest")
    (ei-with-text "-!-"
      (ei-call 'my-yank-second)
      (ei-expect "With the kill ring (\"newest\" \"second newest\"), the buffer"
                 (buffer-string) "second newest"))))

(defun ei-10--test-moves (fn moving)
  "Check FN against `ei-10--moves'.  MOVING: FN should move the pointer."
  (pcase-dolist (`(,start ,n ,want) ei-10--moves)
    (ei-10--with-kill-ring ei-10--ring
      (setq kill-ring-yank-pointer (nthcdr start kill-ring))
      (let* ((before kill-ring-yank-pointer)
             (got (ei-call fn n))
             (what (format "With the kill ring %S and the pointer at %S, (%s %d)"
                           ei-10--ring (car before) fn n)))
        (ei-expect what got (nth want ei-10--ring))
        (if moving
            (unless (eq kill-ring-yank-pointer (nthcdr want kill-ring))
              (ei-fail "%s should leave the pointer at %S (a tail of the kill ring itself), but it is at %S"
                       what (nth want ei-10--ring) (car kill-ring-yank-pointer)))
          (unless (eq kill-ring-yank-pointer before)
            (ei-fail "%s moved the pointer; it should stay put" what)))
        (ei-expect "The kill ring itself afterwards" kill-ring ei-10--ring)))))

(ei-defcheck "10.4" "Peek around the ring"
  (ei-need-function 'my-peek-kill)
  (ei-10--test-moves 'my-peek-kill nil)
  (ei-10--with-kill-ring '("only")
    (ei-expect "With one kill, (my-peek-kill 3)" (ei-call 'my-peek-kill 3) "only")))

(ei-defcheck "10.5" "Rotate by hand"
  (when (ei-uses 'current-kill)
    (ei-fail "Do it without `current-kill': use `nthcdr' and `mod'"))
  (ei-need-function 'my-rotate-kill)
  (ei-10--test-moves 'my-rotate-kill t)
  (ei-10--with-kill-ring ei-10--ring
    (ei-call 'my-rotate-kill 1)
    (ei-call 'my-rotate-kill 1)
    (ei-expect "Rotating by 1 three times from the start returns" (ei-call 'my-rotate-kill 1) "delta")
    (ei-expect "and once more" (ei-call 'my-rotate-kill 1) "alpha"))
  (ei-10--with-kill-ring nil
    (unless (condition-case nil (progn (my-rotate-kill 1) nil) (error t))
      (ei-fail "With an empty kill ring, signal an error"))))

;;; 10.el ends here
