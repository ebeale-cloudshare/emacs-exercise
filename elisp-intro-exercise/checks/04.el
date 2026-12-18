;;; 04.el --- checks for 04-buffer-walk-through.org  -*- lexical-binding: t -*-

(defmacro ei-04--with-buffers (names &rest body)
  "Run BODY, then kill any buffers called NAMES (a list of strings)."
  (declare (indent 1))
  `(progn
     (dolist (n ,names) (when (get-buffer n) (kill-buffer n)))
     (unwind-protect (progn ,@body)
       (dolist (n ,names) (when (get-buffer n) (kill-buffer n))))))

(defun ei-04--fill (name text &optional pos)
  "Make a buffer called NAME holding TEXT, with point at POS (or 1)."
  (with-current-buffer (get-buffer-create name)
    (erase-buffer)
    (insert text)
    (goto-char (or pos 1))
    (current-buffer)))

(ei-defcheck "4.1" "A simplified end-of-buffer"
  (ei-need-function 'my-simplified-end-of-buffer)
  (unless (commandp 'my-simplified-end-of-buffer)
    (ei-fail "`my-simplified-end-of-buffer' isn't a command: add (interactive)"))
  (ei-with-text "Some text-!- and some more."
    (ei-call-interactively 'my-simplified-end-of-buffer)
    (ei-expect "Point after M-x my-simplified-end-of-buffer" (point) (point-max))
    (ei-expect "The mark (where point was before)" (mark t) 10))
  (ei-with-text "0123456789abcdefghij"
    (narrow-to-region 3 10)
    (goto-char 5)
    (ei-call-interactively 'my-simplified-end-of-buffer)
    (ei-expect "In a buffer narrowed to 3-10, point" (point) 10)
    (ei-expect "In a buffer narrowed to 3-10, the mark" (mark t) 5)))

(ei-defcheck "4.2" "Is there such a buffer?"
  (ei-need-function 'my-report-buffer)
  (ei-need 'get-buffer)
  (ei-04--with-buffers '("*ei-here*" "*ei-also-here*" "*ei-not-here*" "*ei-nowhere*")
    (get-buffer-create "*ei-here*")
    (get-buffer-create "*ei-also-here*")
    (let (seen)
      (pcase-dolist (`(,name ,exists) '(("*ei-here*" t) ("*ei-not-here*" nil)
                                        ("*ei-also-here*" t) ("*ei-nowhere*" nil)))
        (let* ((msgs (ei-messages (ei-call 'my-report-buffer name)))
               (msg (car (last msgs))))
          (unless msg
            (ei-fail "(my-report-buffer %S) showed no message" name))
          (unless (string-search name msg)
            (ei-fail "(my-report-buffer %S) showed %S, which doesn't name the buffer" name msg))
          (when (and (not exists) (get-buffer name))
            (ei-fail "(my-report-buffer %S) created the buffer: use `get-buffer', not `get-buffer-create'" name))
          (push (cons exists (string-replace name "NAME" msg)) seen)))
      (when (equal (cdr (assq t seen)) (cdr (assq nil seen)))
        (ei-fail "The message is the same whether the buffer exists or not: %S"
                 (cdr (assq t seen)))))))

(ei-defcheck "4.3" "The size of another buffer"
  (ei-need-function 'my-size-of-buffer)
  (ei-04--with-buffers '("*ei-sized*")
    (dolist (text '("Twelve chars" "A rather longer piece of text."))
      (let ((other (ei-04--fill "*ei-sized*" text 5)))
        (dolist (arg (list "*ei-sized*" other))
          (ei-with-text "Here we -!-are."
            (let ((here (current-buffer)))
              (ei-expect (format "With %S in *ei-sized*, (my-size-of-buffer %S)" text arg)
                         (ei-call 'my-size-of-buffer arg) (length text))
              (unless (eq (current-buffer) here)
                (ei-fail "After (my-size-of-buffer %S), the current buffer changed to %s: use `save-excursion'"
                         arg (buffer-name)))
              (ei-expect "Point, afterwards," (point) 9))))))))

(defun ei-04--check-append (call)
  "Check `my-append-region'; CALL is a function (BUFFER START END)."
  (ei-04--with-buffers '("*ei-target*" "*ei-new-target*")
    (let ((target (ei-04--fill "*ei-target*" "Target: " 1)))
      (ei-with-text "0123456789-!-abcdef"
        (let ((here (current-buffer)))
          (funcall call "*ei-target*" 3 7)
          (ei-expect "*ei-target* held \"Target: \", with point at its start; copying 3-7 of \"0123456789abcdef\" made it"
                     (with-current-buffer target (buffer-string)) "Target: 2345")
          (unless (eq (current-buffer) here)
            (ei-fail "The current buffer changed to %s: come back with `save-excursion'" (buffer-name)))
          (ei-expect "Point in the buffer you copied from" (point) 11)
          (funcall call target 11 13)
          (ei-expect "Copying 11-13 too (passing the buffer itself) made it"
                     (with-current-buffer target (buffer-string)) "Target: 2345ab")
          (funcall call "*ei-new-target*" 1 4)
          (ei-expect "Copying 1-3 to *ei-new-target*, which didn't exist, made it"
                     (and (get-buffer "*ei-new-target*")
                          (with-current-buffer "*ei-new-target*" (buffer-string)))
                     "012"))))))

(ei-defcheck "4.4" "Append at the end"
  (ei-need-function 'my-append-region)
  (ei-04--check-append (lambda (buffer start end) (ei-call 'my-append-region buffer start end))))

(ei-defcheck "4.5" "Append at the end, as a command"
  (ei-need-function 'my-append-region)
  (unless (commandp 'my-append-region)
    (ei-fail "`my-append-region' isn't a command: add an (interactive ...) form"))
  (ei-04--check-append
   (lambda (buffer start end)
     (let ((read-buffer-function
            (lambda (&rest _) (if (bufferp buffer) (buffer-name buffer) buffer))))
       (save-excursion
         (set-mark start)
         (goto-char end)
         (ei-call-interactively 'my-append-region))))))

;;; 04.el ends here
