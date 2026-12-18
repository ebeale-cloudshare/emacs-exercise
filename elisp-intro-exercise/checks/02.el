;;; 02.el --- checks for 02-practicing-evaluation.org  -*- lexical-binding: t -*-

;; `ei-run' reads the exercise from the current buffer, so it only
;; works in the chapter's Org buffer.  These checks read the code there
;; first, then run it in buffers of their own with `ei-02--eval'.

(defun ei-02--eval (forms)
  "Evaluate FORMS, as `ei-run' does, in the current buffer."
  (when (null forms) (ei-fail "The block is empty: write your code in it first"))
  (let (value)
    (condition-case err
        (dolist (f forms value)
          (setq value (eval f t)))
      (ei-failure (signal (car err) (cdr err)))
      (error (ei-fail "Your code signalled an error: %s" (error-message-string err))))))

(defmacro ei-02--in-buffer (name &rest body)
  "Run BODY in a new buffer called NAME (or a variant), then kill it."
  (declare (indent 1))
  (let ((b (make-symbol "b")))
    `(let ((,b (generate-new-buffer ,name)))
       (unwind-protect
           (save-current-buffer (set-buffer ,b) ,@body)
         (kill-buffer ,b)))))

(ei-defcheck "2.1" "How long is the name?"
  (let ((forms (ei-forms)))
    (dolist (name '("*ei-a*" "ei-a-much-longer-buffer-name.txt"))
      (ei-02--in-buffer name
        (ei-expect (format "In a buffer named %s, your code" (buffer-name))
                   (ei-02--eval forms) (length (buffer-name)))))))

(ei-defcheck "2.2" "The buffer, not its name"
  (let ((forms (ei-forms)))
    (dolist (name '("*ei-one*" "*ei-two*"))
      (ei-02--in-buffer name
        (let ((got (ei-02--eval forms)))
          (when (stringp got)
            (ei-fail "Your code gave the string %S: that's a name.  Ask for the buffer itself" got))
          (unless (eq got (current-buffer))
            (ei-fail "In buffer %s, your code gave %S, not that buffer"
                     (buffer-name) got)))))))

(ei-defcheck "2.3" "Before and after point"
  (let ((forms (ei-forms)))
    (ei-with-text "abc-!-defgh"
      (ei-expect "With 3 characters before point and 5 after, your code"
                 (ei-02--eval forms) '(3 5)))
    (ei-with-text "-!-xyz"
      (ei-expect "At the start of \"xyz\", your code" (ei-02--eval forms) '(0 3)))
    (ei-with-text "0123456789abcdefghij"
      (narrow-to-region 6 16)
      (goto-char 9)
      (ei-expect "In a buffer narrowed to positions 6-16, at 9, your code"
                 (ei-02--eval forms) '(3 7)))))

(ei-defcheck "2.4" "Over there"
  (let ((forms (ei-forms)))
    (let ((notes (get-buffer-create "*ei-notes*"))
          (shown (window-buffer (selected-window))))
      (unwind-protect
          (dolist (text '("Some notes." "A few more notes, a bit longer."))
            (with-current-buffer notes (erase-buffer) (insert text))
            (ei-02--in-buffer "*ei-elsewhere*"
              (let ((got (ei-02--eval forms)))
                (unless (eq (window-buffer (selected-window)) shown)
                  (set-window-buffer (selected-window) shown)
                  (ei-fail "Your code changed the buffer shown in the window: use `set-buffer', not `switch-to-buffer'"))
                (unless (eq (current-buffer) notes)
                  (ei-fail "After your code, the current buffer is %s, not *ei-notes*: use `set-buffer'"
                           (buffer-name)))
                (ei-expect (format "With %S in *ei-notes*, your code" text)
                           got (length text)))))
        (kill-buffer notes)))))

(ei-defcheck "2.5" "Four facts about a buffer"
  (let ((forms (ei-forms)))
    (let* ((file (make-temp-file "ei-facts-" nil ".txt"
                                 "Line one.\nLine two is here.\nLine three.\nThe end.\n"))
           (buf (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer buf
            (goto-char 25)
            (ei-expect (format "In a buffer visiting %s, at position 25, your code" file)
                       (ei-02--eval forms)
                       (list (buffer-name) buffer-file-name (buffer-size) 25)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)
        (delete-file file)))
    (ei-02--in-buffer "*ei-no-file*"
      (insert "No file here.")
      (goto-char 4)
      (ei-expect "In a buffer with no file, at position 4, your code"
                 (ei-02--eval forms) (list (buffer-name) nil 13 4)))))

;;; 02.el ends here
