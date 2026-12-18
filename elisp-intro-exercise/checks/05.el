;;; 05.el --- checks for 05-more-complex.org  -*- lexical-binding: t -*-

(defmacro ei-05--with-buffers (names &rest body)
  "Bind each of NAMES to a fresh buffer, run BODY, kill the buffers."
  (declare (indent 1))
  `(let ,(mapcar (lambda (n) `(,n (generate-new-buffer ,(format " *ei-05 %s*" n)))) names)
     (unwind-protect (progn ,@body)
       ,@(mapcar (lambda (n) `(when (buffer-live-p ,n) (kill-buffer ,n))) names))))

(ei-defcheck "5.1" "A default with or"
  (ei-need-function 'my-label)
  (ei-expect "(my-label \"Ada\")" (ei-call 'my-label "Ada") "Ada")
  (ei-expect "(my-label nil)" (ei-call 'my-label nil) "anonymous")
  (ei-expect "(my-label 'zebra)" (ei-call 'my-label 'zebra) 'zebra)
  (ei-need 'or))

(ei-defcheck "5.2" "A buffer, not a name"
  (ei-need-function 'my-ensure-buffer)
  (ei-05--with-buffers (buf)
    (unless (eq (ei-call 'my-ensure-buffer buf) buf)
      (ei-fail "Given a buffer, return that same buffer"))
    (unless (eq (ei-call 'my-ensure-buffer (buffer-name buf)) buf)
      (ei-fail "Given the name %S, return the buffer itself (try `get-buffer')"
               (buffer-name buf)))
    (ei-expect "(my-ensure-buffer \"no such buffer, surely\")"
               (ei-call 'my-ensure-buffer "no such buffer, surely") nil)))

(ei-defcheck "5.3" "An optional argument"
  (ei-need-function 'my-greeting)
  (ei-expect "(my-greeting \"Ada\")" (ei-call 'my-greeting "Ada") "Hello, Ada!")
  (let ((got (condition-case err (funcall 'my-greeting)
               (wrong-number-of-arguments
                (ei-fail "(my-greeting) needs to work with no argument: use &optional"))
               (error (ei-fail "(my-greeting) signalled an error: %s"
                               (error-message-string err))))))
    (ei-expect "(my-greeting)" got "Hello, world!")))

(ei-defcheck "5.4" "Copy, replacing"
  (ei-need-function 'my-copy-to-buffer)
  (ei-05--with-buffers (source target)
    (with-current-buffer target (insert "old text that must go"))
    (with-current-buffer source
      (insert "Hello, wonderful world")
      (goto-char 5)
      (ei-call 'my-copy-to-buffer target 8 17)
      (unless (eq (current-buffer) source)
        (ei-fail "Afterwards the current buffer changed: come back to it (`with-current-buffer')"))
      (ei-expect "Point in the current buffer afterwards" (point) 5)
      (ei-expect "The current buffer's text" (buffer-string) "Hello, wonderful world"))
    (ei-expect "Copying \"wonderful\" over \"old text that must go\" left"
               (with-current-buffer target (buffer-string)) "wonderful")
    ;; By name, into a buffer that doesn't exist yet.
    (let ((name " *ei-05 new target*"))
      (when (get-buffer name) (kill-buffer name))
      (unwind-protect
          (with-current-buffer source
            (ei-call 'my-copy-to-buffer name 1 6)
            (unless (get-buffer name)
              (ei-fail "Given the name of a buffer that doesn't exist, create it (`get-buffer-create')"))
            (ei-expect "Copying \"Hello\" into a new buffer left"
                       (with-current-buffer name (buffer-string)) "Hello"))
        (when (get-buffer name) (kill-buffer name))))))

(ei-defcheck "5.5" "Insert a buffer"
  (ei-need-function 'my-insert-buffer)
  (unless (commandp 'my-insert-buffer)
    (ei-fail "`my-insert-buffer' should be a command: give it an (interactive ...) form"))
  (ei-05--with-buffers (source here)
    (with-current-buffer source (insert "middle "))
    ;; Called from Lisp, with a buffer and with a name.
    (dolist (arg (list source (buffer-name source)))
      (with-current-buffer here
        (erase-buffer)
        (insert "start end")
        (goto-char 7)
        (let ((mark-ring nil))
          (ei-call 'my-insert-buffer arg)
          (ei-expect (format "Inserting %S into \"start end\" before \"end\" gave text" arg)
                     (buffer-string) "start middle end")
          (ei-expect "Point afterwards (it should be before the inserted text)" (point) 7)
          (ei-expect "The mark afterwards (it should be after the inserted text)" (mark t) 14))))
    ;; Called with M-x.
    (let* ((asked nil)
           (read-buffer-function (lambda (&rest _) (setq asked t) (buffer-name source))))
      (with-current-buffer here
        (erase-buffer)
        (insert "xy")
        (goto-char 2)
        (ei-call-interactively 'my-insert-buffer)
        (ei-expect "M-x my-insert-buffer, answering with a buffer, gave text"
                   (buffer-string) "xmiddle y"))
      (with-current-buffer here
        (setq buffer-read-only t asked nil)
        (let ((err (condition-case e
                       (progn (call-interactively 'my-insert-buffer) nil)
                     (error e))))
          (setq buffer-read-only nil)
          (when asked
            (ei-fail "In a read-only buffer, M-x my-insert-buffer asked for a buffer: it should refuse before asking (put * first in the interactive string)"))
          (unless (eq (car err) 'buffer-read-only)
            (ei-fail "In a read-only buffer, M-x my-insert-buffer should refuse (put * in the interactive string)")))))))

(ei-defcheck "5.6" "Compare with fill-column"
  (ei-need-function 'my-compare-fill-column)
  (unless (commandp 'my-compare-fill-column)
    (ei-fail "`my-compare-fill-column' should be interactive"))
  (cl-flet ((says (what msgs)
              (let ((all (mapconcat #'identity msgs "\n")))
                (cond ((null msgs) (ei-fail "%s showed no message" what))
                      ((and (string-match-p "greater" all) (string-match-p "less" all))
                       (ei-fail "%s said both greater and less: %S" what all))
                      ((string-match-p "greater" all) 'greater)
                      ((string-match-p "less" all) 'less)
                      (t (ei-fail "%s said %S: put \"greater\" or \"less\" in it" what all))))))
    (let ((fill-column 70))
      (ei-expect "With fill-column 70, (my-compare-fill-column 80)"
                 (says "(my-compare-fill-column 80)" (ei-messages (ei-call 'my-compare-fill-column 80))) 'greater)
      (ei-expect "With fill-column 70, (my-compare-fill-column 70)"
                 (says "(my-compare-fill-column 70)" (ei-messages (ei-call 'my-compare-fill-column 70))) 'greater)
      (ei-expect "With fill-column 70, (my-compare-fill-column 10)"
                 (says "(my-compare-fill-column 10)" (ei-messages (ei-call 'my-compare-fill-column 10))) 'less)
      (ei-expect "With fill-column 70, (my-compare-fill-column) (so 56)"
                 (says "(my-compare-fill-column)" (ei-messages (ei-call 'my-compare-fill-column))) 'less))
    (let ((fill-column 50))
      (ei-expect "With fill-column 50, (my-compare-fill-column) (so 56)"
                 (says "(my-compare-fill-column)" (ei-messages (ei-call 'my-compare-fill-column))) 'greater)
      (ei-expect "With fill-column 50, M-x my-compare-fill-column with no prefix (so 56)"
                 (says "M-x my-compare-fill-column"
                       (ei-messages (ei-call-interactively 'my-compare-fill-column nil)))
                 'greater)
      (ei-expect "With fill-column 50, C-u 20 M-x my-compare-fill-column"
                 (says "C-u 20 M-x my-compare-fill-column"
                       (ei-messages (ei-call-interactively 'my-compare-fill-column 20)))
                 'less))))

(ei-defcheck "5.7" "Go to tenths"
  (ei-need-function 'my-goto-tenths)
  (unless (commandp 'my-goto-tenths)
    (ei-fail "`my-goto-tenths' should be a command: give it an (interactive ...) form"))
  (with-temp-buffer
    (insert (make-string 200 ?x))
    (narrow-to-region 51 151)           ; 100 accessible characters
    (dolist (case '((nil . 51) (0 . 51) (3 . 81) (10 . 151)))
      (goto-char 100)
      (ei-call 'my-goto-tenths (car case))
      (ei-expect (format "In a buffer narrowed to 51-151, (my-goto-tenths %s) moved to" (car case))
                 (point) (cdr case)))
    (dolist (case '((nil . 51) (7 . 121)))
      (goto-char 100)
      (ei-call-interactively 'my-goto-tenths (car case))
      (ei-expect (format "In a buffer narrowed to 51-151, %sM-x my-goto-tenths moved to"
                         (if (car case) (format "C-u %d " (car case)) ""))
                 (point) (cdr case))))
  (with-temp-buffer
    (insert (make-string 50 ?y))
    (goto-char 40)
    (ei-call 'my-goto-tenths 3)
    (ei-expect "In a 50-character buffer, (my-goto-tenths 3) moved to" (point) 16)))

;;; 05.el ends here
