;;; 16.el --- checks for 16-emacs-initialization.org  -*- lexical-binding: t -*-

;; None of these checks touch the real configuration: they use
;; variables, hooks and keymaps of their own, and temporary files.

(defun ei-16--eval-in (buffer forms)
  "Evaluate FORMS (read from the exercise) in BUFFER, like `ei-run'."
  (with-current-buffer buffer
    (let (value)
      (condition-case err
          (dolist (f forms value)
            (setq value (eval f t)))
        (ei-failure (signal (car err) (cdr err)))
        (error (ei-fail "Your code signalled an error: %s"
                        (error-message-string err)))))))

(defun ei-16--write-lib (dir name text)
  "Write TEXT into DIR/NAME.el."
  (with-temp-file (expand-file-name (concat name ".el") dir)
    (insert ";;; " name ".el  -*- lexical-binding: t -*-\n" text)))

(ei-defcheck "16.1" "A default for every buffer"
  (defvar-local my-init-tabs t "Stand-in for `indent-tabs-mode'.")
  (let ((forms (ei-forms)))
    (when (null forms) (ei-fail "The block is empty: write your code in it first"))
    (unwind-protect
        (with-temp-buffer
          (set-default 'my-init-tabs t)
          (setq-local my-init-tabs t)
          (ei-16--eval-in (current-buffer) forms)
          (when (default-value 'my-init-tabs)
            (ei-fail "The default value is still %S: `setq' only sets this buffer's own value; use `setq-default'"
                     (default-value 'my-init-tabs)))
          (unless (eq my-init-tabs t)
            (ei-fail "Your code changed this buffer's own value too; only change the default")))
      (set-default 'my-init-tabs t))))

(ei-defcheck "16.2" "The short host name"
  (fmakunbound 'my-init-short-host)
  (ei-need-function 'my-init-short-host)
  (dolist (c '(("rattlesnake.example.org" . "rattlesnake")
               ("localhost" . "localhost")
               ("build-01.lab.example.com" . "build-01")
               ("a.b" . "a")))
    (ei-expect (format "(my-init-short-host %S)" (car c))
               (ei-call 'my-init-short-host (car c)) (cdr c))))

(ei-defcheck "16.3" "A user option"
  (makunbound 'my-init-greeting)
  (setplist 'my-init-greeting nil)
  (ei-run)
  (unless (boundp 'my-init-greeting)
    (ei-fail "`my-init-greeting' has no value: define it with `defcustom'"))
  (unless (custom-variable-p 'my-init-greeting)
    (ei-fail "`my-init-greeting' isn't a user option: define it with `defcustom', not `defvar' or `setq'"))
  (ei-expect "my-init-greeting's value" (symbol-value 'my-init-greeting) "Hello")
  (ei-expect "Its :type" (get 'my-init-greeting 'custom-type) 'string)
  (unless (get 'my-init-greeting 'variable-documentation)
    (ei-fail "Give `my-init-greeting' a documentation string"))
  (set 'my-init-greeting "Hi there")
  (ei-run)
  (ei-expect "After setting it to \"Hi there\" and running your code again, the value"
             (symbol-value 'my-init-greeting) "Hi there"))

(ei-defcheck "16.4" "A keymap of your own"
  (let ((global-before (list (keymap-lookup global-map "C-c w")
                             (keymap-lookup global-map "<f6>"))))
    (makunbound 'my-init-map)
    (fmakunbound 'my-init-line-to-top)
    (ei-run)
    (unless (equal global-before (list (keymap-lookup global-map "C-c w")
                                       (keymap-lookup global-map "<f6>")))
      (keymap-set global-map "C-c w" (nth 0 global-before))
      (keymap-set global-map "<f6>" (nth 1 global-before))
      (ei-fail "Your code changed the global map (now put back): bind the keys in `my-init-map' with `keymap-set'"))
    (unless (boundp 'my-init-map)
      (ei-fail "There is no variable `my-init-map': set it to (make-sparse-keymap)"))
    (let ((map (symbol-value 'my-init-map)))
      (unless (keymapp map)
        (ei-fail "`my-init-map' should hold a keymap, but it is %S" map))
      (when (eq map global-map)
        (ei-fail "`my-init-map' is the global map: make a new one with `make-sparse-keymap'"))
      (ei-expect "C-c w in my-init-map" (keymap-lookup map "C-c w") 'compare-windows)
      (ei-expect "<f6> in my-init-map" (keymap-lookup map "<f6>") 'my-init-line-to-top))
    (unless (fboundp 'my-init-line-to-top)
      (ei-fail "Define the command `my-init-line-to-top'"))
    (unless (commandp 'my-init-line-to-top)
      (ei-fail "`my-init-line-to-top' needs (interactive) to be bound to a key"))
    (let ((calls nil))
      (cl-letf (((symbol-function 'recenter)
                 (lambda (&rest args) (push args calls))))
        (ei-call-interactively 'my-init-line-to-top))
      (unless (member 0 (mapcar #'car calls))
        (ei-fail "`my-init-line-to-top' should call (recenter 0); it called recenter with %S"
                 (or (nreverse calls) "nothing"))))))

(ei-defcheck "16.5" "Unbind and rebind"
  (defvar my-init-old-keys nil)
  (let ((global-before (list (keymap-lookup global-map "C-x f")
                             (keymap-lookup global-map "C-x C-b"))))
    (setq my-init-old-keys (make-sparse-keymap))
    (keymap-set my-init-old-keys "C-x f" #'set-fill-column)
    (keymap-set my-init-old-keys "C-x C-b" #'list-buffers)
    (ei-run)
    (unless (equal global-before (list (keymap-lookup global-map "C-x f")
                                       (keymap-lookup global-map "C-x C-b")))
      (keymap-set global-map "C-x f" (nth 0 global-before))
      (keymap-set global-map "C-x C-b" (nth 1 global-before))
      (ei-fail "Your code changed the global map (now put back): change `my-init-old-keys' only"))
    (unless (keymapp my-init-old-keys)
      (ei-fail "`my-init-old-keys' is no longer a keymap; change the bindings in it instead"))
    (ei-expect "C-x f in my-init-old-keys" (keymap-lookup my-init-old-keys "C-x f") nil)
    (ei-expect "C-x C-b in my-init-old-keys" (keymap-lookup my-init-old-keys "C-x C-b") 'buffer-menu)))

(ei-defcheck "16.6" "A hook function"
  (defvar my-init-prose-hook nil)
  (let ((default-fill (default-value 'fill-column)))
    (unwind-protect
        (progn
          (set-default 'my-init-prose-hook nil)
          (fmakunbound 'my-init-prose-setup)
          (ei-need-function 'my-init-prose-setup)
          (unless (memq 'my-init-prose-setup (default-value 'my-init-prose-hook))
            (ei-fail "`my-init-prose-setup' isn't on `my-init-prose-hook': use `add-hook'"))
          (with-temp-buffer
            (ei-call 'run-hooks 'my-init-prose-hook)
            (unless auto-fill-function
              (ei-fail "After the hook ran, Auto Fill mode is off: turn it on with (auto-fill-mode 1)"))
            (ei-expect "After the hook ran, fill-column" fill-column 66))
          (unless (equal (default-value 'fill-column) default-fill)
            (ei-fail "The default fill-column changed to %S: set it for the current buffer only"
                     (default-value 'fill-column)))
          (with-temp-buffer
            (when auto-fill-function
              (ei-fail "Auto Fill mode is on in a buffer that didn't run the hook"))))
      (set-default 'fill-column default-fill)
      (set-default 'my-init-prose-hook nil))))

(ei-defcheck "16.7" "Add to the load path"
  (fmakunbound 'my-init-add-to-path)
  (ei-need-function 'my-init-add-to-path)
  (let* ((dir (file-name-as-directory (make-temp-file "ei16-" t)))
         (load-path (list "/nonexistent/ei16-a" "/nonexistent/ei16-b")))
    (unwind-protect
        (progn
          (ei-16--write-lib dir "my-init-path-lib"
                            "(defun my-init-path-lib-hello () \"hi\")\n(provide 'my-init-path-lib)\n")
          (ei-call 'my-init-add-to-path dir)
          (ei-expect "After one call, load-path" load-path
                     (list dir "/nonexistent/ei16-a" "/nonexistent/ei16-b"))
          (ei-call 'my-init-add-to-path dir)
          (ei-expect "After calling it again with the same directory, load-path" load-path
                     (list dir "/nonexistent/ei16-a" "/nonexistent/ei16-b"))
          (ei-call 'my-init-add-to-path "/nonexistent/ei16-b")
          (ei-expect "After adding a directory that was already there, load-path" load-path
                     (list dir "/nonexistent/ei16-a" "/nonexistent/ei16-b"))
          (unless (locate-library "my-init-path-lib")
            (ei-fail "The library in the new directory can't be found")))
      (delete-directory dir t))))

(ei-defcheck "16.8" "An autoload"
  (let* ((dir (make-temp-file "ei16-" t))
         (load-path (cons dir load-path)))
    (unwind-protect
        (progn
          (fmakunbound 'my-init-greet)
          (ei-16--write-lib dir "my-init-greet-lib"
                            "(defun my-init-greet ()\n  \"Say hello.\"\n  (interactive)\n  \"Hello from the library\")\n")
          (ei-run)
          (unless (fboundp 'my-init-greet)
            (ei-fail "`my-init-greet' isn't defined: write an `autoload' expression for it"))
          (unless (autoloadp (symbol-function 'my-init-greet))
            (ei-fail "`my-init-greet' is already loaded: use `autoload', which loads the file only when the command is called"))
          (unless (commandp 'my-init-greet)
            (ei-fail "`my-init-greet' can't be called with M-x: give `autoload' a non-nil INTERACTIVE argument"))
          (ei-expect "Calling (my-init-greet)" (ei-call 'my-init-greet) "Hello from the library")
          (when (autoloadp (symbol-function 'my-init-greet))
            (ei-fail "Calling it didn't load the library")))
      (fmakunbound 'my-init-greet)
      (delete-directory dir t))))

;;; 16.el ends here
