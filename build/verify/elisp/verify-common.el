;;; verify-common.el --- shared helpers for the Elisp verifiers  -*- lexical-binding: t -*-

;; Every verifier works on throwaway copies of the exercise files in a temp
;; dir, and runs each check in a fresh `emacs --batch -Q', so checks never
;; touch the project or each other.
;;
;; The Emacs under test is the one running these verifiers, unless the
;; EMACS environment variable names another executable.

(require 'cl-lib)
(require 'subr-x)

(defconst verify-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "This directory: build/verify/elisp/.")

(defconst verify-root (expand-file-name "../../../" verify-dir)
  "The project root.")

(defun verify-emacs ()
  "Absolute path of the Emacs to test with."
  (let* ((env (getenv "EMACS"))
         (found (and env (not (string-empty-p env))
                     (if (file-name-absolute-p env)
                         (and (file-executable-p env) env)
                       (executable-find env)))))
    (or found (expand-file-name invocation-name invocation-directory))))

(defun verify-project-file (name)
  (expand-file-name name verify-root))

(defun verify-read-file (path)
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents path))
    (buffer-string)))

;;;; Output and reports

(defun verify-out (fmt &rest args)
  "Print to stdout in batch, else append to the *verify* buffer."
  (let ((s (apply #'format fmt args)))
    (if noninteractive
        (princ s)
      (with-current-buffer (get-buffer-create "*verify*")
        (goto-char (point-max))
        (insert s)
        (dolist (w (get-buffer-window-list (current-buffer) nil t))
          (set-window-point w (point-max))))
      (redisplay t))))

(defvar verify--failed 0
  "Failures in the report being written; bound by `verify-with-report'.")

(defun verify-line (ok &rest parts)
  "Report one check as OK or BAD, followed by PARTS."
  (unless ok (cl-incf verify--failed))
  (verify-out "%s %s\n" (if ok "OK " "BAD")
              (mapconcat (lambda (p) (format "%s" p)) parts " ")))

(defmacro verify-with-report (name &rest body)
  "Run BODY, then print NAME's summary.  Return t when nothing failed."
  (declare (indent 1))
  `(let ((verify--failed 0))
     ,@body
     (verify-out "%s: %s\n" ,name (if (zerop verify--failed) "ALL OK"
                                    (format "%d FAILED" verify--failed)))
     (zerop verify--failed)))

(defun verify-tail (s n)
  "The last N characters of S."
  (if (> (length s) n) (substring s (- (length s) n)) s))

;;;; Scratch copies

(defun verify-scratch-copy (name)
  "Copy project file or folder NAME into a new temp dir; return the copy's path."
  (let ((dir (make-temp-file "emacs-exercise-verify-" t))
        (src (verify-project-file name)))
    (if (file-directory-p src)
        (copy-directory src (expand-file-name name dir))
      (copy-file src (expand-file-name name dir)))
    (expand-file-name name dir)))

(defun verify-cleanup (path)
  "Delete the temp dir `verify-scratch-copy' made for PATH."
  (let ((dir (directory-file-name (file-name-directory path))))
    (when (string-prefix-p "emacs-exercise-verify-" (file-name-nondirectory dir))
      (ignore-errors (delete-directory dir t)))))

(defmacro verify-with-copy (spec &rest body)
  "SPEC is (VAR NAME): bind VAR to a scratch copy of NAME around BODY."
  (declare (indent 1))
  `(let ((,(car spec) (verify-scratch-copy ,(cadr spec))))
     (unwind-protect (progn ,@body)
       (verify-cleanup ,(car spec)))))

;;;; Child Emacs processes

(cl-defun verify-run-emacs (args &key (timeout 30) env)
  "Run `emacs --batch -Q ARGS'.  Return (EXIT STDOUT STDERR).
EXIT is the exit code, or the symbol `timeout'.  ENV entries are
added to the child's environment."
  (let* ((out (generate-new-buffer " *verify-out*"))
         (err (generate-new-buffer " *verify-err*"))
         (process-environment (append env process-environment))
         (proc (make-process :name "verify-emacs" :buffer out :stderr err
                             :command (append (list (verify-emacs) "--batch" "-Q") args)
                             :coding 'utf-8-unix :connection-type 'pipe
                             :noquery t :sentinel #'ignore))
         (deadline (+ (float-time) timeout)))
    (process-send-eof proc)             ; stdin is empty, like /dev/null
    (while (and (process-live-p proc) (< (float-time) deadline))
      (accept-process-output proc 0.1))
    (let ((exit (if (process-live-p proc)
                    (progn (delete-process proc) 'timeout)
                  (process-exit-status proc))))
      ;; Collect what is left in the stderr pipe.
      (accept-process-output nil 0.05)
      (let ((ep (get-buffer-process err)))
        (when ep (delete-process ep)))
      (prog1 (list exit
                   (with-current-buffer out (buffer-string))
                   (with-current-buffer err (buffer-string)))
        (kill-buffer out)
        (kill-buffer err)))))

(cl-defun verify-child (form &key (timeout 30) env args)
  "Evaluate FORM in a fresh batch Emacs and return its value.
FORM's value is printed by the child and read back here, so it must
be readable data.  If FORM signals, return (verify-error . TEXT);
if the child dies, return (verify-error . STDERR-TAIL).  ARGS go on
the child's command line before FORM."
  (let ((result (make-temp-file "verify-result-")))
    (unwind-protect
        (let* ((wrapped
                `(let ((verify--r (condition-case e ,form
                                    (error (cons 'verify-error (format "%S" e))))))
                   (with-temp-file ,result
                     (set-buffer-file-coding-system 'utf-8-unix)
                     (let (print-length print-level)
                       (prin1 verify--r (current-buffer))))))
               (code (let ((print-escape-multibyte t)
                           (print-escape-control-characters t)
                           print-length print-level)
                       (prin1-to-string wrapped)))
               (r (verify-run-emacs (append args (list "--eval" code))
                                    :timeout timeout :env env)))
          (if (> (file-attribute-size (file-attributes result)) 0)
              (with-temp-buffer
                (let ((coding-system-for-read 'utf-8))
                  (insert-file-contents result))
                (read (current-buffer)))
            (cons 'verify-error (format "exit %S\n%s" (car r) (verify-tail (nth 2 r) 400)))))
      (delete-file result))))

;;;; Golf helpers

(defun verify-count-keys (keys)
  "Count keystrokes in a kbd-style solution.
Named keys count 1; plain words count one per character."
  (let ((case-fold-search nil) (n 0))
    (dolist (tok (split-string keys) n)
      (cl-incf n (if (string-match-p
                      "\\`\\(?:[CMS]-.+\\|RET\\|SPC\\|TAB\\|DEL\\|ESC\\|F[0-9]+\\|<.*>\\)\\'" tok)
                     1
                   (length tok))))))

(defun verify-solutions (text)
  "Alist of hole number -> (CLAIMED-COUNT . KEYS) from spoiler lines."
  (let ((case-fold-search nil) (start 0) sols)
    (while (string-match "^HOLE \\([0-9][0-9]\\) \\[\\([0-9]+\\)\\][ \t]+\\(.*\\)$" text start)
      (push (cons (match-string 1 text)
                  (cons (string-to-number (match-string 2 text))
                        (string-trim (match-string 3 text))))
            sols)
      (setq start (match-end 0)))
    (nreverse sols)))

(defun verify-wanted-p (n only)
  "Non-nil if hole/exercise N is selected by ONLY (nil means all)."
  (or (null only) (member n only)))

(provide 'verify-common)
;;; verify-common.el ends here
