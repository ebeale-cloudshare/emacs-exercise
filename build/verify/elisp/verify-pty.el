;;; verify-pty.el --- drive the golf harnesses in a real terminal Emacs  -*- lexical-binding: t -*-

;; The batch verifiers replay solutions with `execute-kbd-macro', which
;; never touches the keystroke counter.  This test starts `emacs -nw' in a
;; pseudo-terminal (TERM=xterm, 40x120) and types into it byte by byte, so
;; the harnesses count real terminal events, including multi-byte escape
;; sequences such as F3/F4 and ESC-prefixed Meta keys.  It then saves the
;; child's *Messages* and checks the scores reported, and that no Lisp
;; error was signalled after a check.
;;
;; Each wait is a minimum: it then goes on until the screen has been quiet
;; for a moment, so a slow machine waits longer instead of failing.

(require 'verify-common)

(defconst verify-pty--esc "\e")
(defconst verify-pty--f3 "\eOR")
(defconst verify-pty--f4 "\eOS")
(defconst verify-pty--load "\e>\C-rEND-OF-HARNESS\r\C-x\C-e"
  "M-> C-r END-OF-HARNESS RET C-x C-e.")
(defconst verify-pty--errors
  "Symbol.s \\(?:value as variable\\|function definition\\) is void\\|Wrong type argument\\|Wrong number of arguments")

(defvar verify-pty--last-output 0.0)

(defun verify-pty--start (path)
  "Start `emacs -nw -Q PATH' in a 40x120 pty and wait for it to settle."
  (let* ((process-environment
          ;; A bare name unsets it: the pty size must win over LINES/COLUMNS.
          (append '("TERM=xterm" "LINES" "COLUMNS") process-environment))
         (p (make-process :name "verify-pty" :command (list (verify-emacs) "-nw" "-Q" path)
                          :connection-type 'pty :coding 'binary :noquery t
                          :filter (lambda (_p _s) (setq verify-pty--last-output (float-time)))
                          :sentinel #'ignore)))
    (set-process-window-size p 40 120)
    (verify-pty--wait p 2.5)
    p))

(defun verify-pty--wait (p secs)
  "Read P's output for SECS seconds.
Then keep reading until it has been quiet for 0.3 s, at most 5 s more."
  (let ((end (+ (float-time) secs)))
    (while (and (process-live-p p) (< (float-time) end))
      (accept-process-output p 0.05)))
  (let ((give-up (+ (float-time) 5)))
    (while (and (process-live-p p)
                (< (- (float-time) verify-pty--last-output) 0.3)
                (< (float-time) give-up))
      (accept-process-output p 0.05))))

(defun verify-pty--send (p keys &optional wait)
  "Type KEYS into P one byte at a time, then wait WAIT (default 0.6) seconds."
  (dolist (ch (string-to-list keys))
    (process-send-string p (string ch))
    (accept-process-output p 0.03))
  (verify-pty--wait p (or wait 0.6)))

(defun verify-pty--messages (p out)
  "Make P save its *Messages* to OUT, kill P, and return the text."
  (verify-pty--send p (format "\e:(with-current-buffer \"*Messages*\" (write-region nil nil %S))\r"
                              out)
                    1.5)
  (delete-process p)
  (if (file-exists-p out) (verify-read-file out) ""))

(defun verify-pty--expect (name msgs wanted)
  (if (string-empty-p msgs)
      (verify-line nil name "no *Messages* captured (Emacs did not start?)")
    (dolist (w wanted)
      (verify-line (string-search w msgs) name (format "%S" w)))
    (let ((start 0) errs)
      (while (string-match verify-pty--errors msgs start)
        (cl-pushnew (match-string 0 msgs) errs :test #'equal)
        (setq start (match-end 0)))
      (verify-line (null errs) name "no Lisp errors after checks" (if errs (format "%S" errs) "")))))

(defun verify-pty--golf ()
  (let ((e verify-pty--esc) msgs)
    (verify-with-copy (work "emacs-golf.txt")
      (let ((p (verify-pty--start work)))
        (verify-pty--send p verify-pty--load 1.5)
        (verify-pty--send p (concat e "xgolf-hole\r1\r") 1.2)
        (verify-pty--send p "\C-e\C-t")                        ; C-e C-t
        (verify-pty--send p "\C-c\C-c" 0.8)                    ; C-c C-c
        (verify-pty--send p (concat e "xgolf-hole\r18\r") 1.2)
        (verify-pty--send p (concat verify-pty--f3 "\C-e " verify-pty--f3 "\C-n" verify-pty--f4))
        (verify-pty--send p (concat e "3" verify-pty--f4) 1.2) ; M-3 F4
        (verify-pty--send p "\C-c\C-c" 0.8)
        (verify-pty--send p (concat e "xgolf-hole\r5\r") 1.2)
        (verify-pty--send p "\C-n")                            ; C-n (not enough)
        (verify-pty--send p "\C-c\C-c" 0.8)
        (verify-pty--send p "\C-x\C-t")                        ; C-x C-t
        (verify-pty--send p "\C-c\C-c" 0.8)
        (setq msgs (verify-pty--messages p (concat work ".messages")))))
    (verify-pty--expect "golf" msgs
                        '("Hole 1 SOLVED in 2 keystrokes.  Par 2."
                          "Hole 18 SOLVED in 8 keystrokes.  Par 8."
                          "Hole 5: not a match yet (1 keys so far)."
                          "Hole 5 SOLVED in 3 keystrokes.  Par 3."))))

(defun verify-pty--dired-golf ()
  (let ((e verify-pty--esc) msgs)
    (verify-with-copy (work "dired-golf.txt")
      (let ((p (verify-pty--start work)))
        (verify-pty--send p verify-pty--load 2)
        (verify-pty--send p (concat e "xdgolf-hole\r7\r") 1.5)
        (verify-pty--send p (concat e "2M+x\r") 1.2)           ; M-2 M +x RET
        (verify-pty--send p "\C-c\C-x" 1)                      ; C-c C-x
        (verify-pty--send p (concat e "xdgolf-hole\r12\r") 1.5)
        (verify-pty--send p (concat "\C-x\C-q" e "4\C-f\C-t") 0.8) ; C-x C-q M-4 C-f C-t
        (verify-pty--send p "\C-c\C-x" 0.8)                    ; C-c C-x in wdired: refused
        (verify-pty--send p "\C-c\C-c" 1.2)                    ; C-c C-c applies the rename
        (verify-pty--send p "\C-c\C-x" 1)
        (setq msgs (verify-pty--messages p (concat work ".messages")))))
    (verify-pty--expect "dired-golf" msgs
                        '("Hole 7 SOLVED in 5 keystrokes.  Par 5."
                          "Finish editing first"
                          "Hole 12 SOLVED in 7 keystrokes.  Par 7."))))

(defun verify-pty (&optional which)
  "Run the terminal tests named in WHICH (\"golf\", \"dired-golf\"); default both."
  (let ((which (or which '("golf" "dired-golf"))))
    (verify-with-report "pty-harness"
      (when (member "golf" which) (verify-pty--golf))
      (when (member "dired-golf" which) (verify-pty--dired-golf)))))

(provide 'verify-pty)
;;; verify-pty.el ends here
