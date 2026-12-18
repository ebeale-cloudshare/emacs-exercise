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
(require 'config-env)

(defconst verify-pty--esc "\e")
(defconst verify-pty--f3 "\eOR")
(defconst verify-pty--f4 "\eOS")
(defconst verify-pty--load "\e>\C-rEND-OF-HARNESS\r\C-x\C-e"
  "M-> C-r END-OF-HARNESS RET C-x C-e.")
(defconst verify-pty--errors
  "Symbol.s \\(?:value as variable\\|function definition\\) is void\\|Wrong type argument\\|Wrong number of arguments")

(defvar verify-pty--last-output 0.0)

(defun verify-pty--start (path &optional extra-args)
  "Start `emacs -nw -Q EXTRA-ARGS PATH' in a 40x120 pty and wait for it to settle."
  (let* ((process-environment
          ;; A bare name unsets it: the pty size must win over LINES/COLUMNS.
          (append '("TERM=xterm" "LINES" "COLUMNS") process-environment))
         (p (make-process :name "verify-pty" :command (append (list (verify-emacs) "-nw" "-Q") extra-args (list path))
                          :connection-type 'pty :coding 'binary :noquery t
                          :filter (lambda (_p _s) (setq verify-pty--last-output (float-time)))
                          :sentinel #'ignore)))
    (set-process-window-size p 40 120)
    (verify-pty--wait p (if extra-args 6 2.5))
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
  "Type KEYS into P one byte at a time, then wait WAIT (default 0.6) seconds.
Before each RET, wait for the screen to settle: completion UIs such as
vertico update after each key, and a RET typed before they catch up
picks a stale candidate."
  (dolist (ch (string-to-list keys))
    (when (eq ch ?\r) (verify-pty--wait p 0.3))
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

(defun verify-pty--config-session (name file body)
  "Open a copy of FILE in `emacs -nw' with your config loaded.
Call BODY with the process and the copy's path; it returns *Messages*.
Print SKIP instead when your config isn't there."
  (if (not (config-env-available-p))
      (progn (verify-out "SKIP %s: no %s or %s\n" name config-env-file config-env-packages)
             nil)
    (verify-with-copy (work file)
      (funcall body
               (verify-pty--start
                work (list "-l" (expand-file-name "config-env.el" verify-dir)
                           "--eval" "(config-env-load)"))
               work))))

(defun verify-pty--with-config (name file start-command holes wanted)
  "Play HOLES of FILE in `emacs -nw' with your config loaded.
HOLES is a list of (NUMBER . KEYS); START-COMMAND starts a hole, and
C-c C-x checks it.  KEYS is a string, or a list of strings to send with
a pause after each (say, to let a commit message buffer open).  Expect
each string of WANTED in *Messages*."
  (let ((msgs
         (verify-pty--config-session
          name file
          (lambda (p work)
            (verify-pty--send p verify-pty--load 1.5)
            (dolist (hole holes)
              (verify-pty--send p (concat verify-pty--esc "x" start-command "\r" (car hole) "\r") 2)
              (dolist (chunk (if (listp (cdr hole)) (cdr hole) (list (cdr hole))))
                (verify-pty--send p chunk 2))
              (verify-pty--send p "\C-c\C-x" 1))              ; C-c C-x
            (verify-pty--messages p (concat work ".messages"))))))
    (when msgs (verify-pty--expect name msgs wanted))))

(defun verify-pty--config-golf ()
  "Play the config golf holes a terminal can send, with your config loaded."
  (verify-pty--with-config
   "config-golf" "config-golf.txt" "cgolf-hole"
   '(("1" . "\ex,dtw\r")
     ("2" . "\C-n\C-n\C-e\eyba\r")
     ("3" . "\eslc !h\r\C-a\C-k\C-k")
     ("7" . "\eslpa\C-c\C-oe\e%ou\ro\r!"))
   '("Hole 1 SOLVED in 6 keystrokes.  Par 6."
     "Hole 2 SOLVED in 7 keystrokes.  Par 7."
     "Hole 3 SOLVED in 10 keystrokes.  Par 10."
     "Hole 7 SOLVED in 14 keystrokes.  Par 14.")))

(defun verify-pty--window-golf ()
  "Play every window golf hole, with your config loaded."
  (verify-pty--with-config
   "window-golf" "window-golf.txt" "wgolf-hole"
   '(("1" . "\C-x1")
     ("2" . "\C-cw32l2")
     ("3" . "\C-cwl0")
     ("4" . "\C-cwt")
     ("5" . "\C-cws")
     ("6" . "\C-cwjl1")
     ("7" . "\C-xo\C-x2"))                ; ace-window, two windows
   '("Hole 1 SOLVED in 2 keystrokes.  Par 2."
     "Hole 2 SOLVED in 6 keystrokes.  Par 6."
     "Hole 3 SOLVED in 4 keystrokes.  Par 4."
     "Hole 4 SOLVED in 3 keystrokes.  Par 3."
     "Hole 5 SOLVED in 3 keystrokes.  Par 3."
     "Hole 6 SOLVED in 5 keystrokes.  Par 5."
     "Hole 7 SOLVED in 4 keystrokes.  Par 4.")))

(defun verify-pty--magit-golf ()
  "Play every Magit golf hole, with your config loaded."
  (verify-pty--with-config
   "magit-golf" "magit-golf.txt" "mgolf-hole"
   '(("1" "Scc" "Tidy\C-c\C-c")
     ("2" . "\C-sS\rs")
     ("3" "cw" "\C-sp\C-t\C-c\C-c")
     ("4" "Xs" "@~\e\r")                     ; M-RET
     ("5" "bs" "salt\r")
     ("6" "zz\r" "zp" "\C-n\r")
     ("7" "la" "n" "AA\r"))
   '("Hole 1 SOLVED in 9 keystrokes.  Par 9."
     "Hole 2 SOLVED in 4 keystrokes.  Par 4."
     "Hole 3 SOLVED in 7 keystrokes.  Par 7."
     "Hole 4 SOLVED in 5 keystrokes.  Par 5."
     "Hole 5 SOLVED in 7 keystrokes.  Par 7."
     "Hole 6 SOLVED in 7 keystrokes.  Par 7."
     "Hole 7 SOLVED in 6 keystrokes.  Par 6.")))

(defun verify-pty--magit-nav ()
  "Play the Magit lessons batch can't: c c, RET on a stash, blame."
  (let ((msgs
         (verify-pty--config-session
          "magit-nav" "magit-nav-exercise.txt"
          (lambda (p work)
            (let ((poem (expand-file-name "magit-sandbox/cookbook/poem.txt"
                                          (file-name-directory work))))
              (dolist (step
                       `(("\e>\C-rEND-OF-HELPER\r\C-x\C-e" . 1.5)       ; load the helper
                         ("\exmnav-start\r" . 4)
                         ("\C-s^\\+Label\r\C-as" . 2)                    ; lesson 3
                         ("\C-s^\\+Add a pinch\r\C-a\C-@\C-es" . 2)
                         ("cc" . 3)                                       ; lesson 4
                         ("Update the notes\C-c\C-c" . 3)
                         ("\exmnav-check\r" . 1.5)
                         ("\C-s^stash@\r\C-a\r" . 2)                      ; lesson 7
                         ("\e:(message \"STASH %S %S\" major-mode (and (string-match-p \"Code word: YEAST\" (buffer-string)) t))\r" . 1)
                         (,(concat "\C-x\C-f" poem "\r") . 2)               ; lesson 6
                         ("\egg4\r" . 1)
                         ("\C-c\egb" . 3)
                         ("\e:(message \"BLAME %s\" (magit-git-string \"log\" \"-1\" \"--format=%an\" (oref (magit-current-blame-chunk) orig-rev)))\r" . 1)
                         ("q" . 1)
                         ("\e:(message \"BLAMING %S\" (bound-and-true-p magit-blame-mode))\r" . 1)))
                (verify-pty--send p (car step) (cdr step))))
            (verify-pty--messages p (concat work ".messages"))))))
    (when msgs
      (verify-pty--expect "magit-nav" msgs
                          '("Lesson 3: code word SAFFRON.  Lesson 4: code word THYME."
                            "STASH magit-stash-mode t"
                            "BLAME Rosemary"
                            "BLAMING nil")))))

(defun verify-pty (&optional which)
  "Run the terminal tests named in WHICH; default all.
Names: \"golf\", \"dired-golf\", \"config-golf\", \"window-golf\",
\"magit-nav\", \"magit-golf\"."
  (let ((which (or which '("golf" "dired-golf" "config-golf" "window-golf"
                           "magit-nav" "magit-golf"))))
    (verify-with-report "pty-harness"
      (when (member "golf" which) (verify-pty--golf))
      (when (member "dired-golf" which) (verify-pty--dired-golf))
      (when (member "config-golf" which) (verify-pty--config-golf))
      (when (member "window-golf" which) (verify-pty--window-golf))
      (when (member "magit-nav" which) (verify-pty--magit-nav))
      (when (member "magit-golf" which) (verify-pty--magit-golf)))))

(provide 'verify-pty)
;;; verify-pty.el ends here
