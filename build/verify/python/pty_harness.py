#!/usr/bin/env python3
"""Drive the golf harnesses in a real terminal Emacs and check their scores.

The batch verifiers replay solutions with execute-kbd-macro, which never
touches the keystroke counter.  This test types into `emacs -nw` through a
pseudo-terminal (TERM=xterm), so the harnesses count real terminal events,
including multi-byte escape sequences such as F3/F4 and ESC-prefixed Meta
keys.  It then reads *Messages* and checks the scores reported, and that no
Lisp error was signalled after a check.

Linux/macOS only (needs the pty module).

Usage: pty_harness.py [golf] [dired-golf] [config-golf] [window-golf]
                      [magit-nav] [magit-golf]   (default: all)
"""

import os
import pty
import re
import select
import signal
import struct
import sys
import termios
import time
import fcntl

from common import ELISP, EMACS, Report, cleanup, scratch_copy

ESC = b'\x1b'
F3, F4 = b'\x1bOR', b'\x1bOS'
LOAD = ESC + b'>\x12END-OF-HARNESS\r\x18\x05'          # M-> C-r END-OF-HARNESS RET C-x C-e
ERRORS = re.compile(r"Symbol.s (value as variable|function definition) is void"
                    r"|Wrong type argument|Wrong number of arguments")


class Term:
    def __init__(self, path, extra_args=()):
        self.pid, self.fd = pty.fork()
        if self.pid == 0:
            os.environ['TERM'] = 'xterm'
            os.execv(EMACS, [EMACS, '-nw', '-Q', *extra_args, path])
        fcntl.ioctl(self.fd, termios.TIOCSWINSZ, struct.pack('HHHH', 40, 120, 0, 0))
        self.last_output = time.time()
        self.drain(6 if extra_args else 2.5)

    def drain(self, secs, quiet=0.3, limit=5):
        """Read output for SECS, then until it has been quiet for QUIET s
        (at most LIMIT s more)."""
        end = time.time() + secs
        while True:
            now = time.time()
            if now >= end and (now - self.last_output >= quiet or now >= end + limit):
                return
            r, _, _ = select.select([self.fd], [], [], 0.05)
            if r:
                try:
                    os.read(self.fd, 65536)
                    self.last_output = time.time()
                except OSError:
                    return

    def send(self, data, wait=0.6):
        for ch in data:
            if ch == 13:
                # Let completion UIs (vertico) catch up before RET, or
                # RET picks a stale candidate.
                self.drain(0.3)
            os.write(self.fd, bytes([ch]))
            time.sleep(0.03)
        self.drain(wait)

    def messages(self, out):
        self.send(ESC + b':(with-current-buffer "*Messages*" (write-region nil nil "'
                  + out.encode() + b'"))\r', 1.5)
        text = open(out).read() if os.path.exists(out) else ''
        os.kill(self.pid, signal.SIGKILL)
        os.waitpid(self.pid, 0)
        return text


def golf(rep):
    work = scratch_copy('emacs-golf.txt')
    try:
        t = Term(work)
        t.send(LOAD, 1.5)
        t.send(ESC + b'xgolf-hole\r1\r', 1.2)
        t.send(b'\x05\x14')                                  # C-e C-t
        t.send(b'\x03\x03', 0.8)                             # C-c C-c
        t.send(ESC + b'xgolf-hole\r18\r', 1.2)
        t.send(F3 + b'\x05 ' + F3 + b'\x0e' + F4)            # F3 C-e SPC F3 C-n F4
        t.send(ESC + b'3' + F4, 1.2)                         # M-3 F4
        t.send(b'\x03\x03', 0.8)
        t.send(ESC + b'xgolf-hole\r5\r', 1.2)
        t.send(b'\x0e')                                      # C-n (not enough)
        t.send(b'\x03\x03', 0.8)
        t.send(b'\x18\x14')                                  # C-x C-t
        t.send(b'\x03\x03', 0.8)
        msgs = t.messages(work + '.messages')
    finally:
        cleanup(work)
    expect(rep, 'golf', msgs, [
        'Hole 1 SOLVED in 2 keystrokes.  Par 2.',
        'Hole 18 SOLVED in 8 keystrokes.  Par 8.',
        'Hole 5: not a match yet (1 keys so far).',
        'Hole 5 SOLVED in 3 keystrokes.  Par 3.',
    ])


def dired_golf(rep):
    work = scratch_copy('dired-golf.txt')
    try:
        t = Term(work)
        t.send(LOAD, 2)
        t.send(ESC + b'xdgolf-hole\r7\r', 1.5)
        t.send(ESC + b'2M+x\r', 1.2)                         # M-2 M +x RET
        t.send(b'\x03\x18', 1)                               # C-c C-x
        t.send(ESC + b'xdgolf-hole\r12\r', 1.5)
        t.send(b'\x18\x11' + ESC + b'4\x06\x14', 0.8)        # C-x C-q M-4 C-f C-t
        t.send(b'\x03\x18', 0.8)                             # C-c C-x in wdired: refused
        t.send(b'\x03\x03', 1.2)                             # C-c C-c applies the rename
        t.send(b'\x03\x18', 1)
        msgs = t.messages(work + '.messages')
    finally:
        cleanup(work)
    expect(rep, 'dired-golf', msgs, [
        'Hole 7 SOLVED in 5 keystrokes.  Par 5.',
        'Finish editing first',
        'Hole 12 SOLVED in 7 keystrokes.  Par 7.',
    ])


def config_available():
    cfg = os.path.expanduser(os.environ.get('EXERCISE_CONFIG', '~/.emacs.d/config.org'))
    pkgs = os.path.expanduser(os.environ.get('EXERCISE_PACKAGES', '~/.emacs.d/elpaca/builds/'))
    return os.path.isfile(cfg) and os.path.isdir(pkgs)


def config_session(name, file, body):
    """Open a copy of FILE in emacs -nw with your config loaded, call
    BODY(term, path of the copy), and return what it returns (*Messages*).
    Return None, after printing SKIP, when your config isn't there."""
    if not config_available():
        print(f'SKIP {name}: no config.org or elpaca builds dir')
        return None
    work = scratch_copy(file)
    try:
        t = Term(work, ['-l', os.path.join(ELISP, 'config-env.el'), '--eval', '(config-env-load)'])
        return body(t, work)
    finally:
        cleanup(work)


def with_config(rep, name, file, start_command, holes, wanted):
    """Play HOLES, a list of (number, keys), of FILE in emacs -nw with
    your config loaded; check each with C-c C-x; expect WANTED.  KEYS is
    bytes, or a list of bytes to send with a pause after each (say, to
    let a commit message buffer open)."""
    def body(t, work):
        t.send(LOAD, 1.5)
        for n, keys in holes:
            t.send(ESC + b'x' + start_command + b'\r' + n.encode() + b'\r', 2)
            for chunk in (keys if isinstance(keys, list) else [keys]):
                t.send(chunk, 2)
            t.send(b'\x03\x18', 1)                                   # C-c C-x
        return t.messages(work + '.messages')
    msgs = config_session(name, file, body)
    if msgs is not None:
        expect(rep, name, msgs, wanted)


def config_golf(rep):
    with_config(rep, 'config-golf', 'config-golf.txt', b'cgolf-hole', [
        ('1', ESC + b'x,dtw\r'),
        ('2', b'\x0e\x0e\x05' + ESC + b'yba\r'),                  # C-n C-n C-e M-y ba RET
        ('3', ESC + b'slc !h\r\x01\x0b\x0b'),                    # M-s l c !h RET C-a C-k C-k
        ('7', ESC + b'slpa\x03\x0fe' + ESC + b'%ou\ro\r!'),        # ... C-c C-o e M-% ...
    ], [
        'Hole 1 SOLVED in 6 keystrokes.  Par 6.',
        'Hole 2 SOLVED in 7 keystrokes.  Par 7.',
        'Hole 3 SOLVED in 10 keystrokes.  Par 10.',
        'Hole 7 SOLVED in 14 keystrokes.  Par 14.',
    ])


def window_golf(rep):
    C_X, C_C = b'\x18', b'\x03'
    with_config(rep, 'window-golf', 'window-golf.txt', b'wgolf-hole', [
        ('1', C_X + b'1'),
        ('2', C_C + b'w32l2'),
        ('3', C_C + b'wl0'),
        ('4', C_C + b'wt'),
        ('5', C_C + b'ws'),
        ('6', C_C + b'wjl1'),
        ('7', C_X + b'o' + C_X + b'2'),                            # ace-window, two windows
    ], [
        'Hole 1 SOLVED in 2 keystrokes.  Par 2.',
        'Hole 2 SOLVED in 6 keystrokes.  Par 6.',
        'Hole 3 SOLVED in 4 keystrokes.  Par 4.',
        'Hole 4 SOLVED in 3 keystrokes.  Par 3.',
        'Hole 5 SOLVED in 3 keystrokes.  Par 3.',
        'Hole 6 SOLVED in 5 keystrokes.  Par 5.',
        'Hole 7 SOLVED in 4 keystrokes.  Par 4.',
    ])


def magit_golf(rep):
    with_config(rep, 'magit-golf', 'magit-golf.txt', b'mgolf-hole', [
        ('1', [b'Scc', b'Tidy\x03\x03']),
        ('2', b'\x13S\rs'),                                         # C-s S RET s
        ('3', [b'cw', b'\x13p\x14\x03\x03']),                         # C-s p C-t C-c C-c
        ('4', [b'Xs', b'@~' + ESC + b'\r']),                         # M-RET
        ('5', [b'bs', b'salt\r']),
        ('6', [b'zz\r', b'zp', b'\x0e\r']),                           # C-n RET
        ('7', [b'la', b'n', b'AA\r']),
    ], [f'Hole {n} SOLVED in {k} keystrokes.  Par {k}.'
        for n, k in ((1, 9), (2, 4), (3, 7), (4, 5), (5, 7), (6, 7), (7, 6))])


def magit_nav(rep):
    """The Magit lessons batch can't play: c c, RET on a stash, blame."""
    def body(t, work):
        poem = os.path.join(os.path.dirname(work), 'magit-sandbox', 'cookbook', 'poem.txt')
        for keys, wait in (
                (ESC + b'>\x12END-OF-HELPER\r\x18\x05', 1.5),            # load the helper
                (ESC + b'xmnav-start\r', 4),
                (b'\x13^\\+Label\r\x01s', 2),                              # lesson 3
                (b'\x13^\\+Add a pinch\r\x01\x00\x05s', 2),
                (b'cc', 3),                                                # lesson 4
                (b'Update the notes\x03\x03', 3),
                (ESC + b'xmnav-check\r', 1.5),
                (b'\x13^stash@\r\x01\r', 2),                                # lesson 7
                (ESC + b':(message "STASH %S %S" major-mode (and (string-match-p "Code word: YEAST" (buffer-string)) t))\r', 1),
                (b'\x18\x06' + poem.encode() + b'\r', 2),                     # lesson 6
                (ESC + b'gg4\r', 1),
                (b'\x03' + ESC + b'gb', 3),                                 # C-c M-g b
                (ESC + b':(message "BLAME %s" (magit-git-string "log" "-1" "--format=%an" (oref (magit-current-blame-chunk) orig-rev)))\r', 1),
                (b'q', 1),
                (ESC + b':(message "BLAMING %S" (bound-and-true-p magit-blame-mode))\r', 1)):
            t.send(keys, wait)
        return t.messages(work + '.messages')
    msgs = config_session('magit-nav', 'magit-nav-exercise.txt', body)
    if msgs is not None:
        expect(rep, 'magit-nav', msgs, [
            'Lesson 3: code word SAFFRON.  Lesson 4: code word THYME.',
            'STASH magit-stash-mode t',
            'BLAME Rosemary',
            'BLAMING nil',
        ])


def expect(rep, name, msgs, wanted):
    if not msgs:
        rep.line(False, name, 'no *Messages* captured (Emacs did not start?)')
        return
    for w in wanted:
        rep.line(w in msgs, name, repr(w))
    errs = sorted(set(m.group(0) for m in ERRORS.finditer(msgs)))
    rep.line(not errs, name, 'no Lisp errors after checks', errs or '')


def main(which):
    rep = Report('pty-harness')
    if 'golf' in which:
        golf(rep)
    if 'dired-golf' in which:
        dired_golf(rep)
    if 'config-golf' in which:
        config_golf(rep)
    if 'window-golf' in which:
        window_golf(rep)
    if 'magit-nav' in which:
        magit_nav(rep)
    if 'magit-golf' in which:
        magit_golf(rep)
    return rep.finish()


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:] or ['golf', 'dired-golf', 'config-golf', 'window-golf',
                          'magit-nav', 'magit-golf']))
