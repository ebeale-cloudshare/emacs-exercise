#!/usr/bin/env python3
"""Check the solutions in emacs-regexp-exercise.txt in batch Emacs.

Each SOLUTION section's 'M-x command ARG RET ...' lines are replayed on
that exercise's DATA block, narrowed, the way a learner would.  Exercises
with an EXPECTED block must produce it exactly (after untabify, as
regex-check does).  Counting exercises must give the counts below.

Exercise 01 is isearch practice with no SOLUTION section, so it is not
checked here.

Usage: verify_regexp.py [EXERCISE ...]
"""

import json
import re
import sys

from common import Report, batch, cleanup, lisp_string, scratch_copy

# Counting exercises: exercise -> the how-many results, in order.
EXPECTED_COUNTS = {'02': ['8'], '03': ['8', '28', '18'], '18': ['3']}


def minibuffer_args(rest):
    """Split 'ARG1 RET ARG2 RET' into its arguments; C-q C-j is a newline."""
    p = rest.split(' RET')
    out = [p[0]] + [x[1:] if x.startswith(' ') else x for x in p[1:]]
    return [a.replace('C-q C-j', '\n') for a in out[:-1]]


def replay_forms(n, body):
    L = lisp_string
    ops = []
    for ln in body.split('\n'):
        m = re.match(r'^    (M-x \S+)(.*)$', ln)
        if not m:
            continue
        cmd = m.group(1)[4:]
        a = minibuffer_args(m.group(2)[5:]) if m.group(2).strip() else []
        if cmd == 'replace-regexp':
            form = ('(goto-char (point-min)) (perform-replace %s'
                    ' (query-replace-compile-replacement %s t)'
                    ' nil t nil nil nil (point-min) (point-max))' % (L(a[0]), L(a[1])))
            if n == '16':
                # Solution 16 shows a first attempt, then the corrected
                # command: only the last one is the answer.
                ops = []
        elif cmd == 'how-many':
            form = ('(princ (format "COUNT %%d\\n" (how-many %s (point-min) (point-max))))'
                    % L(a[0]))
        elif cmd == 'toggle-case-fold-search':
            form = '(setq-local case-fold-search nil)'
        elif cmd in ('flush-lines', 'keep-lines'):
            form = '(goto-char (point-min)) (%s %s nil nil t)' % (cmd, L(a[0]))
        elif cmd == 'align-regexp':
            form = ('(align-regexp (point-min) (point-max)'
                    ' (concat "\\\\(\\\\s-*\\\\)" %s) 1 align-default-spacing nil)' % L(a[0]))
        elif cmd == 'sort-regexp-fields':
            form = ('(sort-regexp-fields nil %s %s (point-min) (point-max))'
                    % (L(a[0]), L(a[1])))
        else:
            raise SystemExit('solution %s uses M-x %s, which this verifier does not know'
                             % (n, cmd))
        ops.append(form)
    return ops


def main(only):
    path = scratch_copy('emacs-regexp-exercise.txt')
    try:
        return run(path, only)
    finally:
        cleanup(path)


def run(path, only):
    text = open(path).read()
    sol = text[text.index('\nSOLUTIONS\n'):]
    blocks = re.findall(r'^SOLUTION (\d\d).*?\n(.*?)(?=^SOLUTION |\Z)', sol, re.M | re.S)
    rep = Report('emacs-regexp')
    for n, body in blocks:
        if only and n not in only:
            continue
        ops = replay_forms(n, body)
        if not ops:
            print('-- ', n, 'no M-x commands (isearch exercise), skipped')
            continue
        el = '''(progn (require 'json) (find-file %s)
 (let ((n %d) b e x)
  (goto-char (point-min)) (re-search-forward (format "^--- BEGIN DATA %%02d ---\\n" n))
  (setq b (point))
  (re-search-forward (format "^--- END DATA %%02d ---$" n)) (setq e (match-beginning 0))
  (goto-char (point-min))
  (setq x (when (re-search-forward (format "^--- BEGIN EXPECTED %%02d ---\\n" n) nil t)
            (let ((bb (point))) (re-search-forward "^--- END EXPECTED")
              (buffer-substring-no-properties bb (match-beginning 0)))))
  (setq-local indent-tabs-mode nil) (narrow-to-region b e) (goto-char (point-min))
  %s
  (let ((got (buffer-substring-no-properties (point-min) (point-max))))
    (with-temp-buffer (insert got) (untabify (point-min) (point-max))
      (setq got (buffer-string)))
    (princ (format "RESULT %%s\\n" (json-encode (list got x)))))))''' % (lisp_string(path), int(n), '\n  '.join(ops))
        r = batch(['--eval', el], timeout=20)
        counts = re.findall(r'COUNT (\d+)', r.stdout)
        m = re.search(r'RESULT (.*)', r.stdout)
        if not m:
            rep.line(False, n, 'Emacs error:', r.stderr[-400:])
            continue
        got, exp = json.loads(m.group(1))
        if exp is None:
            want = EXPECTED_COUNTS.get(n)
            rep.line(counts == want, n, 'counts', counts, 'want', want)
        else:
            rep.line(got == exp, n, 'transform',
                     '' if got == exp else '\n%s--- expected ---\n%s' % (got, exp))
    return rep.finish()


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
