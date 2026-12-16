#!/usr/bin/env python3
"""Check every hole of emacs-golf.txt in batch Emacs.

For each hole: the spoiler solution, replayed on the START text, must give
the TARGET text exactly, and its key count must equal both the count in the
spoiler line and the hole's par.

F3/F4 keyboard macros can't be recorded in batch, so a solution of the form
'F3 body F4 [M-n F4]' is replayed as the body repeated (1 + n) times, with
F3 inside the body (insert counter) turned into C-x C-k TAB.

Usage: verify_golf.py [HOLE ...]     e.g. verify_golf.py 05 18
"""

import json
import re
import sys

from common import Report, batch, count_keys, lisp_string, project_file, solutions


def emulate_macro(keys):
    k = keys.split()
    if k[0] != 'F3':
        return keys
    i = k.index('F4')
    body, rest = k[1:i], k[i + 1:]
    n = 1 + int(rest[0][2:]) if rest else 1
    return ' '.join(('C-x C-k TAB' if x == 'F3' else x) for _ in range(n) for x in body)


def main(only):
    text = open(project_file('emacs-golf.txt')).read()
    holes = re.findall(r'^==\[ HOLE (\d\d): (.*?) \]== +Par: +(\d+)\n.*?'
                       r'^--- START ---\n(.*?)^--- TARGET ---\n(.*?)^--- END ---$',
                       text, re.M | re.S)
    sols = solutions(text)
    rep = Report('emacs-golf')
    if len(holes) != 20:
        rep.line(False, 'expected 20 holes, found', len(holes))
    for n, title, par, start, target in holes:
        if only and n not in only:
            continue
        claimed, keys = sols[n]
        nk = count_keys(keys)
        el = ('(progn (require (quote json)) (transient-mark-mode 1) (setq kmacro-counter 0)'
              ' (switch-to-buffer (get-buffer-create "golf")) (fundamental-mode)'
              ' (insert %s) (goto-char (point-min))'
              ' (execute-kbd-macro (kbd %s))'
              ' (princ (json-encode (buffer-string))))'
              % (lisp_string(start), lisp_string(emulate_macro(keys))))
        r = batch(['--eval', el], timeout=15)
        try:
            got = json.loads(r.stdout)
        except ValueError:
            got = 'ERROR ' + r.stderr[-300:]
        ok = got == target and nk == claimed == int(par)
        rep.line(ok, n, 'par', par, 'claimed', claimed, 'counted', nk, ':', keys,
                 '' if got == target else '\n  got: %r\n  want: %r' % (got, target))
    return rep.finish()


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
