#!/usr/bin/env python3
"""Check every hole of dired-golf.txt in batch Emacs.

Works on a copy of dired-golf.txt in a temp dir, so the harness builds its
dired-sandbox/ there.  For each hole: load the harness, set the hole up with
dgolf-hole, replay the spoiler solution, and require that the sandbox then
matches the hole's TARGET spec, and that the key count equals both the
count in the spoiler line and the hole's par.

Usage: verify_dired_golf.py [HOLE ...]
"""

import re
import sys

from common import (Report, batch, cleanup, count_keys, lisp_string, scratch_copy,
                    solutions)


def main(only):
    work = scratch_copy('dired-golf.txt')
    try:
        text = open(work).read()
        holes = re.findall(r'^==\[ HOLE (\d\d): (.*?) \]== +Par: +(\d+)', text, re.M)
        sols = solutions(text)
        rep = Report('dired-golf')
        if len(holes) != 17:
            rep.line(False, 'expected 17 holes, found', len(holes))
        for n, title, par in holes:
            if only and n not in only:
                continue
            claimed, keys = sols[n]
            nk = count_keys(keys)
            el = '''(progn (transient-mark-mode 1) (find-file %s)
  (goto-char (point-max)) (search-backward "END-OF-HARNESS") (eval-last-sexp nil)
  (dgolf-hole %d)
  (condition-case e (execute-kbd-macro (kbd %s))
    (error (princ (format "KEYERR %%S\\n" e))))
  (let* ((d (nth 1 dgolf-current)) (h (nth 0 dgolf-current)))
    (princ (format "MATCH %%S\\nSNAP %%S\\n"
                   (dgolf--matches-p d (dgolf--parse (nth 4 h)))
                   (dgolf--snapshot d)))))''' % (lisp_string(work), int(n), lisp_string(keys))
            r = batch(['--eval', el], timeout=30)
            ok = 'MATCH t' in r.stdout and nk == claimed == int(par)
            detail = ''
            if not ok:
                snap = re.search(r'SNAP (.*)', r.stdout)
                err = re.search(r'KEYERR (.*)', r.stdout)
                detail = '\n  ' + (err.group(1) + '\n  ' if err else '') + (
                    snap.group(1) if snap else r.stderr[-300:])
            rep.line(ok, n, 'par', par, 'claimed', claimed, 'counted', nk, ':', keys, detail)
        return rep.finish()
    finally:
        cleanup(work)


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
