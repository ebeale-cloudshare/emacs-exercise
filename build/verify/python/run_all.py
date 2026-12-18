#!/usr/bin/env python3
"""Run every exercise verifier and print a summary.

    python3 build/verify/python/run_all.py           # everything
    python3 build/verify/python/run_all.py --no-pty  # skip the terminal test

Each verifier also runs on its own; see the docstring at the top of each
file.  Nothing here writes to the project: all work happens on copies in
temp dirs.
"""

import filecmp
import os
import subprocess
import sys
import tempfile

from common import EMACS, HERE, ROOT

STEPS = [
    ('info source builds the committed .info', None),
    ('info-nav', ['run_elisp.py', 'info']),
    ('org-mode-nav', ['run_elisp.py', 'org']),
    ('org-babel-nav', ['run_elisp.py', 'babel']),
    ('org-babel-tangle', ['run_elisp.py', 'tangle']),
    ('elisp-intro', ['run_elisp.py', 'elisp-intro']),
    ('dired-nav', ['run_elisp.py', 'dired-nav']),
    ('config-golf', ['run_elisp.py', 'config-golf']),
    ('window-golf', ['run_elisp.py', 'window-golf']),
    ('org-workflow', ['run_elisp.py', 'org-workflow']),
    ('magit-nav', ['run_elisp.py', 'magit-nav']),
    ('magit-golf', ['run_elisp.py', 'magit-golf']),
    ('emacs-regexp', ['verify_regexp.py']),
    ('emacs-golf', ['verify_golf.py']),
    ('dired-golf', ['verify_dired_golf.py']),
    ('pty-harness', ['pty_harness.py']),
]


def info_is_current():
    """Rebuild the Info file from source in a temp dir and compare bytes."""
    with tempfile.TemporaryDirectory() as d:
        out = os.path.join(d, 'out.info')
        r = subprocess.run([sys.executable, os.path.join(ROOT, 'build', 'build-info.py'),
                            os.path.join(ROOT, 'build', 'info-nav-exercise.src'), out],
                           capture_output=True, text=True)
        sys.stdout.write(r.stdout + r.stderr)
        ok = r.returncode == 0 and filecmp.cmp(
            out, os.path.join(ROOT, 'info-nav-exercise.info'), shallow=False)
        print('OK ' if ok else 'BAD', 'build-info.py output is byte-identical'
              ' to info-nav-exercise.info' + ('' if ok else ': rerun build/build-info.py'))
        return ok


def main(args):
    print('Emacs:', EMACS)
    results = []
    for name, cmd in STEPS:
        if name == 'pty-harness' and '--no-pty' in args:
            continue
        print('\n=== %s' % name, flush=True)
        if cmd is None:
            ok = info_is_current()
        else:
            ok = subprocess.run([sys.executable, os.path.join(HERE, cmd[0]), *cmd[1:]]).returncode == 0
        results.append((name, ok))
    print('\n=== summary')
    for name, ok in results:
        print('OK ' if ok else 'BAD', name)
    return 0 if all(ok for _, ok in results) else 1


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
