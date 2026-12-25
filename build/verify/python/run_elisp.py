#!/usr/bin/env python3
"""Run one of the batch Elisp checks on a scratch copy of its exercise file.

The checks themselves live in ../elisp/ (check-*.el), shared with the
Elisp port.

Usage: run_elisp.py NAME      where NAME is one of the keys of TESTS below
"""

import os
import sys

from common import ELISP, batch, cleanup, scratch_copy

TESTS = {
    'info': 'info-nav-exercise.info',
    'org': 'org-mode-nav-exercise.org',
    'babel': 'org-babel-nav-exercise.org',
    'tangle': 'org-babel-tangle-exercise',
    'elisp-intro': 'elisp-intro-exercise',
    'elisp-intro-book': 'elisp-intro-book',
    'elisp-manual-book': 'elisp-manual-book',
    'org-manual-book': 'org-manual-book',
    'eieio-book': 'eieio-book',
    'ert-book': 'ert-book',
    'cl-lib-book': 'cl-lib-book',
    'eieio-course': 'eieio-exercise',
    'ert-course': 'ert-exercise',
    'cl-lib-course': 'cl-lib-exercise',
    'dired-nav': 'dired-nav-exercise.txt',
    'config-golf': 'config-golf.txt',
    'window-golf': 'window-golf.txt',
    'org-workflow': 'org-workflow-exercise.org',
    'magit-nav': 'magit-nav-exercise.txt',
    'magit-golf': 'magit-golf.txt',
}


def run(name):
    work = scratch_copy(TESTS[name])
    try:
        r = batch(['-l', os.path.join(ELISP, 'check-lib.el'),
                   '-l', os.path.join(ELISP, 'check-%s.el' % name)],
                  timeout=600, env={'VERIFY_FILE': work})
        sys.stdout.write(r.stdout)
        if r.returncode and not r.stdout.rstrip().endswith('FAILED'):
            # Crashed before verify-finish: show why.
            sys.stdout.write('BAD %s crashed:\n%s\n' % (name, r.stderr[-800:]))
        return 1 if r.returncode else 0
    finally:
        cleanup(work)


if __name__ == '__main__':
    if len(sys.argv) != 2 or sys.argv[1] not in TESTS:
        sys.exit(__doc__)
    sys.exit(run(sys.argv[1]))
