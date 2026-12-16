#!/usr/bin/env python3
"""Run one of the batch Elisp verifiers on a scratch copy of its exercise file.

Usage: run_elisp.py NAME      where NAME is info, org, babel or dired-nav
"""

import os
import sys

from common import HERE, batch, cleanup, scratch_copy

TESTS = {
    'info': 'info-nav-exercise.info',
    'org': 'org-mode-nav-exercise.org',
    'babel': 'org-babel-nav-exercise.org',
    'dired-nav': 'dired-nav-exercise.txt',
}


def run(name):
    work = scratch_copy(TESTS[name])
    try:
        r = batch(['-l', os.path.join(HERE, 'verify-lib.el'),
                   '-l', os.path.join(HERE, 'verify-%s.el' % name)],
                  timeout=120, env={'VERIFY_FILE': work})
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
