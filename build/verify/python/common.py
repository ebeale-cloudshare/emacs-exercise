"""Shared helpers for the exercise verifiers.

Every verifier works on throwaway copies of the exercise files in a
temporary directory, so running one never touches the project or creates
a dired-sandbox/ inside it.

Set EMACS to choose the Emacs binary.  The default is the first real
binary (not a wrapper script) named emacs, emacs-30.2-nox or emacs-nox
on PATH.  The checks that load your config need the Emacs build that
compiled your packages: one build's byte code can refer to variables
another build doesn't have.  Give a full path: some builds fail to find
their native-lisp files when started by a bare name.
"""

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
# The batch Elisp checks, shared with the Elisp port.
ELISP = os.path.join(os.path.dirname(HERE), 'elisp')
ROOT = os.path.dirname(os.path.dirname(os.path.dirname(HERE)))


def is_script(path):
    with open(path, 'rb') as f:
        return f.read(2) == b'#!'


def emacs_binary():
    env = os.environ.get('EMACS')
    if env:
        return shutil.which(env) or env
    # The first real binary on PATH named emacs, skipping wrapper scripts
    # (an `emacs' that calls emacsclient, say).  The checks that load your
    # config need the Emacs build that compiled your packages.
    for name in ('emacs', 'emacs-30.2-nox', 'emacs-nox'):
        for d in os.environ.get('PATH', '').split(os.pathsep):
            path = os.path.join(d, name)
            if os.path.isfile(path) and os.access(path, os.X_OK) and not is_script(path):
                return os.path.realpath(path)
    sys.exit('No Emacs found: set EMACS to the full path of an Emacs binary.')


EMACS = emacs_binary()


def project_file(name):
    return os.path.join(ROOT, name)


def scratch_copy(name):
    """Copy a project file or folder into a new temp dir; return the copy's path."""
    d = tempfile.mkdtemp(prefix='emacs-exercise-verify-')
    dst = os.path.join(d, name)
    src = project_file(name)
    if os.path.isdir(src):
        shutil.copytree(src, dst)
    else:
        shutil.copy(src, dst)
    return dst


def cleanup(path):
    """Remove the temp dir that scratch_copy made for PATH."""
    d = os.path.dirname(path)
    if os.path.basename(d).startswith('emacs-exercise-verify-'):
        shutil.rmtree(d, ignore_errors=True)


def batch(args, timeout=30, env=None):
    """Run Emacs in batch mode with -Q and ARGS; return the CompletedProcess."""
    e = dict(os.environ, **(env or {}))
    return subprocess.run([EMACS, '--batch', '-Q', *args], capture_output=True,
                          text=True, stdin=subprocess.DEVNULL, timeout=timeout,
                          env=e)


def lisp_string(s):
    """Quote a Python string as an Emacs Lisp string literal."""
    return json.dumps(s)


TOKEN = re.compile(r'^([CMS]-.+|RET|SPC|TAB|DEL|ESC|F\d+|<.*>)$')


def count_keys(keys):
    """Count keystrokes in a kbd-style solution: named keys count 1,
    plain words count one per character."""
    return sum(1 if TOKEN.match(t) else len(t) for t in keys.split())


def solutions(text):
    """Map hole number -> (claimed count, keys) from 'HOLE NN [k]  keys' lines."""
    return {m[0]: (int(m[1]), m[2].strip())
            for m in re.findall(r'^HOLE (\d\d) \[(\d+)\]\s+(.*)$', text, re.M)}


class Report:
    def __init__(self, name):
        self.name, self.failed = name, 0

    def line(self, ok, *parts):
        if not ok:
            self.failed += 1
        print('OK ' if ok else 'BAD', *parts)

    def finish(self):
        print('%s: %s' % (self.name, 'ALL OK' if not self.failed
                          else '%d FAILED' % self.failed))
        return 1 if self.failed else 0
