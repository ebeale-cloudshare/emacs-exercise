#!/usr/bin/env python3
"""Build eieio-book/, the Org edition of the EIEIO manual.

The work is done by misc_manual_book.py; build-eieio-book.el (with
misc-manual-book.el) must produce byte-identical files.

Usage: build-eieio-book.py [OUTPUT-DIR]   (default: eieio-book/)
"""

import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import misc_manual_book  # noqa: E402

if __name__ == '__main__':
    misc_manual_book.build('eieio-book', sys.argv[1] if len(sys.argv) > 1
                           else os.path.join(misc_manual_book.ROOT, 'eieio-book'))
