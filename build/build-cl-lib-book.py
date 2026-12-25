#!/usr/bin/env python3
"""Build cl-lib-book/, the Org edition of the CL-Lib manual.

The work is done by misc_manual_book.py; build-cl-lib-book.el (with
misc-manual-book.el) must produce byte-identical files.

Usage: build-cl-lib-book.py [OUTPUT-DIR]   (default: cl-lib-book/)
"""

import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import misc_manual_book  # noqa: E402

if __name__ == '__main__':
    misc_manual_book.build('cl-lib-book', sys.argv[1] if len(sys.argv) > 1
                           else os.path.join(misc_manual_book.ROOT, 'cl-lib-book'))
