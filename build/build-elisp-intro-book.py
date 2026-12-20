#!/usr/bin/env python3
"""Build elisp-intro-book/ (the Org edition of the Emacs Lisp Intro).

Reads the Texinfo source in build/elisp-intro-book/ and the checked
exercises in elisp-intro-exercise/, and writes one Org file per chapter
plus index.org.  build-elisp-intro-book.el implements the same
algorithm and must produce byte-identical files: change both.  The
conversion itself is in texi_org_lib.py (and texi-org-lib.el).

Usage: build-elisp-intro-book.py [OUTPUT-DIR]   (default: elisp-intro-book/)
"""

import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import texi_org_lib as tol  # noqa: E402

ROOT = os.path.dirname(HERE)
SRC = os.path.join(HERE, 'elisp-intro-book')
COURSE = os.path.join(ROOT, 'elisp-intro-exercise')
tol.SRC = SRC
tol.PROGRAM = 'build-elisp-intro-book'

TITLE = 'Programming in Emacs Lisp: an interactive Org edition'
SETUP = ('#+PROPERTY: header-args:emacs-lisp :ei-setup (require \'elisp-intro '
         '(expand-file-name "../elisp-intro-exercise/elisp-intro.el"))')

FILE_OF = {'Preface': '00-preface.org', 'Conclusion': '18-conclusion.org',
           'the-the': 'a-the-the.org', 'Kill Ring': 'b-kill-ring.org',
           'Full Graph': 'c-full-graph.org',
           'Free Software and Free Manuals': 'd-free-software.org',
           'GNU Free Documentation License': 'gfdl.org'}
COURSE_OF = {'a-the-the.org': 18, 'c-full-graph.org': 19}
APPENDIX_LETTER = {'a-the-the.org': 'A', 'b-kill-ring.org': 'B',
                   'c-full-graph.org': 'C', 'd-free-software.org': 'D'}


def course_files():
    return sorted(f for f in os.listdir(COURSE) if re.match(r'[0-9][0-9]-.*\.org$', f))


def assign_files(nodes):
    """Give every node a file; return the ordered list of files."""
    chapter_files = [f for f in course_files() if int(f[:2]) <= 17]
    files = []
    current = None
    chapter = 0
    for nd in nodes:
        if tol.level_of(nd) == 0:
            name = nd['name']
            if name in ('Top', 'Index', 'About the Author'):
                current = None if name == 'Index' else 'index.org'
            elif nd['cmd'] == 'chapter' and name != 'Conclusion':
                current = chapter_files[chapter]
                chapter += 1
            else:
                current = FILE_OF[name]
            if current and current not in files and current != 'index.org':
                files.append(current)
        nd['file'] = current
    return files


def chapter_title(nd, file, ctx):
    t = tol.heading_title(ctx, nd['title'])
    if re.match(r'[0-9][0-9]-', file) and file != '00-preface.org':
        return '%d. %s' % (int(file[:2]), t)
    if file in APPENDIX_LETTER:
        return 'Appendix %s: %s' % (APPENDIX_LETTER[file], t)
    return t


def exercises_for(file):
    if re.match(r'[0-9][0-9]-', file):
        num = int(file[:2])
    else:
        num = COURSE_OF.get(file)
    if not num or num > 19:
        return []
    if file == '18-conclusion.org':
        return []
    cf = [f for f in course_files() if int(f[:2]) == num][0]
    with open(os.path.join(COURSE, cf), encoding='utf-8') as f:
        lines = f.read().rstrip('\n').split('\n')
    start = lines.index('* Exercises')
    head = ['* Checked exercises',
            'These come from the short course, [[file:../elisp-intro-exercise/%s][%s]];' % (cf, cf),
            'section numbers in them refer to it.  Passing one here counts there too.']
    return head + lines[start + 1:]


def convert_file(book, file, nds):
    ctx = tol.Ctx(book, file)
    first = nds[0]
    out = ['#+TITLE: ' + chapter_title(first, file, ctx), '#+STARTUP: content', SETUP, '',
           'Part of /%s/; see [[file:index.org][index.org]] for the copyright and licence.' % TITLE,
           'In Info: [[info:eintr#%s][%s]].' % (first['name'], first['name']), '']
    out += tol.node_sections(ctx, nds)
    ex = exercises_for(file)
    if ex:
        out += [''] + ex
    out += tol.footnote_section(ctx)
    return out


def index_file(book, files, titles, copying, about):
    ctx = tol.Ctx(book, 'index.org')
    out = ['#+TITLE: ' + TITLE, '#+STARTUP: showall', SETUP, '',
           '/An Introduction to Programming in Emacs Lisp/, by Robert J. Chassell,',
           'as an Org document: the whole text of the book, with its examples',
           'as source blocks you can run, and checked exercises at the end of',
           'each chapter.  The original is in Info: [[info:eintr#Top][Emacs Lisp Intro]].', '',
           '* How to use this edition',
           '- =C-c C-c= in a source block runs it; =C-x C-e= after an expression',
           '  evaluates just that expression, the way the book describes.  Not',
           '  every block is meant to run on its own: some are fragments of a',
           '  larger function, shown for reading.',
           '- Each chapter ends with /Checked exercises/, shared with the short',
           '  course in [[file:../elisp-intro-exercise/index.org][elisp-intro-exercise/]]: write your code in the =ex-N.M=',
           '  block, then run the check block under it.  Answers are in the',
           '  folded =Answers= heading.  Progress is shared between the two.',
           '- This folder is generated from the book\'s Texinfo source by',
           '  =build/build-elisp-intro-book.el= (or =.py=).  Edits here are lost',
           '  when it is rebuilt; =git checkout elisp-intro-book= undoes them.', '',
           '* Contents']
    for f in files:
        out.append('- [[file:%s][%s]]' % (f, titles[f]))
    out += ['', '* Progress', '#+begin_src emacs-lisp', '(ei-progress)', '#+end_src', '',
            '* Copyright and licence']
    out += tol.run_body(ctx, copying)
    out += ['',
            'This edition is a /Modified Version/ of the book, as the GNU Free',
            'Documentation License defines it, published under the same license',
            '(version 1.3 or any later version; see [[file:gfdl.org][gfdl.org]]).  Copyright © 2026',
            'the emacs-exercise project, for the modifications: the conversion to',
            'Org and the checked exercises, which are part of this Modified',
            'Version.  It has no Invariant Sections; the Front-Cover Text is',
            '“A GNU Manual” and the Back-Cover Text is as in (a) above.  The',
            'original is distributed with GNU Emacs and at',
            '[[https://www.gnu.org/software/emacs/manual/eintr.html]].', '',
            '* History',
            '- 2026: /%s/, published by the emacs-exercise' % TITLE,
            '  project.  Converted to Org from the Texinfo source of the GNU Emacs',
            '  31.0.50 development tree (commit 4047072c7d8); examples made into',
            '  runnable source blocks; checked exercises added at the end of each',
            '  chapter.  Author of the original: Robert J. Chassell.', '',
            '* About the Author']
    out += tol.run_body(ctx, about)
    if ctx.footnotes:
        tol.die('footnote in index material')
    return out


def build(outdir):
    flags = {}
    lines, copying = [], []
    state = {'stack': [], 'copying': False}
    tol.preprocess('emacs-lisp-intro.texi', flags, lines, copying, state)
    nodes = tol.split_nodes(lines)
    for nd in nodes:
        if nd['name']:
            nd['name'] = tol.expand_value(nd['name'], flags)
    files = assign_files(nodes)
    book = {'flags': flags, 'nodes': {}, 'anchors': {}, 'def_ids': {}}
    tol.anchors_and_nodes(book, nodes)
    book['nodes']['Index'] = ('index.org', None)
    os.makedirs(outdir, exist_ok=True)
    titles = {}
    for f in files:
        nds = [nd for nd in nodes if nd['file'] == f]
        out = convert_file(book, f, nds)
        titles[f] = out[0][len('#+TITLE: '):]
        tol.write_file(os.path.join(outdir, f), out)
    about = [nd for nd in nodes if nd['name'] == 'About the Author'][0]['body']
    tol.write_file(os.path.join(outdir, 'index.org'),
                   index_file(book, files, titles, copying, about))


if __name__ == '__main__':
    build(sys.argv[1] if len(sys.argv) > 1 else os.path.join(ROOT, 'elisp-intro-book'))
