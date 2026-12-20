#!/usr/bin/env python3
"""Build org-manual-book/ (the Org Manual, one file per chapter).

Reads build/org-manual-book/org.org, the manual's own Org source, and
splits it into one Org file per chapter plus index.org: headings move up
one level, links between chapters become file: links, the Texinfo-only
macros, keywords and properties are expanded or removed, and each
chapter gets the footnotes it uses.  The license text comes from
doclicense.texi through texi_org_lib.py.  build-org-manual-book.el
implements the same algorithm and must produce byte-identical files:
change both.

Usage: build-org-manual-book.py [OUTPUT-DIR]   (default: org-manual-book/)
"""

import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import texi_org_lib as tol  # noqa: E402

ROOT = os.path.dirname(HERE)
SRC = os.path.join(HERE, 'org-manual-book')
tol.SRC = SRC
tol.PROGRAM = 'build-org-manual-book'

TITLE = 'The Org Manual: a chapter-by-chapter edition'
COMMIT = '489c49e190d'
EMACSVER = '31.0.50'
ORGVER = '9.7'            # the {{{version}}} macro: major.minor of lisp/org/org.el (9.7.11)
TODO = '#+todo: REVIEW FIXME | DONE'
EVAL = '#+property: header-args :eval no'
DROP_KEYWORDS = ('cindex', 'vindex', 'kindex', 'findex', 'texinfo', 'attr_texinfo')
PROPERTIES = ('DESCRIPTION', 'APPENDIX', 'INDEX', 'copying', 'UNNUMBERED', 'ALT_TITLE')
RAW = 'example|src|export|comment'     # blocks whose lines are left alone
DEF_BLOCKS = {'defun': 'Function', 'defopt': 'User Option'}


def read_source():
    with open(os.path.join(SRC, 'org.org'), encoding='utf-8') as f:
        return f.read().split('\n')


def block_flags(lines):
    """For each line, whether it is part of a block whose text is not Org."""
    flags = []
    inside = False
    for line in lines:
        if not inside and re.match(r'[ \t]*#\+begin_(%s)([ \t]|$)' % RAW, line):
            inside = True
            flags.append(True)
        elif inside and re.match(r'[ \t]*#\+end_(%s)([ \t]|$)' % RAW, line):
            inside = False
            flags.append(True)
        else:
            flags.append(inside)
    return flags


def drawer_end(lines, i):
    """If lines[i] opens a property drawer, the index after it; else i."""
    if i < len(lines) and lines[i].strip(tol.WS) == ':PROPERTIES:':
        j = i + 1
        while lines[j].strip(tol.WS) != ':END:':
            m = re.match(r'[ \t]*:([A-Za-z_]+):', lines[j])
            if not m or m.group(1) not in PROPERTIES:
                tol.die('unexpected property line %r' % lines[j])
            j += 1
        return j + 1
    return i


def properties(lines, i):
    """The property drawer at lines[i], as a dict."""
    props = {}
    for line in lines[i + 1:drawer_end(lines, i) - 1]:
        m = re.match(r'[ \t]*:([A-Za-z_]+):[ \t]*(.*)$', line)
        props[m.group(1)] = m.group(2).strip(tol.WS)
    return props


def split_chapters(lines, flags):
    """A list of chapters: dicts with title, props, lines, flags."""
    chapters = []
    for i, line in enumerate(lines):
        if not flags[i] and line.startswith('* '):
            title = re.sub(r'[ \t]+:[a-z]+:$', '', line[2:]).strip(tol.WS)
            chapters.append({'title': title, 'props': properties(lines, i + 1),
                             'start': drawer_end(lines, i + 1), 'lines': [], 'flags': []})
        elif chapters and i >= chapters[-1]['start']:
            chapters[-1]['lines'].append(line)
            chapters[-1]['flags'].append(flags[i])
    return chapters


def heading_title(line):
    return re.sub(r'^\*+[ \t]+', '', line).strip(tol.WS)


def assign_files(chapters):
    """Give each kept chapter a file and a label; return them in order."""
    kept = []
    chapter = appendix = 0
    for ch in chapters:
        props = ch['props']
        if 'INDEX' in props or 'copying' in props or ch['title'] in ('Export Setup', 'Footnotes'):
            ch['file'] = None
            continue
        if 'APPENDIX' in props:
            ch['label'] = chr(ord('A') + appendix)
            ch['file'] = '%s-%s.org' % (chr(ord('a') + appendix), tol.slug(ch['title']))
            appendix += 1
        else:
            chapter += 1
            ch['label'] = str(chapter)
            ch['file'] = '%02d-%s.org' % (chapter, tol.slug(ch['title']))
        kept.append(ch)
    return kept


def link_tables(kept):
    """Heading titles and <<targets>> of every kept chapter, mapped to files."""
    headings, targets = {}, {}
    for ch in kept:
        headings.setdefault(ch['title'], (ch['file'], True))
        for line, inb in zip(ch['lines'], ch['flags']):
            if inb:
                continue
            if re.match(r'\*+ ', line):
                # A [[*Title]] link finds the first heading so called.
                headings.setdefault(heading_title(line), (ch['file'], False))
            for m in re.finditer(r'<<([^<>]+)>>', line):
                targets[m.group(1)] = ch['file']
    return headings, targets


def verbatim(text):
    if '=' not in text:
        return '=' + text + '='
    if '~' not in text:
        return '~' + text + '~'
    return text


def expand_macros(text):
    out, pos = '', 0
    # An argument never holds }}}; the ) may be missing ({{{var(X}}}, a typo).
    for m in re.finditer(r'\{\{\{([a-z]+)(\(((?:[^}]|\}[^}]|\}\}[^}])*?)\)?)?\}\}\}', text):
        name, arg = m.group(1), (m.group(3) or '').replace('\\,', ',')
        if name == 'kbd':
            rep = verbatim(arg)
        elif name in ('var', 'cite'):
            rep = '/' + arg + '/'
        elif name == 'version':
            rep = ORGVER
        else:
            rep = m.group(0)
        out += text[pos:m.start()] + rep
        pos = m.end()
    return out + text[pos:]


def rewrite_links(text, file, tables):
    headings, targets = tables
    out, pos = '', 0
    for m in re.finditer(r'\[\[([^\[\]]+)\](\[(.*?)\])?\]', text, re.S):
        path = ' '.join(tol.split_ws(m.group(1)))
        desc = m.group(3)
        rep = m.group(0)
        if text[m.start() - 1:m.start()] in ('=', '~'):
            pass                    # an example of a link, in verbatim text
        elif path.startswith('*'):
            if path[1:] not in headings and path.lstrip('*') in headings:
                path = '*' + path.lstrip('*')     # [[**Title]], a typo in the source
                rep = '[[%s]%s]' % (path, m.group(2) or '')
            if path[1:] not in headings:
                tol.die('link to unknown heading %r' % path)
            f, chapter = headings[path[1:]]
            if chapter:
                rep = '[[file:%s][%s]]' % (f, desc if desc is not None else path[1:])
            elif f != file:
                rep = '[[file:%s::%s][%s]]' % (f, path, desc if desc is not None else path[1:])
        elif path.startswith('#'):
            tol.die('link to a custom id %r' % path)
        elif not re.match(r'[a-zA-Z][a-zA-Z0-9+.-]*:|[./~(]', path):
            f = targets.get(path)
            if f is None and path in headings:
                f = headings[path][0]
            if f is not None and f != file:
                rep = '[[file:%s::%s][%s]]' % (f, path, desc if desc is not None else path)
        out += text[pos:m.start()] + rep
        pos = m.end()
    return out + text[pos:]


def signature(category, options):
    """A defun or defopt block's :options line as a bold Org line."""
    words = tol.split_ws(options)
    args = [w if w.startswith('&') else '/' + w + '/' for w in words[1:]]
    return ' '.join(['*%s:*' % category, verbatim(words[0])] + args)


def convert_text(lines, file, tables):
    """Text lines outside blocks: macros, links, Texinfo-only markup."""
    if not lines:
        return []
    kept = []
    i = 0
    while i < len(lines):
        line = lines[i]
        m = re.match(r'([ \t]*)#\+attr_texinfo: :options (.*)$', line)
        b = re.match(r'[ \t]*#\+begin_(defun|defopt)$', lines[i + 1]) if i + 1 < len(lines) else None
        if m and b:
            kept.append(m.group(1) + signature(DEF_BLOCKS[b.group(1)], m.group(2)))
            i += 2
            continue
        if re.match(r'[ \t]*#\+begin_(defun|defopt)$', line):
            tol.die('defun block without :options: %r' % line)
        if not re.match(r'[ \t]*#\+end_(defun|defopt)$', line) and not re.match(r'[ \t]*#\+(%s):' % '|'.join(DROP_KEYWORDS), line):
            kept.append(line)
        i += 1
    text = '\n'.join(kept)
    text = re.sub(r'@@texinfo:.*?@@', '', text)
    text = expand_macros(text)
    text = rewrite_links(text, file, tables)
    return text.split('\n')


def convert_lines(lines, flags, file, tables):
    """Promote headings, drop their drawers, convert text between blocks."""
    out, seg = [], []
    i = 0
    while i < len(lines):
        line = lines[i]
        if flags[i]:
            out += convert_text(seg, file, tables)
            seg = []
            out.append(line)
            i += 1
            continue
        if re.match(r'\*+ ', line):
            out += convert_text(seg, file, tables)
            seg = []
            out += convert_text([line[1:]], file, tables)
            i = drawer_end(lines, i + 1)
            continue
        seg.append(line)
        i += 1
    out += convert_text(seg, file, tables)
    return out


def footnote_defs(chapters):
    """The definitions in the source's * Footnotes chapter, by label."""
    ch = [c for c in chapters if c['title'] == 'Footnotes'][0]
    defs, cur = {}, None
    for line in ch['lines']:
        m = re.match(r'\[fn:([0-9]+)\]', line)
        if m:
            cur = m.group(1)
            defs[cur] = []
        if cur is not None:
            defs[cur].append(line)
    return defs


def footnotes_for(body, defs, used, file, tables):
    labels = []
    for line in body:
        for m in re.finditer(r'\[fn:([0-9]+)\]', line):
            before = line[m.start() - 1:m.start()]
            if before in ('=', '~') and line[m.end():m.end() + 1] == before:
                continue            # =[fn:1]= is an example, not a reference
            if m.group(1) in defs and m.group(1) not in labels:
                labels.append(m.group(1))
    if not labels:
        return []
    out = ['', '* Footnotes']
    for lab in labels:
        used[lab] = file
        d = defs[lab]
        out += [''] + convert_text(d, file, tables)
    return out


def convert_chapter(ch, tables, defs, used):
    f = ch['file']
    label = ch['label']
    title = ('%s. %s' if re.match(r'[0-9]+$', label) else 'Appendix %s: %s') % (label, ch['title'])
    out = ['#+TITLE: ' + title, '#+STARTUP: content', TODO, EVAL, '',
           'Part of /%s/; see [[file:index.org][index.org]] for the copyright and licence.' % TITLE,
           'In Info: [[info:org#%s][%s]].' % (ch['title'], ch['title']), '']
    if ch['title'] == 'GNU Free Documentation License':
        flags, lic, copying = {}, [], []
        tol.preprocess('doclicense.texi', flags, lic, copying,
                       {'stack': [], 'copying': False})
        book = {'flags': flags, 'nodes': {}, 'anchors': {}, 'def_ids': {}}
        out += tol.run_body(tol.Ctx(book, f), lic)
        return out
    body = convert_lines(ch['lines'], ch['flags'], f, tables)
    return out + body + footnotes_for(body, defs, used, f, tables)


def index_file(kept, titles, copying, tables):
    gfdl = [c['file'] for c in kept if c['title'] == 'GNU Free Documentation License'][0]
    out = ['#+TITLE: ' + TITLE, '#+STARTUP: showall', '',
           '/The Org Manual/, split into one Org file per chapter so each one',
           'opens quickly and folds to its own outline.  The manual\'s source is',
           'already Org; this edition keeps its text and examples as they are.',
           'The original is in Info: [[info:org#Top][Org Mode]].', '',
           '* How to use this edition',
           '- Each chapter opens folded to its headings: =TAB= on a heading',
           '  unfolds it, and =S-TAB= cycles the whole file.  =C-c C-o= on a link',
           '  follows it, into other chapters too; =C-c &= comes back.',
           '- The examples are Org syntax shown as text, so you can copy them',
           '  into a scratch Org buffer and try them.  Source blocks keep the',
           '  original\'s =:eval no=: they are for reading, and =C-c C-c= does',
           '  not run them.',
           '- The manual\'s indexes are in Info: =i= there looks a term up.',
           '- This folder is generated from the manual\'s source by',
           '  =build/build-org-manual-book.el= (or =.py=).  Edits here are lost',
           '  when it is rebuilt; =git checkout org-manual-book= undoes them.', '',
           '* Contents']
    for ch in kept:
        out.append('- [[file:%s][%s]]' % (ch['file'], titles[ch['file']]))
    out += ['', '* Copyright and licence']
    text = convert_lines(copying['lines'], copying['flags'], 'index.org', tables)
    out += [l.replace('\\copy ', '© ') for l in text]
    out += ['',
            'This edition is a /Modified Version/ of the manual, as the GNU Free',
            'Documentation License defines it, published under the same license',
            '(version 1.3 or any later version; see [[file:%s][%s]]).' % (gfdl, gfdl),
            'Copyright © 2026 the emacs-exercise project, for the modifications:',
            'the division into chapter files and the conversion of the',
            'Texinfo-only markup, which are part of this Modified Version.  It has',
            'no Invariant Sections; the Front-Cover Text is “A GNU Manual” and the',
            'Back-Cover Text is as in (a) above.  The original is distributed with',
            'GNU Emacs and at [[https://orgmode.org/manual/]].', '',
            '* History',
            '- 2026: /%s/, published by the emacs-exercise' % TITLE,
            '  project.  Split into chapter files from =doc/misc/org.org= of the',
            '  GNU Emacs %s development tree (commit %s), Org %s;' % (EMACSVER, COMMIT, ORGVER),
            '  Texinfo-only macros, keywords, properties and definition blocks',
            '  rewritten as plain Org or removed.',
            '  Authors of the original: the Org Mode developers.']
    return out


def build(outdir):
    lines = read_source()
    flags = block_flags(lines)
    chapters = split_chapters(lines, flags)
    kept = assign_files(chapters)
    tables = link_tables(kept)
    defs = footnote_defs(chapters)
    used = {}
    os.makedirs(outdir, exist_ok=True)
    titles = {}
    for ch in kept:
        out = convert_chapter(ch, tables, defs, used)
        titles[ch['file']] = out[0][len('#+TITLE: '):]
        tol.write_file(os.path.join(outdir, ch['file']), out)
    unused = [lab for lab in defs if lab not in used]
    if unused:
        tol.die('footnotes never used: %s' % ' '.join(unused))
    copying = [c for c in chapters if 'copying' in c['props']][0]
    tol.write_file(os.path.join(outdir, 'index.org'), index_file(kept, titles, copying, tables))


if __name__ == '__main__':
    build(sys.argv[1] if len(sys.argv) > 1 else os.path.join(ROOT, 'org-manual-book'))
