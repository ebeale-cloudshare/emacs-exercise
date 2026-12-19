#!/usr/bin/env python3
"""Build elisp-intro-book/ (the Org edition of the Emacs Lisp Intro).

Reads the Texinfo source in build/elisp-intro-book/ and the checked
exercises in elisp-intro-exercise/, and writes one Org file per chapter
plus index.org.  build-elisp-intro-book.el implements the same
algorithm and must produce byte-identical files: change both.

Usage: build-elisp-intro-book.py [OUTPUT-DIR]   (default: elisp-intro-book/)
"""

import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
SRC = os.path.join(HERE, 'elisp-intro-book')
COURSE = os.path.join(ROOT, 'elisp-intro-exercise')

TITLE = 'Programming in Emacs Lisp: an interactive Org edition'
SETUP = ('#+PROPERTY: header-args:emacs-lisp :ei-setup (require \'elisp-intro '
         '(expand-file-name "../elisp-intro-exercise/elisp-intro.el"))')

# Conditionals: kept (as Info would) or dropped.
KEEP = {'ifnottex', 'ifinfo', 'ifnothtml'}
DROP = {'iftex', 'ifhtml', 'ifnotinfo', 'tex', 'html', 'ignore', 'titlepage', 'direntry'}
# Whole lines that carry nothing for Org.
DROP_LINE = {'setfilename', 'settitle', 'syncodeindex', 'finalout', 'smallbook',
             'afourpaper', 'dircategory', 'documentencoding', 'headings',
             'evenheading', 'oddheading', 'global', 'shortcontents', 'contents',
             'printindex', 'insertcopying', 'bye', 'need', 'noindent', 'sp',
             'page', 'cindex', 'findex', 'vindex', 'kindex', 'group',
             'fonttextsize', 'hyphenation', 'flushright', 'vskip'}
LEVEL = {'top': 0, 'chapter': 0, 'unnumbered': 0, 'appendix': 0,
         'section': 1, 'unnumberedsec': 1, 'appendixsec': 1, 'heading': 1,
         'subsection': 2, 'unnumberedsubsec': 2, 'appendixsubsec': 2,
         'subsubsection': 3, 'unnumberedsubsubsec': 3, 'appendixsubsubsec': 3}
SYMBOLS = {'dots': '…', 'enddots': '....', 'result': '⇒', 'expansion': '↦',
           'error': 'error→', 'point': '∗', 'minus': '−', 'bullet': '•',
           'copyright': '©', 'TeX': 'TeX', 'LaTeX': 'LaTeX', 'gnu': 'GNU',
           'equiv': '≡', 'print': '⊣', 'comma': ',', 'tie': ' ',
           'registeredsymbol': '®'}
VERBATIM = {'code', 'samp', 'command', 'env', 'option', 'kbd', 'key', 'file',
            't', 'verb', 'url'}
ITALIC = {'emph', 'i', 'dfn', 'cite', 'var'}
BOLD = {'strong', 'b'}
UNWRAP = {'r', 'w', 'asis', 'acronym', 'abbr', 'sansserif', 'slanted'}
PRE = ' \t\n-(\'"{'
POST = ' \t\n-.,:!?;\'")}\\['
ZWSP = '\u200b'
WS = ' \t\n\r\f\v'


def split_ws(s):
    return [w for w in re.split('[' + WS + ']+', s) if w]


def slug(name):
    return re.sub(r'[^a-z0-9]+', '-', name.lower()).strip('-')


def die(msg):
    sys.stderr.write('build-elisp-intro-book: %s\n' % msg)
    sys.exit(1)


# ---------------------------------------------------------------- stage A

def read_lines(name):
    with open(os.path.join(SRC, name), encoding='utf-8') as f:
        return f.read().split('\n')


def preprocess(name, flags, out, copying, state):
    """Append the lines Info would see to OUT (or to COPYING)."""
    for line in read_lines(name):
        s = line.strip(WS)
        m = re.match(r'@([a-zA-Z]+)', s)
        cmd = m.group(1) if m else None
        stack = state['stack']
        if cmd in KEEP or cmd in DROP or cmd in ('ifset', 'ifclear'):
            if cmd in KEEP:
                stack.append(True)
            elif cmd in DROP:
                stack.append(False)
            else:
                flag = split_ws(s)[1]
                stack.append((flag in flags) == (cmd == 'ifset'))
            continue
        if cmd == 'end':
            what = split_ws(s)[1] if len(split_ws(s)) > 1 else ''
            if what in KEEP or what in DROP or what in ('ifset', 'ifclear'):
                stack.pop()
                continue
            if what == 'copying' and all(stack):
                state['copying'] = False
                continue
        if not all(stack):
            continue
        if cmd in ('c', 'comment') or s.startswith('\\input'):
            continue
        if cmd == 'set':
            parts = s.split(None, 2)
            flags[parts[1]] = parts[2] if len(parts) > 2 else ''
            continue
        if cmd == 'clear':
            flags.pop(split_ws(s)[1], None)
            continue
        if cmd == 'include':
            preprocess(split_ws(s)[1], flags, out, copying, state)
            continue
        if cmd == 'copying':
            state['copying'] = True
            continue
        if cmd in DROP_LINE or s == '@end group' or s == '@end flushright':
            continue
        (copying if state['copying'] else out).append(line)


# ---------------------------------------------------------------- inline

def matching_brace(s, i):
    """S[i] is '{'; return the index of its matching '}'."""
    depth = 0
    while i < len(s):
        c = s[i]
        if c == '@' and i + 1 < len(s):
            i += 2
            continue
        if c == '{':
            depth += 1
        elif c == '}':
            depth -= 1
            if depth == 0:
                return i
        i += 1
    die('unbalanced braces in: %r' % s[:80])


def split_args(s):
    args, depth, cur, i = [], 0, '', 0
    while i < len(s):
        c = s[i]
        if c == '@' and i + 1 < len(s):
            cur += s[i:i + 2]
            i += 2
            continue
        if c == '{':
            depth += 1
        elif c == '}':
            depth -= 1
        if c == ',' and depth == 0:
            args.append(cur.strip(WS))
            cur = ''
        else:
            cur += c
        i += 1
    args.append(cur.strip(WS))
    return args


class Ctx:
    """Per-file conversion state."""

    def __init__(self, book, file):
        self.book = book
        self.file = file
        self.footnotes = []


def link_target(ctx, node):
    if node in ctx.book['anchors']:
        f, sl = ctx.book['anchors'][node]
        return sl if f == ctx.file else 'file:%s::%s' % (f, sl)
    if node not in ctx.book['nodes']:
        die('xref to unknown node %r' % node)
    f, sl = ctx.book['nodes'][node]
    if sl is None:
        return 'file:%s' % f
    return '#' + sl if f == ctx.file else 'file:%s::#%s' % (f, sl)


def text_quotes(s):
    return (s.replace('``', '“').replace("''", '”').replace('---', '—')
             .replace('--', '–').replace('`', '‘'))


def parse(ctx, s, mode):
    """Return a list of pieces: strings and ('mark', kind, text) / ('fn', n)."""
    out = []
    buf = ''
    i = 0

    def flush():
        nonlocal buf
        if buf:
            out.append(text_quotes(buf) if mode == 'text' else buf)
            buf = ''

    while i < len(s):
        c = s[i]
        if c == '@' and i + 1 < len(s):
            d = s[i + 1]
            if d in '@{}':
                buf += d
                i += 2
                continue
            if d in '.!?':
                buf += d
                i += 2
                continue
            if d in ':*-/|':
                i += 2
                continue
            if d in ' \t\n':
                buf += ' '
                i += 2
                continue
            m = re.match(r'[A-Za-z]+', s[i + 1:])
            if not m:
                die('odd @ in %r' % s[i:i + 20])
            name = m.group(0)
            j = i + 1 + len(name)
            if j < len(s) and s[j] == '{':
                k = matching_brace(s, j)
                arg = s[j + 1:k]
                i = k + 1
            else:
                arg = None
                i = j
            flush()
            out.extend(command(ctx, name, arg, mode))
            continue
        if c in '{}':
            i += 1
            continue
        buf += c
        i += 1
    flush()
    return out


def plain(ctx, s):
    return resolve(parse(ctx, s, 'code'))


def command(ctx, name, arg, mode):
    if name in SYMBOLS:
        return [SYMBOLS[name]]
    if arg is None:
        die('@%s without braces' % name)
    if name == 'value':
        return [ctx.book['flags'][arg]]
    if name in VERBATIM:
        inner = plain(ctx, arg)
        return [inner] if mode != 'text' else [('mark', 'verbatim', inner)]
    if name == 'var':
        inner = plain(ctx, arg)
        return [inner.upper()] if mode != 'text' else [('mark', 'italic', inner)]
    if name == 'sc':
        return [plain(ctx, arg).upper()]
    if name in ITALIC or name in BOLD:
        inner = plain(ctx, arg)
        kind = 'italic' if name in ITALIC else 'bold'
        return [inner] if mode != 'text' else [('mark', kind, inner)]
    if name in UNWRAP:
        return parse(ctx, arg, mode)
    if name in ('xref', 'pxref', 'ref'):
        a = split_args(arg) + ['', '', '', '']
        node = ' '.join(split_ws(plain(ctx, a[0])))
        label = ' '.join(split_ws(plain(ctx, a[2]))) or node
        if mode != 'text':
            return [label]
        prefix = {'xref': 'See ', 'pxref': 'see ', 'ref': ''}[name]
        if a[3]:
            target = 'info:%s#%s' % (plain(ctx, a[3]), node)
        else:
            target = link_target(ctx, node)
        return [prefix, '[[%s][%s]]' % (target, label)]
    if name == 'uref':
        a = split_args(arg) + ['']
        url = plain(ctx, a[0])
        label = plain(ctx, a[1])
        return ['[[%s][%s]]' % (url, label) if label else '[[%s]]' % url]
    if name == 'email':
        addr = plain(ctx, split_args(arg)[0])
        return ['[[mailto:%s][%s]]' % (addr, addr)]
    if name == 'anchor':
        return ['<<%s>>' % slug(plain(ctx, arg))]
    if name == 'fnref':
        return [('fn', int(arg))]
    die('unknown command @%s' % name)


def extract_footnotes(ctx, lines):
    """Move each @footnote{...} body into CTX.footnotes; leave @fnref{N}."""
    text = '\n'.join(lines)
    out = ''
    while True:
        k = text.find('@footnote{')
        if k < 0:
            break
        j = k + len('@footnote')
        e = matching_brace(text, j)
        ctx.footnotes.append(text[j + 1:e])
        out += text[:k] + '@fnref{%d}' % len(ctx.footnotes)
        text = text[e + 1:]
    return (out + text).split('\n')


def resolve(pieces):
    out = ''
    for n, p in enumerate(pieces):
        if isinstance(p, str):
            out += p
            continue
        if p[0] == 'fn':
            out += '[fn:%d]' % p[1]
            continue
        _, kind, text = p
        if text == '':
            continue
        nxt = None
        if n + 1 < len(pieces):
            q = pieces[n + 1]
            if isinstance(q, str):
                nxt = q[:1] or None
            else:
                nxt = '['
        prev = out[-1:] or None
        if kind == 'verbatim':
            marker = '=' if '=' not in text else ('~' if '~' not in text else None)
        else:
            marker = '/' if kind == 'italic' else '*'
        ok = (marker is not None and text.strip(WS) == text and text.count('\n') <= 1
              and (prev is None or prev in PRE) and (nxt is None or nxt in POST))
        if ok:
            out += marker + text + marker
        elif kind == 'verbatim':
            out += '‘' + text + '’'
        else:
            out += text
    return out


def escape_line(line):
    if re.match(r'(\*+([ \t\n\r\f\v]|$)|#\+|:([ \t\n\r\f\v]|$)|\||[-+]([ \t\n\r\f\v]|$)|[0-9]+[.)]([ \t\n\r\f\v]|$))', line):
        return ZWSP + line
    return line


def escape_block_line(line):
    return re.sub(r'^([ \t]*)(,*(\*|#\+))', r'\1,\2', line)


# ---------------------------------------------------------------- stage B

def split_nodes(lines, flags):
    """Return a list of nodes: dicts with name, cmd, title, body (lines)."""
    nodes = []
    cur = None
    pending = None
    for line in lines:
        s = line.strip(WS)
        m = re.match(r'@([a-zA-Z]+)[ \t\n\r\f\v]*(.*)$', s)
        if m and m.group(1) == 'node':
            pending = m.group(2).split(',')[0].strip(WS)
            continue
        if m and m.group(1) in LEVEL:
            cur = {'name': pending, 'cmd': m.group(1), 'title': m.group(2), 'body': []}
            nodes.append(cur)
            pending = None
            continue
        if cur is not None:
            cur['body'].append(line)
    return nodes


def expand_value(name, flags):
    return re.sub(r'@value\{([^}]*)\}', lambda m: flags[m.group(1)], name)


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
        if LEVEL[nd['cmd']] == 0:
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


# ---------------------------------------------------------------- bodies

class Body:
    """Turns the body lines of one file into Org lines."""

    def __init__(self, ctx):
        self.ctx = ctx
        self.out = []
        self.chunk = []
        self.frames = []          # list frames: dict kind, n, fmt, base, cont
        self.pending = None       # prefix for the next text line (list item)

    def indent(self):
        return self.frames[-1]['cont'] if self.frames else ''

    def emit(self, line):
        self.out.append(line)

    def flush(self):
        if not self.chunk:
            return
        text = resolve(parse(self.ctx, '\n'.join(self.chunk), 'text'))
        self.chunk = []
        for line in text.split('\n'):
            line = escape_line(line.strip(WS))
            if self.pending is not None:
                self.emit(self.pending + line)
                self.pending = None
            elif line == '':
                self.emit('')
            else:
                self.emit(self.indent() + line)

    def flush_pending(self):
        self.flush()
        if self.pending is not None:
            self.emit(self.pending.rstrip(WS))
            self.pending = None

    def block(self, kind, lines):
        """An example, lisp or display block."""
        self.flush_pending()
        ind = self.indent()
        if kind == 'display':
            text = resolve(parse(self.ctx, '\n'.join(l.strip(WS) for l in lines), 'text'))
            body = text.split('\n')
            begin, end = '#+begin_verse', '#+end_verse'
        else:
            kept = []
            for l in lines:
                s = l.strip(WS)
                if s.startswith('@exdent '):
                    l = s[len('@exdent '):]
                kept.append(l)
            text = resolve(parse(self.ctx, '\n'.join(kept), 'example'))
            body = text.split('\n')
            if lisp_ok(text):
                begin, end = '#+begin_src emacs-lisp', '#+end_src'
            else:
                begin, end = '#+begin_example', '#+end_example'
        while body and body[0].strip(WS) == '':
            body.pop(0)
        while body and body[-1].strip(WS) == '':
            body.pop()
        self.emit(ind + begin)
        for l in body:
            self.emit((ind + escape_block_line(l)) if l.strip(WS) else '')
        self.emit(ind + end)

    def item(self, rest, extra_terms):
        self.flush_pending()
        fr = self.frames[-1]
        if fr['kind'] == 'itemize':
            prefix = '- '
        elif fr['kind'] == 'enumerate':
            n = fr['n']
            label = str(n) if isinstance(n, int) else n
            prefix = label + '. '
            fr['n'] = n + 1 if isinstance(n, int) else chr(ord(n) + 1)
        else:
            terms = [rest] + extra_terms
            fmt = fr['fmt']
            texts = []
            for t in terms:
                src = '@%s{%s}' % (fmt, t) if fmt and fmt != 'asis' else t
                texts.append(resolve(parse(self.ctx, src, 'text')))
            prefix = '- ' + ', '.join(texts) + ' :: '
            rest = ''
        fr['cont'] = fr['base'] + (' ' * len(prefix) if fr['kind'] != 'table' else '  ')
        self.pending = fr['base'] + prefix
        if rest:
            self.chunk.append(rest)

    def run(self, lines):
        i = 0
        while i < len(lines):
            line = lines[i]
            s = line.strip(WS)
            m = re.match(r'@([a-zA-Z]+)[ \t\n\r\f\v]*(.*)$', s)
            cmd = m.group(1) if m else None
            arg = m.group(2).strip(WS) if m else ''
            if s == '' and self.chunk_balanced():
                self.flush()
                self.emit('')
                i += 1
                continue
            if cmd == 'menu':
                while not lines[i].strip(WS).startswith('@end menu'):
                    i += 1
                i += 1
                continue
            if cmd in ('smallexample', 'example', 'lisp', 'display', 'verbatim'):
                if not self.chunk_balanced():
                    die('block @%s inside braces' % cmd)
                j = i + 1
                while not lines[j].strip(WS).startswith('@end ' + cmd):
                    j += 1
                self.block('display' if cmd == 'display' else 'example', lines[i + 1:j])
                i = j + 1
                continue
            if cmd == 'quotation':
                self.flush_pending()
                self.emit(self.indent() + '#+begin_quote')
                i += 1
                continue
            if cmd in ('itemize', 'enumerate', 'table'):
                self.flush_pending()
                base = self.indent()
                fr = {'kind': cmd, 'base': base, 'cont': base, 'fmt': None, 'n': 1}
                if cmd == 'enumerate' and arg:
                    fr['n'] = int(arg) if re.fullmatch(r'[0-9]+', arg) else arg
                if cmd == 'table':
                    fr['fmt'] = arg.lstrip('@')
                self.frames.append(fr)
                i += 1
                continue
            if cmd == 'item' or cmd == 'itemx':
                extra = []
                j = i + 1
                while (cmd == 'item' and j < len(lines)
                       and lines[j].strip(WS).startswith('@itemx')):
                    extra.append(lines[j].strip(WS)[len('@itemx'):].strip(WS))
                    j += 1
                self.item(arg, extra)
                i = j
                continue
            if cmd == 'end' and arg in ('itemize', 'enumerate', 'table'):
                self.flush_pending()
                self.frames.pop()
                i += 1
                continue
            if cmd == 'end' and arg == 'quotation':
                self.flush_pending()
                self.emit(self.indent() + '#+end_quote')
                i += 1
                continue
            if cmd == 'subsubheading':
                self.flush_pending()
                self.emit('*' + resolve(parse(self.ctx, arg, 'code')) + '*')
                i += 1
                continue
            if cmd in ('center', 'exdent'):
                self.chunk.append(arg)
                i += 1
                continue
            self.chunk.append(line)
            i += 1
        self.flush_pending()
        return self.out

    def chunk_balanced(self):
        text = re.sub(r'@.', '', '\n'.join(self.chunk))
        return text.count('{') == text.count('}')


def lisp_ok(text):
    """True when TEXT reads as Lisp code worth a src block.

    Rejects: example markers (… ⇒ error→ ∗ ↦ ⊣), unbalanced brackets or
    strings, a dot (or a token starting with one, not a number) outside
    parentheses, placeholder symbols (two
    capitals in a row, like TRUE-OR-FALSE-TEST), and a top-level atom
    that shares its line with anything but a comment (prose, keys,
    output).  An empty text is not code either.
    """
    for bad in ('…', '⇒', 'error→', '∗', '↦', '⊣'):
        if bad in text:
            return False
    i, n = 0, len(text)
    depth = []
    data = 0
    prefixed = False
    delim = ' \t\n()[]";\'`,'
    while i < n:
        c = text[i]
        start = i
        if c in ' \t\n':
            i += 1
            continue
        if c == ';':
            while i < n and text[i] != '\n':
                i += 1
            continue
        if c in '\'`':
            prefixed = True
            i += 1
            continue
        if c == ',':
            prefixed = True
            i += 2 if text[i + 1:i + 2] == '@' else 1
            continue
        if c == '#' and text[i + 1:i + 2] == "'":
            prefixed = True
            i += 2
            continue
        if c in '([':
            if not depth:
                data += 1
            depth.append(')' if c == '(' else ']')
            prefixed = False
            i += 1
            continue
        if c in ')]':
            if not depth or depth.pop() != c:
                return False
            i += 1
            continue
        if c == '"':
            i += 1
            while i < n and text[i] != '"':
                i += 2 if text[i] == '\\' else 1
            if i >= n:
                return False
            i += 1
        elif c == '?':
            i += 3 if text[i + 1:i + 2] == '\\' else 2
        else:
            while i < n and text[i] not in delim:
                i += 2 if text[i] == '\\' else 1
            tok = text[start:i]
            dot = tok.startswith('.') and not re.match(r'\.[0-9]', tok)
            if dot and (not depth or depth[-1] != ')'):
                return False
            if re.search(r'[A-Z][A-Z]', tok):
                return False
        if not depth:
            data += 1
            if not prefixed:
                ls = text.rfind('\n', 0, start) + 1
                le = text.find('\n', start)
                le = n if le < 0 else le
                if text[ls:le].split(';')[0].strip(WS) != text[start:i]:
                    return False
        prefixed = False
    return not depth and data > 0


# ---------------------------------------------------------------- files

def heading_title(ctx, title):
    return resolve(parse(ctx, title, 'text'))


def chapter_title(nd, file, ctx):
    t = heading_title(ctx, nd['title'])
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
        return [], None
    if file == '18-conclusion.org':
        return [], None
    cf = [f for f in course_files() if int(f[:2]) == num][0]
    with open(os.path.join(COURSE, cf), encoding='utf-8') as f:
        lines = f.read().rstrip('\n').split('\n')
    start = lines.index('* Exercises')
    sub = lines[start + 1:]
    head = ['* Checked exercises',
            'These come from the short course, [[file:../elisp-intro-exercise/%s][%s]];' % (cf, cf),
            'section numbers in them refer to it.  Passing one here counts there too.']
    return head + sub, cf


def write_file(path, lines):
    text = []
    blank = False
    for l in lines:
        l = l.rstrip(WS)
        if l == '':
            if blank or not text:
                continue
            blank = True
        else:
            blank = False
        text.append(l)
    while text and text[-1] == '':
        text.pop()
    with open(path, 'w', encoding='utf-8', newline='\n') as f:
        f.write('\n'.join(text) + '\n')


def convert_file(book, file, nds):
    ctx = Ctx(book, file)
    first = nds[0]
    title = chapter_title(first, file, ctx)
    out = ['#+TITLE: ' + title, '#+STARTUP: content', SETUP, '',
           'Part of /%s/; see [[file:index.org][index.org]] for the copyright and licence.' % TITLE,
           'In Info: [[info:eintr#%s][%s]].' % (first['name'], first['name']), '']
    for k, nd in enumerate(nds):
        if k > 0:
            lvl = LEVEL[nd['cmd']]
            out.append('')
            out.append('*' * lvl + ' ' + heading_title(ctx, nd['title']))
            if nd['name']:
                out += [':PROPERTIES:', ':CUSTOM_ID: ' + slug(nd['name']), ':END:']
            out.append('')
        out += Body(ctx).run(extract_footnotes(ctx, nd['body']))
    ex, _ = exercises_for(file)
    if ex:
        out += [''] + ex
    if ctx.footnotes:
        out += ['', '* Footnotes']
        n = 0
        while n < len(ctx.footnotes):
            body = Body(ctx).run(ctx.footnotes[n].split('\n'))
            while body and body[0] == '':
                body.pop(0)
            if body:
                body[0] = '[fn:%d] %s' % (n + 1, body[0])
            else:
                body = ['[fn:%d]' % (n + 1)]
            out += [''] + body
            n += 1
    return out


def index_file(book, files, titles, copying, about):
    ctx = Ctx(book, 'index.org')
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
    out += Body(ctx).run(copying)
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
    out += Body(ctx).run(about)
    if ctx.footnotes:
        die('footnote in index material')
    return out


def build(outdir):
    flags = {}
    lines, copying = [], []
    state = {'stack': [], 'copying': False}
    preprocess('emacs-lisp-intro.texi', flags, lines, copying, state)
    nodes = split_nodes(lines, flags)
    for nd in nodes:
        if nd['name']:
            nd['name'] = expand_value(nd['name'], flags)
    files = assign_files(nodes)
    book = {'flags': flags, 'nodes': {}, 'anchors': {}}
    for nd in nodes:
        if not nd['name'] or nd['file'] is None:
            continue
        first = LEVEL[nd['cmd']] == 0
        book['nodes'][nd['name']] = (nd['file'], None if first else slug(nd['name']))
        for l in nd['body']:
            for m in re.finditer(r'@anchor\{([^}]*)\}', l):
                book['anchors'][m.group(1)] = (nd['file'], slug(m.group(1)))
    book['nodes']['Index'] = ('index.org', None)
    os.makedirs(outdir, exist_ok=True)
    titles = {}
    for f in files:
        nds = [nd for nd in nodes if nd['file'] == f]
        out = convert_file(book, f, nds)
        titles[f] = out[0][len('#+TITLE: '):]
        write_file(os.path.join(outdir, f), out)
    about = [nd for nd in nodes if nd['name'] == 'About the Author'][0]['body']
    write_file(os.path.join(outdir, 'index.org'),
               index_file(book, files, titles, copying, about))


if __name__ == '__main__':
    build(sys.argv[1] if len(sys.argv) > 1 else os.path.join(ROOT, 'elisp-intro-book'))
