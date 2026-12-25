"""Texinfo to Org conversion shared by the book builders.

The machinery behind build-elisp-intro-book.py and
build-elisp-manual-book.py: reading Texinfo the way Info sees it,
inline markup, nodes, and the bodies of nodes (paragraphs, lists,
tables, blocks, definition entries).  texi-org-lib.el implements the
same algorithm and must give the same results: change both.  Functions
here are in the same order and have the same names as there.  The
builders set SRC (and PROGRAM) first.
"""

import re
import sys

SRC = None
PROGRAM = 'texi-org-lib'

# Conditionals: kept (as Info would) or dropped.
KEEP = {'ifnottex', 'ifinfo', 'ifnothtml'}
DROP = {'iftex', 'ifhtml', 'ifnotinfo', 'tex', 'html', 'ignore', 'titlepage', 'direntry'}
# Whole lines that carry nothing for Org.
DROP_LINE = {'setfilename', 'settitle', 'syncodeindex', 'finalout', 'smallbook',
             'afourpaper', 'dircategory', 'documentencoding', 'headings',
             'evenheading', 'oddheading', 'global', 'shortcontents', 'contents',
             'printindex', 'insertcopying', 'bye', 'need', 'noindent', 'indent', 'sp',
             'page', 'cindex', 'findex', 'vindex', 'kindex', 'group',
             'fonttextsize', 'hyphenation', 'flushright', 'vskip',
             'synindex', 'pindex', 'tindex', 'summarycontents',
             'codequoteundirected', 'codequotebacktick', 'title', 'subtitle', 'author'}
LEVEL = {'top': 0, 'chapter': 0, 'unnumbered': 0, 'appendix': 0,
         'section': 1, 'unnumberedsec': 1, 'appendixsec': 1, 'heading': 1,
         'subsection': 2, 'unnumberedsubsec': 2, 'appendixsubsec': 2, 'subheading': 2,
         'subsubsection': 3, 'unnumberedsubsubsec': 3, 'appendixsubsubsec': 3}
SYMBOLS = {'dots': '…', 'enddots': '....', 'result': '⇒', 'expansion': '↦',
           'error': 'error→', 'point': '∗', 'minus': '−', 'bullet': '•',
           'copyright': '©', 'TeX': 'TeX', 'LaTeX': 'LaTeX', 'gnu': 'GNU',
           'equiv': '≡', 'print': '⊣', 'comma': ',', 'tie': ' ',
           'registeredsymbol': '®', 'click': '→', 'leq': '≤', 'geq': '≥'}
VERBATIM = {'code', 'samp', 'command', 'env', 'option', 'kbd', 'key', 'file',
            't', 'verb', 'url'}
ITALIC = {'emph', 'i', 'dfn', 'cite', 'var'}
BOLD = {'strong', 'b'}
UNWRAP = {'r', 'w', 'asis', 'acronym', 'abbr', 'sansserif', 'slanted', 'math'}
PRE = ' \t\n-(\'"{'
POST = ' \t\n-.,:!?;\'")}\\['
ZWSP = '\u200b'
# Accent commands (@'e and @'{e}): accent, letter, the accented letter.
ACCENTS = '`aà `eè `iì `oò `uù `yỳ `AÀ `EÈ `IÌ `OÒ `UÙ `YỲ `nǹ `NǸ \'aá \'eé \'ií \'oó \'uú \'yý \'AÁ \'EÉ \'IÍ \'OÓ \'UÚ \'YÝ \'nń \'NŃ \'cć \'CĆ "aä "eë "iï "oö "uü "yÿ "AÄ "EË "IÏ "OÖ "UÜ "YŸ ^aâ ^eê ^iî ^oô ^uû ^yŷ ^AÂ ^EÊ ^IÎ ^OÔ ^UÛ ^YŶ ^cĉ ^CĈ ~aã ~eẽ ~iĩ ~oõ ~uũ ~yỹ ~AÃ ~EẼ ~IĨ ~OÕ ~UŨ ~YỸ ~nñ ~NÑ'
WS = ' \t\n\r\f\v'
# Definition commands: the category each one prints, or None when the
# category is the first argument.
DEFS = {'defun': 'Function', 'defmac': 'Macro', 'defspec': 'Special Form',
        'defvar': 'Variable', 'defopt': 'User Option', 'deftypefun': 'Function',
        'deffn': None, 'defvr': None, 'deftp': None, 'deftypefn': None,
        'defmethod': 'Method'}
LISP_ARGS = {'defun', 'defmac', 'defspec', 'deffn', 'defmethod'}
BLOCKS = {'smallexample', 'example', 'lisp', 'smalllisp', 'display', 'verbatim', 'flushleft'}
LISTS = {'itemize', 'enumerate', 'table', 'vtable', 'ftable'}


def split_ws(s):
    return [w for w in re.split('[' + WS + ']+', s) if w]


def slug(name):
    return re.sub(r'[^a-z0-9]+', '-', name.lower()).strip('-')


def die(msg):
    sys.stderr.write('%s: %s\n' % (PROGRAM, msg))
    sys.exit(1)


# ---------------------------------------------------------------- stage A

def read_lines(name):
    import os
    with open(os.path.join(SRC, name), encoding='utf-8') as f:
        return f.read().split('\n')


def preprocess(name, flags, out, copying, state):
    """Append the lines Info would see to OUT (or to COPYING).

    A @macro without parameters, on one line, is expanded where it is
    used; any other @macro stops the build."""
    for line in read_lines(name):
        s = line.strip(WS)
        if state.get('macro') is not None:
            if s == '@end macro':
                mname, body = state['macro']
                if len(body) != 1:
                    die('@macro %s is not one line' % mname)
                state.setdefault('macros', {})[mname] = body[0]
                state['macro'] = None
            else:
                state['macro'][1].append(line)
            continue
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
        if cmd == 'macro':
            m = re.match(r'@macro\s+([a-zA-Z][a-zA-Z0-9-]*)\s*\{\s*\}$', s)
            if not m:
                die('unsupported @macro: %s' % s)
            state['macro'] = [m.group(1), []]
            continue
        if cmd in DROP_LINE or s == '@end group' or s == '@end flushright':
            continue
        for mname, body in state.get('macros', {}).items():
            line = line.replace('@' + mname + '{}', body)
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
        self.level = 0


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
            if d in '`\'"^~':
                braced = s[i + 2:i + 3] == '{'
                base = s[i + 3:i + 4] if braced else s[i + 2:i + 3]
                k = ACCENTS.find(d + base)
                if not base or k < 0 or k % 4 != 0 or (braced and s[i + 4:i + 5] != '}'):
                    die('unknown accent in %r' % s[i:i + 20])
                buf += ACCENTS[k + 2]
                i += 5 if braced else 3
                continue
            m = re.match(r'[A-Za-z]+', s[i + 1:])
            if not m:
                die('odd @ in %r' % s[i:i + 20])
            name = m.group(0)
            j = i + 1 + len(name)
            if name in ('c', 'comment') and (j >= len(s) or s[j] in WS):
                k = s.find('\n', j)
                i = len(s) if k < 0 else k
                continue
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
    if name == 'image':
        a = split_args(arg) + ['', '', '', '', '']
        ext = plain(ctx, a[4])
        path = plain(ctx, a[0]) + (ext if ext else '.png')
        return ['[[file:%s]]' % path if mode == 'text' else path]
    if name == 'discretionary':
        return []
    if name == 'dotless':
        return ['ı' if plain(ctx, arg) == 'i' else 'ȷ']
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

def split_nodes(lines):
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
            cur = {'name': pending, 'cmd': m.group(1), 'title': m.group(2), 'body': [],
                   'file': None}
            nodes.append(cur)
            pending = None
            continue
        if cur is not None:
            cur['body'].append(line)
    return nodes


def expand_value(name, flags):
    return re.sub(r'@value\{([^}]*)\}', lambda m: flags[m.group(1)], name)


def level_of(nd):
    return LEVEL[nd['cmd']]


def anchors_and_nodes(book, nodes):
    """Fill BOOK's nodes and anchors tables from NODES (with files)."""
    for nd in nodes:
        if nd['file'] is None:
            continue
        if nd['name']:
            book['nodes'][nd['name']] = (nd['file'], None if level_of(nd) == 0 else slug(nd['name']))
        for l in nd['body']:
            for m in re.finditer(r'@anchor\{([^}]*)\}', l):
                book['anchors'][m.group(1)] = (nd['file'], slug(m.group(1)))


# ---------------------------------------------------------------- definitions

def def_tokens(s):
    """Split a definition line's arguments; a braced group is one token."""
    toks, cur, depth, i = [], '', 0, 0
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
        if c in WS and depth == 0:
            if cur:
                toks.append(cur)
                cur = ''
        else:
            cur += c
        i += 1
    if cur:
        toks.append(cur)
    return [t[1:-1] if t[0] == '{' and matching_brace(t, 0) == len(t) - 1 else t
            for t in toks]


def def_arg(tok):
    """A Lisp argument: the name between any brackets in italics."""
    if '@' in tok or tok.startswith('&'):
        return tok
    a, b = 0, len(tok)
    while a < b and tok[a] in '[(':
        a += 1
    while b > a and tok[b - 1] in '])':
        b -= 1
    if a == b:
        return tok
    return tok[:a] + '@var{' + tok[a:b] + '}' + tok[b:]


def def_base(cmd):
    if cmd.endswith('x') and cmd[:-1] in DEFS:
        return cmd[:-1]
    return cmd


def def_signature(ctx, cmd, rest):
    """Return (category, signature, name) for a definition line, as Org text."""
    base = def_base(cmd)
    toks = def_tokens(rest)
    cat = DEFS[base]
    typ = None
    if cat is None:
        cat, toks = toks[0], toks[1:]
    if base == 'defmethod':
        cat, toks = 'Method on ' + toks[0], toks[1:]
    if base in ('deftypefn', 'deftypefun'):
        typ, toks = toks[0], toks[1:]
    if not toks:
        die('definition without a name: @%s %s' % (cmd, rest))
    name = toks[0]
    args = [def_arg(t) for t in toks[1:]] if base in LISP_ARGS else toks[1:]
    src = (typ + ' ' if typ else '') + '@code{' + name + '}' + ''.join(' ' + a for a in args)
    return plain(ctx, cat), resolve(parse(ctx, src, 'text')), plain(ctx, name)


def def_id(book, category, name):
    """A CUSTOM_ID for a definition, unique in BOOK."""
    enc = ''.join(c if re.match(r'[a-zA-Z0-9-]$', c) and ord(c) < 128 else '_%x' % ord(c)
                  for c in name)
    base = 'def-' + slug(category) + '-' + enc
    ids = book['def_ids']
    n = ids.get(base, 0) + 1
    ids[base] = n
    return base if n == 1 else '%s-%d' % (base, n)


# ---------------------------------------------------------------- bodies

class Body:
    """Turns the body lines of one node into Org lines."""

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

    def definition(self, cmd, arg):
        """A definition line: a heading for an entry, a bold line for the rest."""
        self.flush_pending()
        cat, sig, name = def_signature(self.ctx, cmd, arg)
        if self.frames or cmd != def_base(cmd):
            self.emit('%s*%s:* %s' % (self.indent(), cat, sig))
            return
        self.emit('')
        self.emit('%s %s: %s :def:' % ('*' * (self.ctx.level + 1), cat, sig))
        self.emit(':PROPERTIES:')
        self.emit(':CUSTOM_ID: ' + def_id(self.ctx.book, cat, name))
        self.emit(':END:')
        self.emit('')

    def multitable(self, lines):
        """Rows of a @multitable as an Org table."""
        self.flush_pending()
        ind = self.indent()
        rows = []
        for line in lines:
            s = line.strip(WS)
            m = re.match(r'@(item|headitem)([ \t\n\r\f\v]+(.*))?$', s)
            if m:
                rows.append([m.group(1) == 'headitem', m.group(3) or ''])
            elif rows and s:
                rows[-1][1] += ' ' + s
        for head, text in rows:
            cells = [resolve(parse(self.ctx, c.strip(WS), 'text')).replace('|', '\\vert{}')
                     for c in split_tab(text)]
            self.emit(ind + '| ' + ' | '.join(cells) + ' |')
            if head:
                self.emit(ind + '|-')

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
            if cmd in BLOCKS:
                if not self.chunk_balanced():
                    die('block @%s inside braces' % cmd)
                j = i + 1
                while not lines[j].strip(WS).startswith('@end ' + cmd):
                    j += 1
                self.block('display' if cmd in ('display', 'flushleft') else 'example',
                           lines[i + 1:j])
                i = j + 1
                continue
            if cmd == 'multitable':
                j = i + 1
                while not lines[j].strip(WS).startswith('@end multitable'):
                    j += 1
                self.multitable(lines[i + 1:j])
                i = j + 1
                continue
            if cmd is not None and def_base(cmd) in DEFS:
                self.definition(cmd, arg)
                i += 1
                continue
            if cmd == 'end' and arg in DEFS:
                self.flush_pending()
                i += 1
                continue
            if cmd == 'quotation':
                self.flush_pending()
                self.emit(self.indent() + '#+begin_quote')
                i += 1
                continue
            if cmd in LISTS:
                self.flush_pending()
                base = self.indent()
                kind = 'table' if cmd in ('vtable', 'ftable') else cmd
                fr = {'kind': kind, 'base': base, 'cont': base, 'fmt': None, 'n': 1}
                if cmd == 'enumerate' and arg:
                    fr['n'] = int(arg) if re.fullmatch(r'[0-9]+', arg) else arg
                if kind == 'table':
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
            if cmd == 'end' and arg in LISTS:
                self.flush_pending()
                self.frames.pop()
                i += 1
                continue
            if cmd == 'end' and arg == 'quotation':
                self.flush_pending()
                self.emit(self.indent() + '#+end_quote')
                i += 1
                continue
            if cmd in ('heading', 'subheading', 'subsubheading'):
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


def split_tab(text):
    """Split a multitable row at @tab."""
    cells, start, i = [], 0, 0
    while i < len(text):
        if text[i] == '@' and i + 1 < len(text):
            if text[i + 1:i + 4] == 'tab' and not re.match(r'[a-zA-Z]', text[i + 4:i + 5]):
                cells.append(text[start:i])
                i += 4
                start = i
            else:
                i += 2
        else:
            i += 1
    cells.append(text[start:])
    return cells


def run_body(ctx, lines):
    return Body(ctx).run(lines)


def element(state):
    """Count one more element of an open list; False if a dot forbids it."""
    if state[1] == 2:
        return False
    if state[1] == 1:
        state[1] = 2
    state[0] += 1
    return True


def lisp_ok(text):
    """True when TEXT reads as Lisp code worth a src block.

    Rejects: example markers (… ⇒ error→ ∗ ↦ ⊣), unbalanced brackets or
    strings, a dot (or a token starting with one, not a number) outside
    parentheses, placeholder symbols (two
    capitals in a row, like TRUE-OR-FALSE-TEST), and a top-level atom
    that shares its line with anything but a comment (prose, keys,
    output).  An empty text is not code either.  Like the reader, it
    also rejects a misplaced dot ((. a), (a . b c), (a .)) and #<...>.
    """
    for bad in ('…', '⇒', 'error→', '∗', '↦', '⊣'):
        if bad in text:
            return False
    i, n = 0, len(text)
    depth = []
    dots = []                 # per open list: [elements so far, dot state 0/1/2]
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
            dots.append([0, 0])
            prefixed = False
            i += 1
            continue
        if c in ')]':
            if not depth or depth.pop() != c or dots.pop()[1] == 1:
                return False
            if dots and not element(dots[-1]):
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
            if tok.startswith('#<'):
                return False
            if tok == '.':
                if dots[-1][0] == 0 or dots[-1][1] != 0:
                    return False
                dots[-1][1] = 1
                prefixed = False
                continue
            if re.search(r'[A-Z][A-Z]', tok):
                return False
        if dots and not element(dots[-1]):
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


def node_sections(ctx, nds, info=None):
    """The Org lines of NDS after the first node's own heading.

    With INFO, the name of an Info manual, each node's heading links to it.
    """
    out = []
    for k, nd in enumerate(nds):
        ctx.level = level_of(nd) if k > 0 else 0
        if k > 0:
            out.append('')
            out.append('*' * level_of(nd) + ' ' + heading_title(ctx, nd['title']))
            if nd['name']:
                out += [':PROPERTIES:', ':CUSTOM_ID: ' + slug(nd['name']), ':END:']
                if info:
                    out += ['', 'In Info: [[info:%s#%s][%s]].' % (info, nd['name'], nd['name'])]
            out.append('')
        out += run_body(ctx, extract_footnotes(ctx, nd['body']))
    return out


def footnote_section(ctx):
    """The * Footnotes heading and bodies for CTX, or []."""
    if not ctx.footnotes:
        return []
    out = ['', '* Footnotes']
    n = 0
    while n < len(ctx.footnotes):
        body = run_body(ctx, ctx.footnotes[n].split('\n'))
        while body and body[0] == '':
            body.pop(0)
        if body:
            body[0] = '[fn:%d] %s' % (n + 1, body[0])
        else:
            body = ['[fn:%d]' % (n + 1)]
        out += [''] + body
        n += 1
    return out
