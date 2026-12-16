"""Build ../info-nav-exercise.info from info-nav-exercise.src.

Usage:  python3 build/build-info.py [SOURCE [OUTPUT]]

Source format:
  * Text before the first @@NODE line is the file preamble.
  * "@@NODE Name|Next: X|Prev: Y|Up: Z" starts a node.  The pointers are
    optional and are written into the node header in the order given.
  * "@@INDEXCOOKIE" marks an index node (so `i' and `I' work).
  * Use plain ASCII.  Do not write the word Note with a leading
    asterisk in prose: Info would turn it into a cross reference.

The script adds the node separators and a tag table.  It checks that
every pointer, menu entry, cross reference and index entry names a
node that exists, and stops with an error if one does not.
"""
import sys,re,os
here=os.path.dirname(os.path.abspath(__file__))
src=sys.argv[1] if len(sys.argv)>1 else os.path.join(here,'info-nav-exercise.src')
out=sys.argv[2] if len(sys.argv)>2 else os.path.join(here,'..','info-nav-exercise.info')
fn='info-nav-exercise.info'
lines=open(src).read().split('\n')
parts=[];cur=[];pre=None;nodes=[]
res=''
chunks=[]  # (name, text)
preamble=[]
for ln in lines:
    if ln.startswith('@@NODE '):
        f=ln[7:].split('|'); name=f[0]; ptrs=f[1:]
        chunks.append([name,ptrs,[]])
    elif chunks:
        chunks[-1][2].append(ln)
    else:
        preamble.append(ln)
buf='\n'.join(preamble).rstrip('\n')+'\n\n'
tags=[]
names=[c[0] for c in chunks]
assert len(set(names))==len(names)
for name,ptrs,body in chunks:
    for pt in ptrs:
        tgt=pt.split(': ',1)[1]
        assert tgt=='(dir)' or tgt in names,(name,tgt)
    off=len(buf.encode())
    tags.append((name,off))
    hdr='File: %s,  Node: %s'%(fn,name)+''.join(',  '+p for p in ptrs)
    b='\n'.join(body).rstrip('\n')+'\n\n'
    b=b.replace('@@INDEXCOOKIE','\x00\x08[index\x00\x08]')
    buf+='\x1f\n'+hdr+'\n\n'+b
buf+='\x1f\nTag Table:\n'+''.join('Node: %s\x7f%d\n'%t for t in tags)+'\x1f\nEnd Tag Table\n'
buf.encode('ascii')
open(out,'w').write(buf)
# check refs
txt='\n'.join(lines)
for m in re.finditer(r'\*[Nn]ote\s+([^:]+)::',txt): assert m.group(1).replace('\n',' ') in names,m.group(1)
for m in re.finditer(r'\*[Nn]ote\s+[^:]+:(?!:)\s+([^.]+)\.',txt): assert m.group(1).replace('\n',' ') in names,m.group(1)
for m in re.finditer(r'^\* ([^:]+)::',txt,re.M): assert m.group(1) in names,m.group(1)
for m in re.finditer(r"^\* (?!Menu:)[^:\n]+:(?!:)[ \t]+([^.\n]+)\.$",txt,re.M): assert m.group(1) in names,m.group(1)
print('ok',len(names),'nodes')
