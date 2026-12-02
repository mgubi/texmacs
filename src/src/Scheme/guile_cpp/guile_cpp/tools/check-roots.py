#!/usr/bin/env python3
# check-roots.py [DIR]: list the containers of the heap of C++ which hold
# Scheme objects and are not rooted_array (see ../README, "Roots"): TeXmacs
# array, hashmap, hashset, list, pair, tuple, std::vector of SCM, of
# pointers to heap objects (*Obj*), or of the structures of guile_cpp which
# hold them; also new SCM[...] and auto copies of arrays, and the raw
# pointers declared from as_obj or alloc (T* x = as_obj<T> (...), auto* x:
# in WebAssembly only an obj_ptr is in memory, value.hpp). The members of
# the heap objects (struct ...Obj : Obj in scm.hpp, traced by the
# collector) are not listed. A container which is kept says why on its
# line, "not a root: <reason>". DIR is the folder of the binding (default:
# the one of this script); exit status 1 if anything is listed.
# --self-test: check that the cases of selftest/ (planted by an audit) are
# all found, but the two which are not roots
import os,re,sys,glob
here=os.path.dirname(os.path.abspath(__file__))
selftest = len(sys.argv)>1 and sys.argv[1]=='--self-test'
if selftest: top=os.path.join(here,'selftest')
else: top=os.path.abspath(sys.argv[1]) if len(sys.argv)>1 else os.path.dirname(os.path.dirname(here))
files=sorted(glob.glob(os.path.join(top,'guile_cpp','src','*.cpp')))+ \
      sorted(glob.glob(os.path.join(top,'guile_cpp','include','guile_cpp','*.hpp')))+ \
      [f for f in (os.path.join(top,'guile_cpp_tm.cpp'),os.path.join(top,'guile_cpp_tm.hpp')) if os.path.exists(f)]
elem=re.compile(r'\bSCM\b|\w*Obj\s*\*|\b(LocalVar|UpvalInfo|NamedLoopInfo|OuterCekBinding|EnvBinding|SrcInfo|VmFrameSnap|VmFrame|SubrFn|SmobTypeInfo|SmallScmVec)\b')
cont=re.compile(r'(?<![\w:])(std::vector|array|hashmap|hashset|list|pair|tuple)\s*<')
def targs(s,i):
    d=0
    for j in range(i,len(s)):
        if s[j]=='<': d+=1
        elif s[j]=='>':
            d-=1
            if d==0: return s[i+1:j], j+1
    return None, len(s)
bad=0
found=set()
for f in files:
    lines=open(f).read().split('\n')
    depth=0; obj_depth=None
    for n,l in enumerate(lines,1):
        code=l.split('//')[0]
        m=re.search(r'\bstruct\s+\w*Obj\b[^;{]*:\s*Obj\b',code)
        if m and obj_depth is None: obj_depth=depth
        in_obj = obj_depth is not None and depth>obj_depth or (m is not None)
        depth+=code.count('{')-code.count('}')
        if obj_depth is not None and depth<=obj_depth and not m: obj_depth=None
        if 'not a root:' in l or in_obj: continue
        c=re.sub(r'rooted_array\s*<[^;]*?>\s*\w+','',code)
        hit=False
        for mm in cont.finditer(c):
            if c[:mm.start()].rstrip().endswith('rooted_array'): continue
            a,end=targs(c,mm.end()-1)
            if a is None or not elem.search(a): continue
            rest=c[end:]
            # a declarator: name, maybe after * or &, then = ; ( { , : [ ) or end
            if re.match(r'\s*[*&]*\s*[A-Za-z_]\w*\s*([=;({,:\[)]|$)',rest): hit=True
        if re.search(r'\bnew\s+SCM\s*\[',c): hit=True
        if re.search(r'\bauto\s*[&*]?\s*\w+\s*=\s*(array_from|array_fill|array_list|array_splice|copy)\b',c): hit=True
        if re.search(r'\bauto\s*[&*]?\s*\w+\s*=\s*[\w.>-]*\.vec\b',c): hit=True
        if re.search(r'(\bauto|\b\w*Obj)\s*\*\s*\w+\s*=\s*[\w.:>()-]*\b(as_obj|alloc)\s*<',c): hit=True
        if hit:
            bad+=1; found.add((os.path.basename(f),n))
            if not selftest: print('%s:%d: %s'%(os.path.relpath(f,top),n,l.strip()))
if selftest:
    # the planted lines: every declaration of a container, but notroot
    # (no Scheme value) and the one which says why it is not a root
    expected=set()
    for f in files:
        for n,l in enumerate(open(f).read().split('\n'),1):
            if re.search(r'array|hashmap|hashset|list<|tuple<|vector<|new SCM|auto',l) \
               and 'notroot' not in l and 'not a root:' not in l:
                expected.add((os.path.basename(f),n))
    missed=sorted(expected-found); extra=sorted(found-expected)
    print('self-test: %d planted, missed %s, extra %s: %s'%(len(expected),missed,extra,'ok' if not missed and not extra else 'FAILED'))
    sys.exit(0 if not missed and not extra else 1)
if bad: sys.exit(1)
print('no unrooted container of objects')
