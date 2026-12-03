#!/usr/bin/env python3
# check-roots.py [DIR]: list the containers of the heap of C++ which hold
# Scheme objects and are not rooted_array (see ../README, "Roots"): TeXmacs
# array, hashmap, hashset, list, pair, tuple, std::vector of SCM, of
# pointers to heap objects (*Obj*), or of the structures of guile_cpp which
# hold them; also new SCM[...] and auto copies of arrays. And the raw
# pointers to heap objects (in WebAssembly only an obj_ptr is in memory,
# value.hpp): declared from as_obj, alloc, alloc_raw, obj_raw, to_obj or a
# function which returns a pointer to an object (T* x = as_obj<T> (...),
# auto* x = ..., auto x = f (...) when f returns a raw pointer); assigned
# later to a raw pointer declared before (T* x; ... x = ...); any use of
# alloc_raw (only the allocator itself) or of static_cast<T*> (x.to_obj ())
# (only obj_raw and as_obj). The members of the heap objects (struct
# ...Obj : Obj in scm.hpp, traced by the collector) are not listed. A line
# which is kept says why, "not a root: <reason>". DIR is the folder of the
# binding (default: the one of this script); exit status 1 if anything is
# listed.
# And the RawSCM locals live across a call which may collect (see below).
# --self-test: check that the cases of selftest/ (planted by an audit) are
# all found, but those which are not roots: in planted.cpp the lines which
# declare a container or use auto, but notroot and "not a root:"; in the
# files whose first line says "self-test: markers", the lines marked bad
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
# the functions which return a pointer to a heap object, raw (T*) or
# obj_ptr<T>: their results must not go into a raw pointer (obj_raw,
# as_obj, alloc and alloc_raw are templates: listed by name)
retfn=re.compile(r'(\b\w*Obj\s*\*|\bobj_ptr\s*<[^;()=]*>)\s*(?:\w+::)*(\w+)\s*\(')
raw_fns=set(); ptr_fns=set()
for f in files:
    for l in open(f).read().split('\n'):
        for m in retfn.finditer(l.split('//')[0]):
            if m.group(2) in ('operator','if','while','for','switch','return','sizeof'): continue
            (ptr_fns if m.group(1).startswith('obj_ptr') else raw_fns).add(m.group(2))
raw_fns-= {'obj_raw','as_obj','alloc','alloc_raw'}
def alt(names): return '|'.join(sorted(names)) or 'NO_FUNCTION'
pre=r'(?:static_cast\s*<[^;]*?>\s*\(\s*)?[\w.:>()-]*?'
# what gives a pointer to an object (into a declared raw pointer)
src_any=re.compile(pre+r'\b((as_obj|alloc|alloc_raw|obj_raw)\s*<|(to_obj|'+alt(raw_fns|ptr_fns)+r')\s*\()')
# what gives a raw pointer even to auto
src_raw=re.compile(pre+r'\b((alloc_raw|obj_raw)\s*<|(to_obj|'+alt(raw_fns)+r')\s*\()')
rawdecl=re.compile(r'(?<![\w:<])(\w*Obj)\s*\*\s*(?:const\s+)?([A-Za-z_]\w*)\s*(=[^=]|;)|(?<![\w:<])auto\s*\*\s*(?:const\s+)?([A-Za-z_]\w*)\s*=[^=]')
bad=0
found=set()
for f in files:
    lines=open(f).read().split('\n')
    depth=0; obj_depth=None
    raw_names=[]  # (name, depth of its block): the raw pointers declared
    for n,l in enumerate(lines,1):
        code=l.split('//')[0]
        m=re.search(r'\bstruct\s+\w*Obj\b[^;{]*:\s*Obj\b',code)
        if m and obj_depth is None: obj_depth=depth
        in_obj = obj_depth is not None and depth>obj_depth or (m is not None)
        depth+=code.count('{')-code.count('}')
        if obj_depth is not None and depth<=obj_depth and not m: obj_depth=None
        d0=depth-(code.count('{')-code.count('}'))  # the depth before the line
        if not in_obj:
            for mm in rawdecl.finditer(code):
                pfx=code[:mm.start()]
                raw_names.append((mm.group(2) or mm.group(4),d0+pfx.count('{')-pfx.count('}')))
        # (a name goes out of scope when its block closes)
        raw_names=[(nm,d) for (nm,d) in raw_names if d<=depth]
        if in_obj: continue
        if 'not a root:' in l: continue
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
        # a raw pointer declared from an object
        for mm in re.finditer(r'(?<![\w:<])(auto|\w*Obj)\s*\*\s*(?:const\s+)?\w+\s*=\s*',c):
            if src_any.match(c,mm.end()): hit=True
        if re.search(r'\bauto\s*&?\s*\w+\s*=\s*',c):
            mm=re.search(r'\bauto\s*&?\s*\w+\s*=\s*',c)
            if src_raw.match(c,mm.end()): hit=True
        # assigned to a raw pointer declared before: an object, an obj_ptr
        # or another variable (raw = p)
        for nm,_ in raw_names:
            for mm in re.finditer(r'(?<![\w.>:*&])'+re.escape(nm)+r'\s*=(?!=)\s*',c):
                if re.search(r'(\*|\bauto)\s*(const\s+)?$',c[:mm.start()]): continue  # its declaration
                if src_any.match(c,mm.end()) or re.match(r'(obj_ptr\b|[A-Za-z_]\w*\s*[;,)])',c[mm.end():]) \
                   and not re.match(r'(nullptr|NULL)\b',c[mm.end():]): hit=True
        if re.search(r'\balloc_raw\s*<',c): hit=True
        if re.search(r'static_cast\s*<\s*\w+\s*\*\s*>\s*\([^;]*\bto_obj\s*\(',c): hit=True
        if hit:
            bad+=1; found.add((os.path.basename(f),n))
            if not selftest: print('%s:%d: %s'%(os.path.relpath(f,top),n,l.strip()))
# The RawSCM locals (value.hpp): a raw value may not live across a call which
# may collect. For each local declared RawSCM, the lines between its
# declaration and each later use of it (in its block) are searched for a call
# which may allocate, run Scheme or throw (the names below: the allocators,
# cons/list/make_..., call/apply/eval, the errors, sync_gc, which comes before
# them, the slow paths of the VM); a block which ends with a jump (DISPATCH,
# return, goto, throw, an error: its last statement at its own level, not one
# of a nested block, nor under a condition; break and continue go on after the
# switch or the loop) does not reach the later uses
# and is skipped, but for its condition, before its brace. The line of such a call is listed, unless it says "not a root:"
# (the value is kept elsewhere meanwhile, say why). A heuristic: a call
# through another name is not seen, nor a loop which brings a use before the
# call (only the order of the lines counts).
may_collect=re.compile(r'(?<![\w.])(?:[\w.>-]*(?:\.|->))?(alloc\w*|cons\w*|list\w*|make_\w+|call\d?\w*|apply\w*|eval\w*|error|\w+_error|wrong_\w+|out_of_range|throw\w*|sym2var|sync_gc|slow_global_call|bc_slow_\w+|setup_closure_args|bytecode_compile_closure|run_\w+|collect\w*|scm_num_\w+)\s*(<[^;()]*>)?\s*\(')
# (the errors do not return: v.error, wrong_type_arg, vm_stack_overflow...)
jump=re.compile(r'\b(DISPATCH|return|goto|continue|break|throw|error|\w+_error|wrong_\w+|out_of_range|\w+_overflow)\b')
rawdecl_scm=re.compile(r'\bRawSCM\s+([A-Za-z_]\w*\s*(?:\([^;]*?\)|\{[^;]*?\}|=[^,;]*)?(?:\s*,\s*[A-Za-z_]\w*\s*(?:\([^;]*?\)|\{[^;]*?\}|=[^,;]*)?)*)\s*;')
for f in files:
    lines=open(f).read().split('\n')
    code=[l.split('//')[0] for l in lines]
    # the blocks: (line, column) of their braces, and whether their last
    # statement at their own level (not one of a nested block) is a jump
    stack=[]; dead=[]
    for n,c in enumerate(code):
        for col,ch in enumerate(c):
            if ch=='{': stack.append((n,col))
            elif ch=='}' and stack:
                b,bc=stack.pop()
                body='\n'.join(code[b:n+1])
                body=body[bc+1:len(body)-(len(c)-col)]
                # the nested blocks left out
                while True:
                    t=re.sub(r'\{[^{}]*\}',' ',body)
                    if t==body: break
                    body=t
                body=body.rstrip()
                if body.endswith('}') or not body: continue
                k=body.rfind(';')
                stmt=body[body.rfind(';',0,k)+1:k+1] if k>=0 else body
                # a jump under a condition (if/while/for/else, a case label)
                # may not be taken, and break/continue go on after a switch or
                # a loop: such a block does not end with a jump
                st=stmt.strip()
                if re.match(r'(if|while|for|else|do|case\b|default\b)', st) or \
                   re.search(r'\b(break|continue)\b', st):
                    continue
                if jump.search(stmt): dead.append((b,bc,n,col))
    def live(k,u):
        # the text of line k which runs on a path to the use at line u: the
        # parts inside a block which ends with a jump and holds no use left
        # out (the condition before its brace stays)
        t=list(code[k])
        for (b,bc,e,ec) in dead:
            if b<=u<=e or not (b<=k<=e): continue
            lo=bc if k==b else 0; hi=ec+1 if k==e else len(t)
            for i in range(lo,min(hi,len(t))): t[i]=' '
        return ''.join(t)
    for n,c in enumerate(code):
        if not c.strip().startswith('RawSCM') and 'RawSCM' not in c: continue
        m=rawdecl_scm.search(c)
        if not m or re.match(r'\s*(static\s+)?(inline\s+)?RawSCM\s+\w+\s*\([^)]*\)\s*(const\s*)?(noexcept\s*)?\{',c): continue
        names=[re.match(r'\s*([A-Za-z_]\w*)',d).group(1) for d in re.split(r',(?![^()]*\))',m.group(1))]
        # the end of the block of the declaration
        depth=0; end=len(code)-1
        for k in range(n,len(code)):
            depth+=code[k].count('{')-code[k].count('}') if k>n else c[m.end():].count('{')-c[m.end():].count('}')
            if depth<0: end=k; break
        for nm in names:
            use=re.compile(r'(?<![\w.>])'+re.escape(nm)+r'\b(?!\s*\()')
            uses=[k for k in range(n+1,end+1) if use.search(code[k])]
            for u in uses:
                for k in range(n+1,u):
                    if may_collect.search(live(k,u)) and 'not a root:' not in lines[k]:
                        if (os.path.basename(f),k+1) not in found:
                            bad+=1; found.add((os.path.basename(f),k+1))
                            if not selftest: print('%s:%d: RawSCM %s (line %d) live across: %s'%(os.path.relpath(f,top),k+1,nm,n+1,lines[k].strip()))
if selftest:
    # the planted lines: every declaration of a container, but notroot
    # (no Scheme value) and the one which says why it is not a root
    expected=set()
    for f in files:
        ls=open(f).read().split('\n')
        markers='self-test: markers' in ls[0]
        for n,l in enumerate(ls,1):
            if markers:
                if re.search(r'//.*\bbad\b',l): expected.add((os.path.basename(f),n))
            elif re.search(r'array|hashmap|hashset|list<|tuple<|vector<|new SCM|auto',l) \
               and 'notroot' not in l and 'not a root:' not in l:
                expected.add((os.path.basename(f),n))
    missed=sorted(expected-found); extra=sorted(found-expected)
    print('self-test: %d planted, missed %s, extra %s: %s'%(len(expected),missed,extra,'ok' if not missed and not extra else 'FAILED'))
    sys.exit(0 if not missed and not extra else 1)
if bad: sys.exit(1)
print('no unrooted container of objects')
