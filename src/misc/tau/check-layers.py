#!/usr/bin/env python3
###############################################################################
# MODULE     : check-layers.py
# DESCRIPTION: Whether the C++ of Tau keeps to its layers
# COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
###############################################################################
# This software falls under the GNU general public license version 3 or later.
# It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
# in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
###############################################################################
#
# The layers are in misc/tau/layers.txt: a file may include the headers of
# its own layer or of a lower one. The files looked at are those which the
# builds of Tau compile (the core in a worker, the native core, the shell),
# with the headers they reach, the #if of each build evaluated with the
# macros of its config.h. A function declared extern in a file of the
# lower layers (L0-L3) is a dependency which no include shows: it is said
# too.
#
# What is known to be wrong is in misc/tau/layers-allow.txt. The check
# fails on what is wrong and not there, and on what is there and no longer
# wrong: the list only shrinks.
#
#   misc/tau/check-layers.py            check
#   misc/tau/check-layers.py --update   write layers-allow.txt anew
#   misc/tau/check-layers.py --summary  the violations counted by layers
#   misc/tau/check-layers.py --sources N  the files of sources.txt in layer N
#   misc/tau/check-layers.py --trees DIR  the trees of the layers 0-3, from
#                                         which the native build compiles them

import os, re, sys, warnings

warnings.filterwarnings("ignore", category=SyntaxWarning)

HERE = os.path.dirname(os.path.abspath(__file__))
TM = os.path.normpath(os.path.join(HERE, "..", ".."))
SRC = os.path.join(TM, "src")
ALLOW = os.path.join(HERE, "layers-allow.txt")

def read_lines(path):
    with open(path, encoding="utf-8", errors="replace") as f:
        return f.read().split("\n")

# the layers ----------------------------------------------------------------

LAYERS = []
for line in read_lines(os.path.join(HERE, "layers.txt")):
    line = line.split("#")[0].strip()
    if not line: continue
    level, path = line.split()
    LAYERS.append((path, int(level[1:])))
LAYERS.sort(key=lambda p: -len(p[0]))

def layer(rel):
    for path, level in LAYERS:
        if rel == path or (path.endswith("/") and rel.startswith(path)):
            return level
    return None

# the builds ----------------------------------------------------------------

def make_var(makefile, name):
    """The words of a variable of a Makefile (its first :=, with the lines
    which continue it)"""
    text = open(makefile).read().replace("\\\n", " ")
    m = re.search(r"^" + name + r"\s*:?=(.*)$", text, re.M)
    return m.group(1).split() if m else []

def sources_txt():
    return [l.strip() for l in read_lines(os.path.join(HERE, "sources.txt"))
            if l.strip() and not l.startswith("#")]

def shell_sources():
    text = open(os.path.join(HERE, "shell", "Makefile")).read().replace("\\\n", " ")
    m = re.search(r"^SOURCES\s*:=(.*)$", text, re.M)
    line = m.group(1)
    out = re.findall(r"filter-out ([^,]+),", line)
    drop = out[0].split() if out else []
    def dropped(f):
        return any(f.startswith(d[:-1]) if d.endswith("%") else f == d for d in drop)
    rest = re.sub(r"\$\(filter-out[^)]*\)\)", " ", line)
    extra = [w for w in rest.split() if re.search(r"\.(cpp|c|mm)$", w)]
    return [f for f in sources_txt() if not dropped(f)] + extra

BUILDS = [
    ("web", os.path.join(HERE, "config.h"), {"__EMSCRIPTEN__": "1"},
     sources_txt() + ["Tau/tau_host_web.cpp"]),
    ("native", os.path.join(HERE, "native", "config.h"), {"__APPLE__": "1"},
     sources_txt() + ["Tau/tau_native.cpp"]),
    ("shell", os.path.join(HERE, "shell", "config.h"), {"__APPLE__": "1"},
     shell_sources()),
]

INCLUDE_DIRS = make_var(os.path.join(HERE, "Makefile"), "INCLUDE_DIRS")

# the preprocessor, as far as the conditions go -----------------------------

def cond_value(expr, macros):
    """The value of the condition of an #if, or None when it is not known"""
    e = expr.split("//")[0]
    e = re.sub(r"/\*.*?\*/", " ", e)
    e = re.sub(r"defined\s*\(\s*(\w+)\s*\)", lambda m: " 1 " if m.group(1) in macros else " 0 ", e)
    e = re.sub(r"defined\s+(\w+)", lambda m: " 1 " if m.group(1) in macros else " 0 ", e)
    def ident(m):
        v = macros.get(m.group(0))
        if v is None: return "0"
        v = v.strip()
        return v if re.fullmatch(r"-?\d+L?", v) else ("1" if v == "" else "0")
    e = re.sub(r"\b[A-Za-z_]\w*\b", ident, e)
    e = e.replace("&&", " and ").replace("||", " or ")
    e = re.sub(r"!(?!=)", " not ", e)
    e = re.sub(r"(\d+)L\b", r"\1", e)
    try: return bool(eval(e, {}, {}))
    except Exception: return None

def scan(path, macros, define=False):
    """The includes of a file which the build sees (name, line), and its
    lines which it sees; with define, its #define go to macros"""
    includes, seen = [], []
    stack = []  # (taking outside, a branch was taken)
    taking = True
    for nr, line in enumerate(read_lines(path), 1):
        s = line.strip()
        d = re.match(r"#\s*(\w+)\s*(.*)", s)
        if d:
            kw, rest = d.group(1), d.group(2)
            if kw in ("if", "ifdef", "ifndef"):
                if kw == "ifdef": v = rest.split()[0] in macros if rest else True
                elif kw == "ifndef": v = rest.split()[0] not in macros if rest else True
                else: v = cond_value(rest, macros)
                v = True if v is None else v
                stack.append((taking, v))
                taking = taking and v
                continue
            if kw == "elif" and stack:
                outer, done = stack[-1]
                v = cond_value(rest, macros)
                v = True if v is None else v
                taking = outer and not done and v
                stack[-1] = (outer, done or v)
                continue
            if kw == "else" and stack:
                outer, done = stack[-1]
                taking = outer and not done
                stack[-1] = (outer, True)
                continue
            if kw == "endif" and stack:
                taking = stack.pop()[0]
                continue
            if not taking: continue
            if kw == "include":
                m = re.match(r'"([^"]+)"', rest)
                if m: includes.append((m.group(1), nr))
            elif kw == "define" and define:
                m = re.match(r"(\w+)(?:\s+(.*))?$", rest)
                if m: macros[m.group(1)] = (m.group(2) or "").strip()
            elif kw == "undef" and define:
                macros.pop(rest.split()[0], None)
            continue
        if taking: seen.append((nr, line))
    return includes, seen

def resolve(name, frm):
    for base in [os.path.dirname(frm), SRC] + [os.path.join(SRC, d) for d in INCLUDE_DIRS]:
        p = os.path.normpath(os.path.join(base, name))
        if os.path.isfile(p) and p.startswith(SRC + os.sep):
            return p
    return None

EXTERN = re.compile(r"^\s*extern\s+(?!\"C\")[^;=]*?\b(\w+)\s*\([^;]*\)\s*;")
# (a declaration at the start of a line, without extern)
PROTOTYPE = re.compile(r"^(?!static|return|typedef|using|template|friend)[A-Za-z_][\w:<>*& ,]*?\b(\w+)\s*\([^;{}=]*\)\s*(?:const\s*)?;")

def check_build(name, config, platform, sources, found, externs):
    macros = dict(platform)
    scan(config, macros, define=True)
    todo = [os.path.join(SRC, f) for f in sources]
    done = set()
    while todo:
        path = todo.pop()
        if path in done or not os.path.isfile(path): continue
        done.add(path)
        rel = os.path.relpath(path, SRC)
        lv = layer(rel)
        includes, seen = scan(path, macros)
        for inc, nr in includes:
            target = resolve(inc, path)
            if target is None: continue
            todo.append(target)
            trel = os.path.relpath(target, SRC)
            tl = layer(trel)
            if lv is not None and tl is not None and tl > lv:
                found.setdefault("L%d %s -> L%d %s" % (lv, rel, tl, trel), set()).add(name)
        if lv is not None and lv <= 3:
            for nr, line in seen:
                m = EXTERN.match(line) or (rel.endswith(".cpp") and PROTOTYPE.match(line))
                if m: externs.setdefault((lv, rel, m.group(1)), set()).add(name)
    return done

DEFINITION = re.compile(r"^(?:[\w:<>*&]+\s+)*\**(\w+)\s*\([^;]*$")

def defined_where(files):
    """For each function, the layers of the files which define it (TeXmacs
    puts the name of a function at the start of its line)"""
    where = {}
    for path in files:
        if not path.endswith((".cpp", ".c", ".mm")): continue
        rel = os.path.relpath(path, SRC)
        for line in read_lines(path):
            m = DEFINITION.match(line)
            if m and not line.startswith((" ", "\t", "#", "/")):
                where.setdefault(m.group(1), set()).add(layer(rel))
    return where

def upward_externs(externs, files):
    """The extern declarations of a function which only a higher layer
    defines"""
    where = defined_where(files)
    out = {}
    for (lv, rel, fun), builds in externs.items():
        levels = {l for l in where.get(fun, set()) if l is not None}
        if levels and min(levels) > lv:
            out["L%d %s : extern %s (L%d)" % (lv, rel, fun, min(levels))] = builds
    return out

def allowed_lines():
    if not os.path.isfile(ALLOW): return set()
    return {l.strip() for l in read_lines(ALLOW) if l.strip() and not l.startswith("#")}

def make_trees(top):
    """For each layer N of 0-3, the tree top/N: links to the files of src
    of layer N and lower, and to the headers which layers-allow.txt still
    lets the files of layer N include. A file of layer N compiled from
    there finds no other header: misc/tau/native/Makefile does so."""
    files = []
    for root, dirs, names in os.walk(SRC):
        rel_root = os.path.relpath(root, SRC)
        for nm in names:
            rel = os.path.normpath(os.path.join(rel_root, nm))
            lv = layer(rel)
            if lv is not None and lv <= 3: files.append((rel, lv))
    extra = {}
    for line in allowed_lines():
        m = re.match(r"L(\d) \S+ -> L\d (\S+)$", line)
        if m: extra.setdefault(int(m.group(1)), set()).add(m.group(2))
    for n in range(4):
        want = {rel for rel, lv in files if lv <= n} | extra.get(n, set())
        base = os.path.join(top, str(n))
        have = set()
        for root, dirs, names in os.walk(base):
            for nm in names:
                p = os.path.join(root, nm)
                rel = os.path.relpath(p, base)
                if rel in want and os.path.islink(p): have.add(rel)
                else: os.remove(p)
        for rel in want - have:
            p = os.path.join(base, rel)
            os.makedirs(os.path.dirname(p), exist_ok=True)
            os.symlink(os.path.join(SRC, rel), p)
    return 0

def main():
    if "--trees" in sys.argv:
        return make_trees(sys.argv[sys.argv.index("--trees") + 1])
    if "--sources" in sys.argv:
        # the files of sources.txt in layer N (--sources N), for the
        # libraries of misc/tau/native/Makefile
        n = int(sys.argv[sys.argv.index("--sources") + 1])
        for s in sources_txt():
            if layer(s) == n: print(s)
        return 0
    found, externs = {}, {}
    files = set()
    for b in BUILDS:
        files |= check_build(*b, found, externs)
    externs = upward_externs(externs, files)
    unknown = sorted(r for r in (os.path.relpath(f, SRC) for f in files) if layer(r) is None)
    now = set(found) | set(externs)
    if "--summary" in sys.argv:
        count = {}
        for k in found:
            m = re.match(r"L(\d) (\S+?)/.* -> L(\d) (\S+?)/", k)
            key = "L%s %s -> L%s %s" % (m.group(1), m.group(2), m.group(3), m.group(4)) if m else k
            count[key] = count.get(key, 0) + 1
        for k, v in sorted(count.items()): print("%4d  %s" % (v, k))
        print("%d includes upward, %d extern declarations, %d files without a layer"
              % (len(found), len(externs), len(unknown)))
        return 0
    if "--update" in sys.argv:
        with open(ALLOW, "w") as f:
            f.write("# What is known to break the layers of misc/tau/layers.txt\n"
                    "# (misc/tau/check-layers.py --update writes it; it only shrinks)\n")
            for k in sorted(now): f.write(k + "\n")
        print("%s: %d entries" % (os.path.relpath(ALLOW, TM), len(now)))
        return 0
    allowed = allowed_lines()
    new = sorted(now - allowed)
    gone = sorted(allowed - now)
    for k in unknown: print("no layer: " + k)
    for k in new: print("breaks the layers: " + k + "  (" + ", ".join(sorted((found.get(k) or externs.get(k)))) + ")")
    for k in gone: print("fixed, take it out of layers-allow.txt: " + k)
    print("layers: %d known violations, %d new, %d fixed, %d files" %
          (len(allowed & now), len(new), len(gone), len(files)))
    return 1 if new or gone or unknown else 0

sys.exit(main())
