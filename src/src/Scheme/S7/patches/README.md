# Local patches to the vendored s7

`../s7.c` is stock s7 (the version in `../s7.h`, from
<https://ccrma.stanford.edu/software/s7/s7.tar.gz>) with these patches,
applied in order. Each one starts with a description; the changed code is
marked `TeXmacs:` in `s7.c`.

| Patch | What |
|---|---|
| `0001-write-long-strings-of-one-character.patch` | `write`/`display` no longer print long strings of one character as `(make-string n c)` |
| `0002-call-site-keeps-closure-only-with-same-body.patch` | fixes a segfault when a call site is given a closure made from new code (reported upstream) |
| `0003-curried-define.patch` | Guile's curried `define`, `(define ((f a) b) ...)` |
| `0004-string-ref-p0-signature-for-webassembly.patch` | `(string-ref s 0)` on a parameter no longer traps in WebAssembly; upstream since s7 5-Oct-2026, drop it then |
| `0005-cache-macro-expansions.patch` | `(*s7* 'cache-macro-expansions?)`: a macro call evaluated again reuses its expansion, as in Guile; off in TeXmacs since 2026-12-10 (`start_scheme` set it on: 2-6% on a LaTeX export, nothing else measurable, 0.4-0.8 GB more memory in the full suites) |
| `0006-unshadow-global.patch` | `s7_unshadow_global`: `define-public` removes the module's binding of a public name, so lookups from other modules go straight to the rootlet (also changes `s7.h`) |
| `0007-no-signal-mask-in-set-jump-info.patch` | `set_jump_info` saves no signal mask (`sigsetjmp (buf, 0)`): a system call less at each `s7_call`, 7 to 10% faster parses with a Scheme scanner of tree-sitter; these jumps never leave a signal handler |
| `0008-grow-heap-by-an-eighth-when-gc-is-off.patch` | a heap whose free cells run out while C++ builds a list (collector held) grows by an eighth, not by 4: a heap of 8M cells became 32M (2.5 GB) at random (#719) |
| `0009-find-cells-of-heap-block-crossing-2gb.patch` | `heap_location` compares unsigned addresses: in 32-bit WebAssembly a heap block crossing 2GB was not found, so `petrify` (a global function taken out of the heap at definition) left the cell in the heap and replaced another: code of global functions was freed and reused (`(if . <free cell!>)` in the menus of kbd-menu) |

To upgrade s7, from `src/src/Scheme/S7`:

    cp /path/to/new/s7/s7.c /path/to/new/s7/s7.h .
    for p in patches/*.patch; do patch -p1 < "$p" || break; done

then check, for each patch, whether upstream has fixed or changed the code
(drop or refresh the patch: make it with
`diff -u --label a/s7.c --label b/s7.c old/s7.c new/s7.c`), rebuild from clean
and run the tests (`src/docs/s7/05-build-and-vendored-s7.md`).
