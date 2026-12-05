# 6. Open issues

## 6.1 Failing checks

The last full run of `tests/scheme/check.sh` (all, typeset-check and
code-lines-check: 64 suites in one process) under femtolisp was made by
#888 on its branch (19 November 2026, Vue on macOS arm64): 6 suites and
22 checks failed, the same 22 checks as under s7 in the same run, none
specific to femtolisp.

| Suite | Failed | Group | Cause |
|---|---|---|---|
| editing | 1 | structure | the order of the suites and the state they leave (one process, #906) |
| math-edit | 5 | enter math | the same |
| misc-modules | 1 | mirrors in a buffer with two views | the same (#906) |
| parse | 6 | highlight fortran | the same: the colours of another language mode |
| kbd-menu | 5 | entering and leaving math, closing windows | the same |
| plugins | 4 | processes: the group of a plugin | timing of pipes and sessions (#874) |

Since then (5 December 2026, `6be3b42d23` with the fix of #921/#1003,
Cocoa on macOS arm64, `-headless`, one process per suite), the suites
base, glue, lists, trees, regexp, tmhtml, htmltm, markdown, latex,
formats, tm-convert, logic-query and convert-more were run: one check
fails, and it is specific to femtolisp:

| Suite | Failed | Group | Cause |
|---|---|---|---|
| base | 1 | local definitions and loops | an internal `define` named as a macro (`with`) does not shadow it: macros are expanded before the internal defines are lowered (6.2) |

From 21 November (`b3881bfcdb`, after #900) to 5 December,
`convert-more` did not end: the memo of the HTML export, a `hashq` table keyed
by the nodes of the tree, was an equal table of femtolisp, which hashes a
deep key with a bound and compares it whole with each key of its chain
(`fl_table_put`, `cyc_compare`); a `<with>` 3000 deep took hours (#921,
#1003). The `hashq` tables are now eq tables (patch 0040, 6.2). Its 3
checks of "html and latex export after a failed serialization" failed
because `symbol->string` wrote any value; it is now an error for a value
which is not a symbol, as in Guile and s7.

The checks which failed only under femtolisp before #888 (`htmltm` "img,
%", the exact rationals; `graphics-edit` "create", the order of a hash
table; `formats`, the verbatim export to iso-8859-1) pass; the known
differences behind the first two are in 6.2.

## 6.2 Differences with Guile

- No exact rationals (`(/ 1 2)` is `0.5`), no bignums (integers have 64 bits;
  larger literals are read inexact).
- Complex numbers are vectors handled by `+ - * / =` through
  `*arith-fallback*`; `number?` is false for them and the other numeric
  functions do not take them.
- `call/cc` is escape-only.
- The stack of Scheme is on the heap and grows (a plain recursion a million
  deep works, as in s7), but a recursion through the builtins which call
  functions (`map`, `for-each`, `sort`...) uses the stack of C: past
  512 KB of its end it is the error `stack-overflow`, as in Guile (patch
  0025, `%guile-error`), which the HTML export catches to cut a document
  nested too deep. The conversions of C++ between trees and lists (`stree->tree`,
  the glue) are recursions of C++ too, with no check, under every Scheme:
  past about 45000 levels (femtolisp) or 50000 (s7) they overflow the stack.
  The collector of femtolisp relocates data nested as deep (lists, vectors,
  closures, hash tables...) without a recursion of C past 1000 levels
  (patches 0037 and 0039, #908). `equal?`, the printer and the equal
  hash tables (which compare their keys with `equal?`) still recurse in C
  through data nested deep: a list or a vector nested a million deep
  overflows the stack of C there (a crash, in a standalone femtolisp); the
  eq tables (`hashq`) do not look into their keys.
- Macros are expanded when code is compiled. Code which runs at expansion time
  (macros with side effects, self-recursive expansions) behaves differently
  from Guile; late calls and deferred expansion errors cover the common cases.
- A late call (a call of a name unknown at compile time) gets the values of
  the local variables: a `set!` of one of them inside the call is lost.
- `:use` does not restrict the visible names.
- The hash tables iterate in another order.
- A table made by `make-hash-table` is an equal table (`hash-ref`,
  `ahash-ref`...), or an eq table when its first use is a `hashq`
  function: its lists, vectors, functions and tables are keys by identity,
  its numbers, characters and strings (which are boxed) by `equal?`
  (patch 0040). An eq table hashes addresses, which the collector
  changes: it is hashed again at its first use after a collection.
  `hashv` is `hash`. The kind is decided once, for good, by the first use
  of the table, a lookup as well as an insertion (a `hashq-ref` on a fresh
  table makes it an eq table); afterwards `hash-ref`, `hash-set!` and
  `ahash-ref` on an eq table compare by identity too. Unlike in Guile,
  `hashq-*` and `hash-*` on one table do not each keep their own
  semantics: a table must be used with one family only (the users of
  `hashq`, the memo of `tmhtml.scm`, `regexp-match.scm` and
  `markdownin.scm`, never mix them).
- An equal table keyed by a table misses that key after a collection:
  the key is hashed by the bytes of the table (`memhash`), which change
  when it is copied (this was so before patch 0040).
- An internal `define` does not shadow a macro of the same name in the
  body which follows (the macros are expanded first).
- Printing a builtin gives `#.car`.

## 6.3 Fragile spots

- Any C or C++ code which keeps a raw `fltm_value` across an allocation is a
  bug; use `tmscm` in C++ and femtolisp's stack in C.
- A `longjmp` over a C++ frame with live `tmscm`s corrupts the list of roots;
  only `fl_core.c` and the glue wrapper may let femtolisp errors propagate.
- The compatibility layer must not redefine glue functions.
- `heapsize` is 32 bits: the heap is capped at 1 GB.

## 6.4 Next steps

- The cache of compiled files: its format number (`%cache-format` in
  `boot-femtolisp.scm`) must be increased when the code which compiles
  (`boot-femtolisp.scm`, the late calls...) changes in a way the key does
  not see.
- Test CMake, Linux, Windows and the WebAssembly build (llt builds on any
  architecture, but this was only tested on macOS arm64).
- Try plugins and user code written for Guile.
- Run the integration suites and the documentation checks.
