# TeXmacs on guile_cpp

[guile_cpp](https://github.com/PikachuHy/guile_cpp) is GNU Guile 1.8.8
rewritten in C++ by PikachuHy (PR #982): it runs the Guile code of TeXmacs
(`TeXmacs/progs/init-guile.scm` and the same progs as Guile 1.8) without the
old Guile, with a bytecode compiler and VM. It lives on the branch
`wip_guile_cpp`. As a work derived from Guile 1.8.8, it is under the license
of Guile 1.8: the GNU Lesser General Public License, version 2.1 or later
(`src/src/Scheme/guile_cpp/guile_cpp/COPYING.LESSER`), which allows a GPL
program such as TeXmacs to include it.

## Building

```
./configure --with-scheme=guile_cpp ...      # macOS and Linux only
make
```

- guile_cpp is vendored in `src/src/Scheme/guile_cpp/guile_cpp` (sources,
  headers and the Scheme library of Guile 1.8); its `README` gives the
  commit and every change made to it. The makefile compiles its sources as
  `Objects/gcpp_<name>.o` (C++17, the flags of TeXmacs); its tests, its
  benchmarks, its command line and its ARM64 JIT are left out.
- The glue generators run on `Objects/s7-run`, as with femtolisp and Chez.
- `make` copies the Scheme library (`ice-9`, `oop`, `srfi`) into
  `TeXmacs/boot/guile_cpp` (target `GUILE_CPP_DATA`), where the binding
  finds it from `TEXMACS_PATH`: the packages carry it with the TeXmacs
  folder (`INSTALL_DATA` copies it), nothing is compiled in.
- The rest of TeXmacs sees only `guile_cpp/include/guile_cpp/value.hpp`
  (the tagged values and the pairs), through `guile_cpp_tm.hpp`; the other
  headers of guile_cpp are seen by the objects of `src/Scheme/guile_cpp`.
- The CMake build does not know guile_cpp (autotools only).

## In the browser

The browser version builds with guile_cpp (`SCHEME=guile_cpp` of
`misc/wasm/Makefile`, objects in `obj-guile_cpp`, output in
`out-guile_cpp`; see `docs/wasm/README.md`):

```
. misc/wasm/emenv.sh build-wasm
make -C build-wasm -f ../misc/wasm/Makefile SCHEME=guile_cpp -j8 node web
```

- The Scheme library of Guile 1.8 is in the boot package
  (`/texmacs/boot/guile_cpp`); the node build reads the one of
  `TeXmacs/boot/guile_cpp`, which the `node` target copies.
- The collector runs at any allocation, as natively. WebAssembly keeps its
  locals outside the linear memory, where the scan of the stack cannot see
  them, so in this build (`__EMSCRIPTEN__` only) the compiler keeps every
  Scheme value of C++ on the stack of Emscripten, in the memory which the
  scan reads (`emscripten_stack_get_current` to `emscripten_stack_get_base`):
  `SCM` has a user-provided copy constructor and its constructors let its
  address escape (an empty `asm`), so it is passed by reference, returned
  through memory and never promoted to a local of WebAssembly; the pointers
  of `as_obj` and `Heap::alloc` are `obj_ptr<T>`, kept in memory the same
  way (`auto x = as_obj<T> (v)`; `tools/check-roots.py` lists the raw
  pointers to objects: `T* x = ...` and `auto* x = ...` from `as_obj`,
  `alloc`, `to_obj` or a function which returns an object, `x = ...` into a
  raw pointer declared before, `alloc_raw` outside the allocator,
  `static_cast<T*> (x.to_obj ())` outside `as_obj` and `obj_raw`; a line
  which is safe says why, `not a root: ...`). The vendored `README` ("WebAssembly") says why (no
  `--spill-pointers` for i64 values, no ASYNCIFY with the exceptions of
  WebAssembly) and what it costs. Before (until 2 December 2026) the
  collections were deferred to safe points, the start of a call from C++
  into Scheme, and a single call which allocated much (a suite, the import
  of a long Markdown text, a loop in a session) could exhaust the 2 GB;
  `GUILE_CPP_SAFE_POINTS=1` keeps that mode as an option (natively too,
  `=noscan` without the scan of the C stack).
- The sorts (`sort.cpp`) are a merge sort of guile_cpp's own, over a
  rooted copy of the elements with a rooted scratch array, not
  `std::sort`/`std::stable_sort` with a comparator which calls Scheme:
  `restricted-vector-sort!` sorted the vector in place with
  `std::stable_sort`, which merges through a buffer of `malloc`, and an
  element which was only there while the predicate collected was freed
  (natively too: a Bus error with `GUILE_CPP_GC_STRESS=200`); `std::sort`
  (libc++) and `std::stable_sort` (libstdc++, the Linux builds) ran off
  their buffers with `<=`, `string<=?` (menus of TeXmacs sort with `<=`),
  a predicate always true or random. Now any predicate gives a permutation
  of the input and never touches memory outside the buffers; it is the
  merge sort of Guile 1.8 with its splits, so `<=` on equal keys gives the
  order of Guile 1.8 (`sort`, `sort!`, `stable-sort`, `merge`, `merge!` and
  `sorted?` on lists give the same return values as Guile 1.8.7; `sort!`
  of a list rewrites the cars of its pairs where Guile 1.8 relinks them,
  so the variable which held the list differs); the walks of lists check
  their pairs after each call of the predicate and are bounded by the
  lengths at the start (a predicate may make the list circular); a
  circular list given is an error, as in Guile 1.8 (`wrong-type-arg`,
  `out-of-range` for `sorted?`). About twice faster than before. Checks
  in the `base` suite (a collection inside the predicate, non-strict and
  random predicates, a predicate which cuts the list, a circular list).
- Raw values in the hot paths (3 December 2026): keeping every `SCM` in
  memory cost a store and a load at each copy, also of a parameter of an
  inlined predicate. The inline predicates and accessors (`is_pair`,
  `car`, `obj_raw`...) take `const SCM&`; where nothing can collect, the
  hot paths keep `RawSCM` (`value.hpp`: the same bits, in a local of
  WebAssembly, which the collector does not see), the operands of the
  instructions of the VM loop which allocate nothing, the callee of a
  call (kept by its slot of the VM stack), `scm_ilength`; the lambdas of
  the VM loop are always inlined with clang (`GCPP_LAMBDA_INLINE`, the
  browser and macOS: an out-of-line one put its registers in memory; GCC
  has no such attribute for a lambda, there `ensure_stack` and
  `ensure_frames` are always inlined); `VM::apply` calls `<`, `+`... at once (the comparator of the
  sorts went through the evaluator). The rule of `RawSCM` is in the
  vendored `README` ("Roots"); `tools/check-roots.py` lists a `RawSCM`
  which reaches a call which may collect. Under node (ms, median of 3,
  before the values in memory / after / now): fib30 35 / 48 / 41,
  lists300 242 / 449 / 337, strings150 56 / 87 / 76, sort150 430 / 489 /
  177, hash1M 172 / 255 / 228, startup 1.19 / 1.37 / 1.27 s; the
  conversions to PDF give the same pages, 2 to 4% faster. With
  `GUILE_CPP_GC_STRESS=200` and `=1000`: the startup (21 072 collections
  at 200), a reduced benchmark and the three conversions (identical
  pages); the suites base, glue, tm-define (=1000) and markdown, treesit,
  office (=10000) give the results without stress. A raw value held
  across an allocation on purpose traps at the startup with `=10000`.
- A tail call of C++ with an `SCM` argument is no longer a jump there (the
  callee gets the address of a temporary of the caller): a recursion on the
  cdr of a list must be a loop, else a long list exceeds the stack of the
  JavaScript engine (the predicates of lists of the glue).
- The two stacks of the bytecode VM are 8 MB each there (about 260 000
  nested calls), not 256 MB.
- State (2 December 2026): the node build boots in 1.6 s with a warm home,
  as S7 and as before, and converts documents to PDF identical page for
  page to those of S7 and of the build with safe points (the welcome page
  of 21 pages, a manual page of 84, the change log of 33: the same times as
  before, the typesetting dominates). A pure Scheme benchmark (lists, sort,
  strings, hash tables, `fib`) is 25 to 45% slower than with the values in
  locals, and more with the collections it now has inside the call (which
  halve its memory: 500 MB against 970). 30 million `(list i i i)` in one
  `-x`: 470 MB and 62 collections (the build with safe points went past
  1.8 GB and aborted). The regression suites, one TeXmacs per suite
  (`check.sh` on a wrapper which runs the node build): 44 suites, the same
  results as with safe points, but markdown and treesit, which now pass
  (1330 and 1560 MB; they went past 2 GB), and office, which now runs to
  its end with the 12 failures of S7 (it went past 2 GB); every suite takes
  less memory than with S7 but markdown (1330 MB against 1100). With
  `GUILE_CPP_GC_STRESS=1000` (the freed cells poisoned with an address past
  the memory of WebAssembly, where a load traps), 4215 collections at the
  startup (with the escape of `SCM` removed, it traps at once); `=10000`,
  the same PDF, and markdown, office, treesit, tm-define and logic without
  a trap. The page runs in Chrome (headless): it starts in 3 s, with 307 MB
  of WebAssembly memory, as before, types text and formulas, loads the
  84-page document in 1.8 s (1.7 before).
- Deep recursions of C++ (`equal?` or `write` of a list nested 10 000 deep)
  exceed the stack of the JavaScript engine and stop the program
  (RangeError), as with S7, where a Scheme recursion of 10 000 already
  does; guile_cpp gives `stack-overflow` past 260 000 nested calls.

## CI

`.github/workflows/guile-cpp.yml` builds this branch with guile_cpp on
Linux (Ubuntu 24.04, GCC, Qt 6) and macOS (Apple silicon, Qt 6 of
Homebrew), and runs the regression suites and the startup checks; nothing
is packaged. It runs when the branch `guile_cpp_ci` is moved to a state of
`wip_guile_cpp` (`git push origin wip_guile_cpp:guile_cpp_ci`, fast-forward).

## The binding

`src/src/Scheme/guile_cpp/guile_cpp_tm.cpp` implements the `tmscm`
interface, as the other backends. guile_cpp reports its errors and escapes
by C++ exceptions (`guile::SchemeThrow`, `guile::ContinuationEscape`): every
call from TeXmacs into Scheme catches them and returns `(key . args)` as
the Guile backend does. The collector scans the C stack conservatively, as
Guile 1.8, so C++ variables holding Scheme values need no protection.

The guards of the stack: guile_cpp stops with "Stack overflow" when the C
stack is deeper than 5 MB from `start_scheme`; the binding sets
`scheme_stack_low` (`System/Misc/stack_guard.hpp`) to that limit, so that
the guards of TeXmacs stop the recursions of C++ first and a deep document
gives "nesting too deep". An exception of TeXmacs in a glue routine becomes
an error of Scheme (`tmscm_raise_error`); any other exception of C++ which
reaches a call from C++ into Scheme unwinds the frames of `dynamic-wind`
it left and is reported as `(misc-error ...)`.

## Errors

An error which reaches a call from C++ into Scheme (a menu item, a key, a
delayed command, a `-x` expression) is printed as with Guile 1.8: the
position and the expression which failed, and with the debug option
`backtrace` (developer mode, Debug > Backtrace errors, or
`(debug-enable 'backtrace)`) the frames which led to it:

```
Backtrace:
In /path/err.scm:
   10: 0   [probe-outer] (probe-middle x)
    7: 1   [probe-middle] (probe-inner x)
    3: 2   [probe-inner] (car y)

/path/err.scm:3:5: In procedure car in expression (car y):
/path/err.scm:3:5: Wrong type argument in position 1 (expecting pair): 6
```

guile_cpp unwinds its frames with the exception, before the binding sees
it: the stack is read where the error is thrown (`VM::throw_hook`, set by
the binding, which reads it with `capture_error_stack` when no `catch` of
Scheme takes the error before the call from C++). The frames of the
bytecode VM give the expression which they were running from their pc
(the compiler keeps the code range of each expression), those of the
evaluator their applications. The vendored `README` describes the changes
("The stack and the position of an error"). An error which a `catch` of
Scheme takes (the Scheme sessions) prints nothing, as before.

The read positions (`(read-enable 'positions)`) are on, as with Guile 1.8,
for the lists read from files which begin with a symbol (not quoted data,
nor what is read from strings, which has no file): about 100000 entries
after the startup, in a table of 4 MB. The startup took 2% more time
(1.20 s to 1.22 s, 8 MB more), and a loop of calls of subrs in the VM
about 3% more.

The test is the group "error reports" of the `base` suite.

## The containers

guile_cpp is written with the standard library; on this branch its
`std::function`, hash tables, `unique_ptr`, `deque`, `pair`, strings and
vectors are function pointers and the strings, arrays, hashmaps and
hashsets of TeXmacs. A copy of a TeXmacs string or array shares its
contents: the vendored `README` lists every place where a `copy ()` was
added or found unnecessary, and what remains of the standard library
(`<algorithm>`, `<complex>`, `<random>`, `<chrono>`...).

## Open problems

- No CMake build, no Windows. In the browser, pure Scheme code on lists,
  strings and hash tables is still 15 to 40% slower than before the values
  of C++ were kept in memory (above), mostly the collections inside long
  calls, which halve the memory. No CI of the browser build and no
  published page with guile_cpp.
- `(debug-enable 'debug)` only with `DEBUG_ON` (the Guile backend sets it
  always): the evaluator then records the calls of subrs, which slows it
  down, and guile_cpp reads the stack of an error without it. A tail call
  leaves no frame in a backtrace (Guile 1.8 shows the evaluation of the
  caller), and the frames of the evaluator are its applications only.
- Trees used as keys of `equal?` hash tables are hashed by content
  (`hash_blackbox_smob`), Guile 1.8 gives smobs a constant hash.
- Primitives of Guile 1.8 still unbound, used by vendored modules which
  TeXmacs does not load: in ice-9/boot-9 `backtrace`, `fdes->ports`,
  `primitive-move->fdes`, `get-print-state`, `port-with-print-state`,
  `with-traps`, `SIGBUS`; the threads (`call-with-new-thread`,
  `join-thread`, `wait-condition-variable`: ice-9 threads, occam-channel);
  `dynamic-root` (ice-9 serialize); the old debugger (`frame-real?`,
  `frame-number`, `frame-evaluating-args?`, `unmemoize-expr`,
  `memoized-environment`, `guile-trap-features`: ice-9 debugger, debugging).
  ice-9 debugging steps does not load (`(debug-options-interface 'help)`
  gives the bare options, not Guile 1.8's `(name value doc)` entries), nor
  debugging trace (which needs it) and lineio (ice-9 readline is not
  vendored). GOOPS and the srfi modules have no gap.
