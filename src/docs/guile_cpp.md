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
- The collector cannot see the values which WebAssembly keeps in its
  locals, so it collects only at safe points: at the start of a call from
  C++ into Scheme which is not inside another one, nothing of Scheme
  running, the arguments of the call rooted (`scheme_call` in the binding,
  `Heap::safe_point`); an allocation which reaches the threshold only notes
  the collection. The vendored `README` says why (no `--spill-pointers` for
  i64 values, no ASYNCIFY with the exceptions of WebAssembly) and what it
  costs: one call into Scheme which allocates much is not collected before
  it returns (about 27 bytes a pair: 10 million pairs in one `-x` take
  275 MB more). Natively, `GUILE_CPP_SAFE_POINTS=1` (or `=noscan`, without
  the scan of the C stack) gives the same mode.
- The two stacks of the bytecode VM are 8 MB each there (about 260 000
  nested calls), not 256 MB.
- State (1 December 2026): the node build boots (1.6 s with a warm home, as
  S7), converts documents to PDF identical page for page to those of the
  S7 build (the welcome page, a manual page of 84 pages: 4.3 s against
  5.3 s). The regression suites, one TeXmacs per suite (`check.sh` on a
  wrapper which runs the node build): 47 suites, the same results as S7
  but for latex, open-formats, links and web-files, which pass with
  guile_cpp and fail with S7, and markdown and treesit, which pass with S7
  and with guile_cpp go past 2 GB (stopped by the watchdog of the tests):
  a suite is one call into Scheme, which is never collected (office goes
  past 2 GB too, and fails with S7 as well). The other suites take less
  memory than with S7 (520 to 1100 MB against 630 to 1150). With
  `GUILE_CPP_GC_STRESS=1`, 303 collections at the safe points of the
  startup, the same PDF. The page runs in Chrome (headless): it starts
  in 3.1 s as S7, with 307 MB of WebAssembly memory against 443, types
  text and formulas, loads the 84-page document in 1.6 s (2.1 with S7).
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

## The containers

guile_cpp is written with the standard library; on this branch its
`std::function`, hash tables, `unique_ptr`, `deque`, `pair`, strings and
vectors are function pointers and the strings, arrays, hashmaps and
hashsets of TeXmacs. A copy of a TeXmacs string or array shares its
contents: the vendored `README` lists every place where a `copy ()` was
added or found unnecessary, and what remains of the standard library
(`<algorithm>`, `<complex>`, `<random>`, `<chrono>`...).

## Open problems

- No CMake build, no Windows. In the browser: the collections only at the
  safe points (above), so that a long computation in one call (a suite,
  the parse of a long Markdown text, a loop in a session) can exhaust the
  2 GB of WebAssembly; safe points inside the bytecode VM (at its calls,
  when it is the only invocation and no evaluator runs) would need an
  audit of the C++ which calls it (`apply`, `eval_string` and the
  evaluator, `primitive_load`), whose values are in locals. No CI or
  published page with guile_cpp.
- `(read-enable 'positions)` and `(debug-enable 'debug)` only with
  `DEBUG_ON` (the Guile backend sets them always); errors are printed after
  the unwinding, without a backtrace.
- Trees used as keys of `equal?` hash tables are hashed by content
  (`hash_blackbox_smob`), Guile 1.8 gives smobs a constant hash.
