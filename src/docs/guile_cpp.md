# TeXmacs on guile_cpp

[guile_cpp](https://github.com/PikachuHy/guile_cpp) is GNU Guile 1.8.8
rewritten in C++ by PikachuHy (PR #982): it runs the Guile code of TeXmacs
(`TeXmacs/progs/init-guile.scm` and the same progs as Guile 1.8) without the
old Guile, with a bytecode compiler and VM. It lives on the branch
`wip_guile_cpp`; its license is pending with its author (it is derived from
Guile 1.8.8, LGPL 2.1 or later), so no package may ship it yet.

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

- The license of guile_cpp.
- No CMake build, no Windows, no browser.
- `(debug-enable 'debug)` only with `DEBUG_ON` (the Guile backend sets it
  always): the evaluator then records the calls of subrs, which slows it
  down, and guile_cpp reads the stack of an error without it. A tail call
  leaves no frame in a backtrace (Guile 1.8 shows the evaluation of the
  caller), and the frames of the evaluator are its applications only.
- Trees used as keys of `equal?` hash tables are hashed by content
  (`hash_blackbox_smob`), Guile 1.8 gives smobs a constant hash.
