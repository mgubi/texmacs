# 8. In the browser: Chez on its WebAssembly backend (experiment)

The browser build (`misc/wasm/Makefile`) runs Chez Scheme with the native
WebAssembly backend of Chez (machine type `wasm32`, branch `wasm-backend` of
https://github.com/mgubi/ChezScheme, see its `wasm/README.md`). Compiled
Scheme code becomes wasm modules, instantiated by the kernel in the table of
functions of the program. State (2026-12-04): the node build boots, runs `-x`
scripts and the regression suites, and converts documents to PDF, pixel for
pixel as with S7, femtolisp and guile_cpp. The page itself (`make web`) is
not done: its packages do not carry the compiled code yet.

## 8.1 Build

```sh
# Chez: a native build (the cross compiler), the wasm32 heap images, and
# the command line Scheme of the wasm32 kernel (for make-boot.scm)
git clone -b wasm-backend https://github.com/mgubi/ChezScheme
cd ChezScheme && ./configure && make
make bootquick XM=wasm32 && wasm/build-kernel.sh

# TeXmacs (from src/)
. misc/wasm/emenv.sh build-wasm
make -C build-wasm -f ../misc/wasm/Makefile SCHEME=chez CHEZ=<ChezScheme> node
```

- `SCHEME=chez` replaces S7 by `Scheme/Chez/chez_tm.cpp` and
  `glue_chez.cpp`, defines `USE_CHEZ`, and compiles the C kernel of Chez
  (`c/*.c` but `main.c`, as `wasm/build-kernel.sh` with `DYNLINK=0`) into
  `obj-chez/chez`; the program is linked with `-sALLOW_TABLE_GROWTH=1` and
  Chez's `wasm/glue/library_chez_js.js`. zlib is that of MuPDF, with its
  gzip files, which `libmupdf-third` leaves out. The exception model is the
  same (`-fwasm-exceptions -sSUPPORT_LONGJMP=wasm`).
- `node` then runs `chez-modules`: the heap images (`petite.boot`,
  `scheme.boot`) are copied to `TeXmacs/boot`, the program for node compiles
  the modules of `TeXmacs/progs` which changed (`-compile-modules`, from
  `src/`: 623 modules in 84 s, 1 GB; nothing to do in 10 s), and the
  command line Scheme of the wasm32 kernel makes `texmacs.boot`
  (`make-boot.scm`, 181 modules, 18.4 MB). `NODE=` and `CHEZ_SCHEME=` may put
  a watchdog in front of them.

## 8.2 What had to change

- `compiler-db.scm`: the content hash of the module compiler used `fx*` on
  32-bit values, which are not fixnums on wasm32 (30 bits): computed on
  16-bit halves, with the same values.
- `chez_tm.hpp`: `tmscm_to_int`, `tmscm_to_uint` read the bignums of a C int
  (2^29 to 2^31-1 on wasm32).
- `chez_install_procedure` (`chez_tm.hpp`): `tmscm_install_procedure` does
  nothing for Chez, so the routines of the page (`web-files`,
  `web-javascript`... in `vue_gui.cpp`) were not defined, and the code which
  asks whether it runs in the browser (`tmdoc-menu-font`) took the other
  branch: the menus of the documentation came out in another font. They are
  now defined once the heap is built, through one foreign procedure which
  catches the C++ exceptions.

## 8.3 Differences with the other Schemes in the browser

- `system` is Chez's own: under node it runs `/bin/sh` (Chez's kernel uses
  `child_process`), where S7 returns at once. In the page there is no
  `child_process` and it fails.
- Measurements: see `docs/wasm/README.md`, and the experiment's report.
