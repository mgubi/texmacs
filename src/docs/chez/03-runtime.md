# 3. The runtime: Guile on Chez

`TeXmacs/progs/kernel/boot/boot-chez.scm` (loaded first, also into the boot
image) and `kernel/boot/chez-compat.scm` (an R6RS library imported by every
module) give the TeXmacs code the Guile it expects.

## 3.1 Byte strings

A Scheme string is a string of **bytes**: one character per byte, codes 0 to
255. This is what Guile 1.8 does and what the C++ code expects: a TeXmacs
string is a byte string, holding Cork text or UTF-8 bytes depending on its
use.

- The current transcoder is Latin-1, so reading and writing a file keep its
  bytes; the console ports are file-descriptor ports, without transcoding.
- Strings cross to C++ as they are (see [04](04-cpp-binding.md)).
- File names are byte strings too; `tm-os-path` (`os-path` in
  `chez-compat`) converts them to the Unicode strings that Chez gives to the
  system, for opening files, `file-exists?`, directories.
- `utf8-bytes->string` and its inverse are copies, since the bytes are
  already the characters.

The original port used UTF-8 strings beside Cork text
([Handling_Encoding_Chez.md](Handling_Encoding_Chez.md)); with byte strings
accented text works as on the other Schemes, without a conversion at each
crossing.

## 3.2 Loading code

- **Compiled modules** are loaded from their `.so` (`load-module-file`), or
  are already in the heap (boot image). A module without a `.so` is loaded
  from source.
- **Sources** (plug-ins, user files, `load`): `tm-load-file` reads them with
  `tm-read-guile-file` ([02](02-reader-and-compiler.md#21-the-reader-kernelbootchez-readerscm))
  and evaluates their forms in the user environment; a top-level conditional
  with definitions inside goes through `tm-eval-toplevel`. The files written
  for Chez itself (`tm-chez-sources`) are read with Chez's reader.
- **Modules loaded from source** (those of the plug-ins and of the user,
  a module of `progs` not compiled yet; `load-module-file`) have an
  environment of their own, as compiled modules, Guile (a module per file)
  and s7 (an environment per module) give (#1079). `tm-eval-module` keeps,
  for each such module `m`, the table of its private names, each held by
  the global `(m)x` (a symbol no reader produces). Each form of `m` is
  expanded by Chez in the global environment (`expand`), so that its
  macros, `tm-define`, `define-public`... are those of all modules, and the
  variables of the expanded code (core forms, where every macro has put its
  names) are then looked up in the table of `m` before the global
  environment (`tm-source-resolve`), as Guile does when it memoizes a form
  in its module; the result is evaluated.
  - The private names are those of the plain `define`s: written at the top
    level (also in `begin`, `if`, `when`, `unless`), made by a `define-macro`
    of a source (such a macro is expanded one step at a time at the top
    level of the module, `tm-source-step`), by an `eval` while the module is
    loaded, or by a file it loads with `load` (also a source of Chez, a
    `.ss`; a file with its own `texmacs-module` is a module of its own, as
    on Guile). The forms of such a file, of
    an `eval`, and the expansion of such a macro are scanned before they are
    evaluated, as the module itself, so that a name used before its
    definition is the private one and the names which their macros use stay
    global. A `define` made by a `syntax-rules` macro is its own when the
    module also defines that name with a plain `define`. The init files of
    the plug-ins, which `plugin-initialize` may load while a module is
    loaded, are loaded outside it (`tm-load-global`). A module loaded again
    gets the private names of its new source.
  - A name stays global when the module also defines it otherwise
    (`tm-*`, `define*`, `menu-bind`, `provide-public`), when a
    `lazy-define` declares it for the module (`tm-lazy-declare!`, since
    `lazy-define-force` removes it from `lazy-define-table` before it loads
    the module), or when a definition of a macro of the module mentions it,
    and so the names which the plain definitions of these names use (a
    function which builds the expansion of a macro), so that the code of
    its expansions finds them where the macro is used. The body of a
    `define-macro` of the module is a procedure made in the module
    (`tm-source-macro-definition`), at its first expansion as Guile does
    (the macros which it uses may be defined after it): it sees the
    private names, as on Guile.
  - The free names of a form are looked up lazily, as Guile does: a
    reference under a `lambda` is decided at its first call (a call site),
    the private name if it is defined then, else the global one, and so
    from then on; there is no cache while neither is defined, and the
    reference then raises the error of the name (a site resolved to the
    name which it did not expect, a private name called before its
    definition, reads it through `tm-site-other`, slowly). A `set!` under a `lambda`
    is a call site too, so that it assigns the variable which the
    references read. So a function compiled
    before a `load`, an `eval` or a macro of the module defines a name,
    also a name which is global, finds the module's own when it is called
    after, and a module reads a name of the user module until it defines
    its own (`(define original-f f) (define (f) ...)`). A private name
    already defined when the form is compiled, and a global name outside a
    `lambda` (evaluated once, now), are read directly. A call site is an
    entry of a vector of the form, and the name which it is expected to be
    is read directly after a test of that entry (`tm-site-other` reads the
    other one). A private name which is a keyword of the global environment
    (`time`, `assert`), or a variable of Chez (`append`, which `expand`
    writes `($primitive append)`), is the private one in the forms which
    write it (`let-syntax`), so that the code which the syntax of Chez
    writes (`append` for a quasiquote, `void` for a `define`) keeps the
    variables of Chez.
  - `module-ref`, `module-defined?`, `(eval form m)` and, while the module
    is loaded, `defined?`, `(eval form)` and `load` see its private names;
    the module is `tm-current-module-name` while it is loaded. A private
    procedure keeps its name (`procedure-name`).
  - Why not a Chez environment or a Chez module: `copy-environment` makes a
    snapshot, which does not see a global defined or set after it (a
    `tm-define`, a module loaded later, a lazy stub replaced), nor a name
    not bound yet; a Chez module (what the compiler makes) expands its whole
    body before any form runs, so a `define-macro` whose helpers the module
    defines, or a macro which a form loads, cannot be used in it, and a file
    it loads or an `eval` cannot reach its names afterwards.
  - Limits: a `define` made by a `syntax-rules` macro of a name which the
    module does not also define with a plain `define` is global; a variable
    of Chez which the module redefines, put in a form by a `define-macro`
    and not written in it, is the one of Chez; a call site called before
    the module defines its own name keeps the global one, as on Guile; a
    definition made by a macro of the module whose text writes the defined
    name is global (the names which a macro mentions stay global); a form
    outside a `lambda` which evaluates a definition (`eval`) and then reads
    that name reads the global one when there is one; a private name which
    is a keyword of Chez, used outside a `lambda` before the module defines
    it, is not bound (on Guile, the keyword), and so inside a `lambda`
    called before the definition, or when the definition never runs: such
    a name is the private one in every form which writes it; a name which
    a late `load`, `eval` or macro defines and which is a keyword or a
    variable of Chez (`append`) keeps, in the functions compiled before,
    the meaning which `expand` gave it. A module loaded again: the
    globals of its names which are no longer private no longer count
    (`tm-source-dead`) for the code compiled after; the code of the old
    source keeps its private names, as Guile keeps the old bindings of a
    module. The transformer of a `define-syntax` made by an `eval` or a
    file which the module loads is evaluated by Chez in the global
    environment: it does not see a private name which the module defined
    before (one written in the module itself stays global).
  - Costs: a reference to a global name under a `lambda` is about 0.3 ns
    slower per call (a test of the entry of the call site); the code of a
    module is larger, so it is compiled more slowly (see the PR #1087 for
    the timings).
- `tm-load-init` loads `init-kernel` and `init-texmacs`, compiled or else
  from source.

## 3.3 Modules

TeXmacs modules are Chez modules; their public names are also top-level
definitions, so that `module-ref`, `eval`, the glue and code loaded at run
time find them. `boot-chez.scm` provides `texmacs-module`, `use-modules`,
`module-provide`, `resolve-module`, `module-ref` (top level first),
`module-available?`, `module-defined?`, `module-public-interface`,
`current-module`, and `eval` with a module as its environment. While a
module is loaded `tm-current-module-name` is its name (`tm-define` records
it). `module-file-name` also looks in `$GUILE_LOAD_PATH`, for the Scheme
files of plug-ins.

## 3.4 Errors

Errors follow Guile: a key and arguments.

- `throw` and `scm-error` raise a condition of type `&tm-throw`, which
  carries the key and the arguments; `catch` (and `lazy-catch`) match the
  key, `#t` matching all.
- Errors raised by Chez itself get a Guile key from their message
  (`tm-condition-key`): `unbound-variable`, `wrong-type-arg`,
  `out-of-range`, `wrong-number-of-args`, `misc-error`...
- A glue routine which fails in C++ returns `(tm-glue-error message)`; its
  Scheme wrapper (`tm-glue-check`) raises it as a Guile error (key
  `wrong-type-arg`, `out-of-range` or `misc-error`). While the boot image is
  loaded, such errors are only reported (`GLUE-ERROR-AT-BOOT`).
- A call from C++ which fails (`tm-call-N`, `tm-eval-string`) prints the
  error and its Scheme frames, and returns `(key . args)` to C++, as Guile and
  s7 do; it is counted for `scheme_caught_errors ()`.

## 3.5 Blackboxes

C++ values (trees, urls, commands, widgets...) are records of type
`tm-blackbox` holding the address of a C++ `blackbox`. A guardian deletes the
C++ object when the record is collected. `equal?` and `equal-hash` call C++
(so `equal?`, `member`, `assoc` and hash tables work on trees and urls), and
a blackbox prints as with Guile and s7: `<tree ...>`, `<url a/b>`.

## 3.6 What Chez lacks or does differently

`chez-compat.scm` and `boot-chez.scm` add or adapt:

- **Guile functions:** `delq`, `hash-remove!` (returns the entry), the
  char-sets, `string-skip`, `list-set!`, `stable-sort`, `display-error`,
  `procedure-property`, `procedure-name` (the routines of the glue, Chez's
  own procedures and the `tm-define`d functions), `gc`, Guile's debug and
  read options (as no-ops)...
- **Order:** Chez may evaluate the arguments of `map` and the initial values
  of `let` in any order; `map` and `let` keep the order of Guile.
- **`number->string`** writes the digits above 9 in lower case, as Guile.
- **Opening a file for output** replaces an existing file.
- **`symbol->string`** returns `""` itself for the empty symbol `||`: in
  compiled code Chez 10.4.1 tests `(equal? x "")` against its unique
  mutable empty string, and the immutable empty string which names `||` is
  not `equal?` to it.
- **Sources of procedures:** Chez keeps none. The commands of menus and
  keyboards record theirs (`tm-thunk-with-source`, `source-record!`), which
  the shortcuts and the help use; `procedure-source` of any other closure
  is `#f`.
