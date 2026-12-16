# Tau: the editor in a worker, the interface in the page

A design, not implemented. Tau is an experimental browser port of TeXmacs
on the branch `wip_tau`: the editor and the Scheme interpreter run in a
Web Worker, and the whole interface is JavaScript and HTML in the main
thread of the page. This note fixes the organisation before any code is
written; the points still open are listed at the end.

C++ file references are relative to `src/`, Scheme ones to `TeXmacs/progs/`.
The starting point is `maxs_texmacs` at `fb9f944135`.

## Decisions

- **No compatibility.** Tau is an experiment. It does not keep the other
  GUIs building and is not meant to stay in sync with `maxs_texmacs`: the
  tree may be cut and reorganised freely.
- **The core has no widgets and no windows.** It has buffers and views,
  and describes menus, tool bars and dialogs to the page as data.
- **The interface is described in the vocabulary of the menu markup**
  (`kernel/gui/menu-define.scm`), with its dynamic parts evaluated and its
  attributes resolved, not as the widgets which `kernel/gui/menu-widget.scm`
  builds from it today.
- **All messages are asynchronous.** The core never waits for an answer
  of the page.
- **Client only.** A Tau can connect to a TeXmacs server over WebSocket;
  it is never a server itself.
- **OpenType fonts only.** No Type 1, TFM, PK or Metafont fonts. The
  family `roman` is Latin Modern, as in Vau.
- **MuPDF draws and writes the PDF.** No PDF Hummus, no Ghostscript.

This goes further than
[editor-frontend-separation.md](editor-frontend-separation.md), which kept
the widgets and ruled out an editor in another process because all the
widget traffic would have to be serialised. Here the widgets are not
serialised: they are not made.

## The two sides

```
  main thread (the page)                    worker
  ---------------------------               ------------------------------
  windows, tabs, panes, dialogs             buffers, views (editors)
  menus, tool bars, footer        <----->   typesetter, MuPDF
  canvases, scroll bars, focus    messages  Scheme (S7): commands, key maps,
  keyboard, pointer, clipboard              menu and dialog definitions
  files of the user                         remote client, file system
```

**The core** keeps `Edit/`, `Typeset/`, `Data/`, `Style/`, `Graphics/`
(without `Graphics/Gui`), `Scheme/`, the Freetype and MuPDF plugins, and a
reduced `Texmacs/` (below). **The page** is new code.

### What leaves the tree

- The GUI plugins (`Plugins/Qt`, `Qt6`, `Qtwk`, `Widkit`, `X11`, `NS`,
  `SDL`, `Vue`) and the widget factories and slots of `Graphics/Gui`
  (`widget.hpp`, `message.hpp`).
- `Texmacs/Window` (`tm_window.cpp`, `tm_frame.cpp`, `tm_dialogue.cpp`,
  `tm_button.cpp`), `Texmacs/Data/new_window.cpp`, and what concerns
  windows in `Texmacs/Server/tm_server.cpp`.
- `Plugins/Metafont`, `Plugins/Pdf`, `Plugins/Ghostscript`, the Type 1
  subsetter of the MuPDF plugin (`mupdf_type1.c`, `mupdf_writet1.c`), and
  the plugins of other platforms and toolkits.
- `System/Link/texmacs_server.cpp` and the Scheme modules of `server/`.
- `TeXmacs/fonts/tfm` and `TeXmacs/fonts/type1`. (The virtual fonts
  `tradi-*.vfn` stay: they build long arrows, negations and the like over
  any font, and the smart font uses them with OpenType fonts too.)

## Buffers, views and windows

| Object | Where | What it is |
|---|---|---|
| buffer | core | a document: its tree, file information, project, links. `tm_buffer_rep` without its list of windows |
| view | core | an editor on a buffer, with a number. It holds a copy of the state of the place where the page shows it (below) |
| window, tab, pane, dialog | page | where views are shown. The core knows none of them |
| focus | page decides | the page tells the core which view has the keyboard |

A view does not know whether it is shown in a pane or inside a dialog (the
"embedded" editors of today, `texmacs_input_widget`). What differed
becomes three properties of the view, given when it is made: whether it
asks for the bars of a window, a background which replaces white, and
whether its size comes from its container.

**The current view.** Today the server has a current view, and the editor
reaches its window by making itself current for the time of a call (the
`SERVER` macro of `Edit/editor.hpp`). In Tau every message of the page
which concerns a view names it; the core makes that view current for the
time it handles the message. Commands run from Scheme without a view
(delayed commands, the remote client) use the view which has the focus.

**What a view knows of its place.** The page sends, whenever they change,
the size of the canvas, the scroll position, the zoom factor and the
density of the screen. The view keeps them, and what the editor asked of
its widget before (`get_size`, `get_visible`, `scroll_where`...) is
answered from this copy. In the other direction the view tells the page
the extents of the document and where to scroll. This is the
`canvas_host` of the earlier design, as stored state.

**The server** (`tm_server`) becomes the loop of the worker: take a
message, run what it asks, typeset the views which changed, send what
resulted. Delayed and idle commands run from the timers of the worker.
The key maps stay in the core: the page sends keys, not commands.

## The protocol

Messages are plain objects (structured clone); pixmaps travel as
transferred buffers. Each has a type `t`; those which concern a view have
`view`.

**From the page**

| Message | Content |
|---|---|
| `key` | the key in the notation of TeXmacs (`"a"`, `"C-x"`, `"S-left"`), or a string of text from an input method |
| `mouse` | kind (`press-left`, `move`, `release-left`, `wheel`...), position in the document, modifiers, time |
| `place` | size of the canvas, scroll position, zoom, density of the screen |
| `focus` | the view which has the keyboard, or none |
| `invoke` | the number of an action (of a menu entry, a button) |
| `expand` | the number of a submenu or of a lazy part: the core answers with its contents |
| `answer` | the number of an input of a dialog and its new value |
| `close` | a view or a dialog was closed by the user |
| `paste`, `drop` | the data, as text, HTML or files |
| `file` | a file of the user, with its bytes, to open |
| `footer-budget`, `context` | the room of the tags of the interactive footer, in characters; the menu of a view asked from a tag of the footer |

**From the core**

| Message | Content |
|---|---|
| `view` | a view was made, closed, renamed, modified or saved; its buffer and properties |
| `extents` | size of the document of a view; `scroll` asks for a scroll position |
| `paint` | a rectangle of a view as a pixmap, with the state of `place` it was drawn for |
| `caret` | the cursor and the selections of a view, as rectangles, for the page to draw above the pixmap |
| `chrome` | the contents of a part of the interface: the menu bar, an icon bar, the side tools, the footer |
| `contents` | the answer to `expand` |
| `dialog` | open, update or close a dialog, with its contents |
| `refresh` | new contents for a refreshable part |
| `pointer` | the shape of the pointer over a view |
| `clipboard` | data to put on the clipboard |
| `download`, `open-url` | a file for the user, an address to open |

Rules:

- **Stale answers are dropped.** `place` carries a counter which `paint`
  and `caret` repeat; the page ignores those drawn for an older place.
- **One paint per view per turn.** The core handles a message, typesets,
  and sends at most one `paint` for each view. The page merges the moves of
  the pointer and the scroll positions which it has not sent yet.
- **Actions are numbered per description.** The actions of a menu or a
  dialog are closures of Scheme, kept in a table which belongs to the
  description sent; when that description is replaced or closed the table
  is dropped, so that closures do not pile up in the worker.
- **Numbers belong to a core.** The numbers of views, actions, submenus
  and dialogs are those of the core which sent them; the page keeps them
  with that core (see *More than one worker*).
- **Menus stay lazy.** A submenu crosses as a label and a number. Its
  contents are computed when the page sends `expand`, as the promise
  widgets do today.

## The vocabulary of the interface

What crosses is the markup of `menu-define.scm` after evaluation. The
constructs which compute (`eval`, `dynamic`, `link`, `cond`, `let`, `with`,
`loop`, `receive`, `former`) are run in the core and do not cross. What is
left are nodes with resolved attributes:

| Kind | Nodes | Attributes |
|---|---|---|
| entries | `entry` | label, icon, shortcut (from the key maps), check mark (`v`, `*`, `o` or none), enabled, help text, action |
| | `submenu` (`->`, `=>`) | label, icon, enabled, number for `expand` |
| | `separator` (`---`), `glue` (`===`, `//`, `>>`), `group` | title for `group` |
| inputs | `input`, `enum`, `choice`, `choices`, `filtered-choice`, `toggle`, `color-input`, `tree-view` | current value, possible values or proposals, type, a hint of width, number for `answer` |
| settings | `setting-toggle`, `setting-enum`, `setting-group` | description, and as the inputs |
| contents | `text`, `concat`, `verbatim`, `color` | the string, already translated |
| | `icon` | the path of the file found for its name (below) |
| | `texmacs-output` | a typeset box, sent as a pixmap |
| | `texmacs-input` | the number of a view, which the page shows there |
| layout | `hlist`, `vlist`, `horizontal`, `vertical`, `aligned` with `item`, `tabs` with `tab`, `icon-tabs`, `hsplit`, `vsplit`, `scrollable`, `resize`, `padded`, `centered`, `minibar`, `bottom-buttons`, `division`, `class`, `extend` | sizes as hints |
| styles | `bold`, `grey`, `mono`, `verb`, `inert`, `explicit-buttons`, `plain-style`, `tile` | a property of the node which contains what they apply to |
| lazy | `refreshable` | a kind and a number; `refresh` sends new contents |

The page chooses how a node looks: an `enum` may be a `<select>`, an entry
shows its icon in a bar and its label in a menu, a `setting-group` is a
fieldset. The layout nodes and the sizes of dialogs still cross as they
are written, as hints: the markup of dialogs is not free of layout.

**Icons.** The name of an icon in the markup is not a file: it is looked
up along `TEXMACS_PIXMAP_PATH`, which has the pixmaps of the user before
the directories of the icon set and of the theme chosen in the
preferences, and the format is substituted (the markup says `.xpm`, the
file is an SVG or a PNG, possibly a `_x2` variant). The core has the path
and the preferences, so it resolves: an `icon` node carries the path of
the file which was found. The page draws it, so it fetches:

- a file of the resources is fetched by the page itself, at the address
  which the manifest of the packages gives for that path. The worker never
  reads its bytes: the tree of placeholders is enough for the lookup;
- a file of the home directory of the user, which only the worker has, is
  sent as bytes, once for each path;
- a change of icon set or of theme is a new `chrome` message with other
  paths; the page knows nothing of icon sets.

The icons are then drawn by the browser, not by MuPDF as in the Vue port,
so their rendering may differ slightly from one browser to another.

**The serialiser** replaces `menu-widget.scm`. It walks the markup as that
file does and resolves what the lowering to widgets resolves today:
translations, shortcuts, the files of the icons, the check marks and
balloons which are properties of the commands (`:check-mark`, `:balloon`),
the values of the inputs, which entries are greyed. It emits nodes where `menu-widget.scm` calls the
`widget-*` primitives (47 of them), which disappear from the glue.

## What changes in Scheme

- `kernel/gui/menu-widget.scm` is replaced by the serialiser.
  `menu-define.scm`, `gui-markup.scm` and the definitions of menus,
  widgets and tools in the rest of the code (about a thousand uses of
  `menu-bind`, `tm-menu`, `tm-widget`, `tm-tool`) are not touched.
- Windows: `top-window`, `dialogue-window`, `interactive-window`, the
  `alt-window-*` primitives and the placement of tools (`tool-select`)
  are rewritten on `dialog`, `chrome` and `view` messages. About fifty
  files name them; most only call them.
- Values of forms come with `answer`; nothing reads them back from a
  widget (`get_string_input`, form fields).
- Buffers and views: the commands which switch buffers, open and close
  windows (`texmacs/texmacs/tm-files.scm`, `tm-server.scm`, `tm-view.scm`)
  ask the page to show a view instead of making a window. About sixty
  primitives of the glue concern windows, buffers and views and are to be
  reviewed.
- `server/` goes; `client/` stays.

## Fonts

The family `roman` is Latin Modern Roman, with Latin Modern Math for
formulas (typeset from its MATH table) and Latin Modern Sans and Mono for
the sans serif and typewriter variants. In Vau this was done around code
shared with TeXmacs: an alias in `smart_font.cpp` and functions with the
names of the Metafont plugin (`tex_font`...) which return Latin Modern
fonts. Here the font rules can be rewritten: `roman`, and the families
whose letters are calligraphic, fraktur or blackboard bold (`cal`, `Euler`,
`Bbb`), are defined directly on OpenType fonts, the rules of the TeX fonts
(`fonts/fonts-ec.scm` and the others) go, and the marks of the typesetter
and the default font of the interface ask for Latin Modern by name.

Two fixes found in Vau are needed as well: braces which have no character
of their own (`<underbrace>`) are stretched by OpenType math fonts, and
the rubber font has its virtual font whenever the face has a MATH table.

The page breaks of documents written with the TeX fonts change, since the
metrics do.

## Drawing

The core draws with MuPDF and sends pixmaps of the visible part of a view,
as Vau does. The cursor and the selections are sent as rectangles and
drawn by the page above the pixmap, so that the blinking of the cursor and
the feedback of a selection do not need a new pixmap.

A pixmap is copied once out of the memory of the program, then
transferred to the page, which moves it without a copy. Shared memory
would save that one copy (a few milliseconds for a whole view on a dense
screen), but the 2D canvas does not take shared pixels, the page could
read a pixmap while the next is drawn, and the program would have to be
built with threads. If moving pixels turns out to cost, the first thing
to try is an `OffscreenCanvas`: the page hands a canvas over to the
worker, which draws on it directly, and no pixmap crosses. What makes
scrolling smooth is elsewhere: the page keeps more than the visible part
(tiles around it) and scrolls over them by itself while the core is busy.

## Resources, build and tests

- The resources come in packages, loaded lazily
  (`devel/package.py` and `platform/wasm/vau_packages.js` of Vau, which
  come from `misc/wasm` of this tree). The icons, which Vau leaves out,
  are files of their own, fetched by the page (see *Icons* above).
- The build is the one of `misc/wasm`, without SDL3 and the Vue plugin.
- The surface of the core is the protocol, so the core runs under node
  with a script of messages and its answers are compared with recorded
  ones: tests of the editor without a browser.

## Limits known from the start

- **The core cannot be interrupted.** While it computes it does not see
  the messages of the page, so `gui_interrupted` and `check_event` answer
  no. A long typesetting delays the next key; the page stays responsive.
  A service worker can lift this (see *More than one worker*).
- **The clipboard.** Browsers let a page write to the clipboard only
  shortly after an action of the user, and the copy comes back from the
  worker asynchronously. The browser build of `maxs_texmacs` has the same
  constraint.
- **Keys.** The page must decide at once whether a key is its own or the
  browser's, before the core has looked it up: with a view in focus it
  takes all keys but a short list left to the browser.

## More than one worker

**The core does not split.** Workers share no memory (unless the page is
cross-origin isolated, below), so each is a program of its own, with its
own heap. The core assumes the contrary everywhere: one tree for all the
buffers (`the_et`), reference counts which are not atomic, observers on
the nodes of the tree, one Scheme interpreter. The editor and Scheme call
each other synchronously, many times for each command (the glue of the
editor alone has 320 functions): Scheme in one worker and the editor in
another would make a message of each call. The pages or the paragraphs of
a document cannot be typeset in parallel either: they share the
environment and the tree.

What can run elsewhere is what stands around the core:

| | What it is | Gain | Cost |
|---|---|---|---|
| **job workers** (proposed) | a second core, the same program, started when needed and given a copy of a document: PDF export, conversions, printing | a long job does not freeze editing | a second start (under a second) and a second heap while the job runs |
| a worker which draws | the core sends a display list for each page, and another worker with MuPDF, or the canvas of the page, makes the pixels | scrolling and zooming stay smooth while the core computes; repaints do not compete with typing | the display lists and their protocol: the larger option of point 1 of *Open* |
| a core per document | each open document in a worker of its own | a heavy document does not delay another; a crash is contained | memory, for each document; what spans buffers (projects and includes, links between documents, another buffer in the same view) needs a protocol of its own or is lost |
| sessions and plugins | Python, R... | already workers of their own in `maxs_texmacs` | |

A job is "these bytes in, those bytes out" for the same program as the
core: job workers cost little and can come at any time. The worker which
draws is the one which changes how the editor feels, but it comes with
the display lists. A core per document suits a browser, where tabs are
expected to be independent, and goes against the buffers of TeXmacs,
which know of each other: not a place to start.

**The protocol does not assume one worker** (proposed, from the start).
Views, actions and dialogs are numbered per core, and the page reaches a
core through an object which stands for it, not through a global. Job
workers, a worker which draws or a core per document can then be added
without reworking the page.

**Interrupting the core** is the main gain at stake, and it needs no
split. Two ways, both through a service worker:

- *Shared memory.* A page can be made cross-origin isolated on a site of
  static files too, by a small service worker which adds the headers
  which the server does not send. The page and the core then share a flag
  which the page sets and the core polls: `gui_interrupted` works again,
  and a key can cut a long typesetting short. Isolation is decided when
  the document is fetched, so the page must be fetched again once the
  service worker controls it. To make this cost nothing, the page loads
  in two steps: `index.html` is a launcher of a few hundred bytes which
  checks `crossOriginIsolated`; if it is not, it registers the service
  worker, waits for it and replaces itself by its own address; if it is,
  it starts the application. Nothing large is asked before the check
  passes (the program and the boot package may be fetched meanwhile: they
  are then in the cache of the browser). An isolated page may embed from
  other sites only what allows it, which concerns the plugins loaded from
  elsewhere (Pyodide, webR).
- *Polling.* The core makes, from time to time, a synchronous request to
  an address which the service worker answers itself, with what the page
  told it: a key is waiting, or nothing. No isolation, no second fetch of
  the page, no restriction on what it embeds. A check costs about a
  millisecond where reading shared memory costs nothing, so the core can
  ask every 50 to 100 ms of computation, which is enough to give up a
  long typesetting.

Where a service worker cannot be installed (a page opened as a file, some
private modes) the application starts all the same, and the core is not
interrupted. Proposed: measure typing in a long document at step 2 of the
work; if interruption is needed, polling first. Shared memory is worth
its constraints only with what else it allows (threads, a worker which
draws and shares its data with the core).

## State

**Step 1 is done** (2026-10-09): the core builds without a GUI and runs
under node.

    . misc/wasm/emenv.sh build-tau
    make -C build-tau -f ../misc/tau/Makefile -j8 MUPDF=<sources of MuPDF built for wasm>
    make -C build-tau -f ../misc/tau/Makefile check

- `misc/tau/` has the build: `Makefile`, `config.h` (`TAUTEXMACS`),
  `sources.txt`. `out/node/tau.js` is the core for node; `check` typesets
  a document of the examples and writes its PDF.
- `src/Tau/` is what stands in the place of a GUI. `tau_widget.{hpp,cpp}`
  is the class which the editor derives from: it keeps the state of the
  place of a view and answers the questions of the editor from it (the
  beginning of *What a view knows of its place*). `tau_gui.cpp` has the
  services of `gui.hpp` (the loop, the clipboard) and the constructors of
  widgets, which make nothing.
- Without a GUI the core asked for 71 symbols: the services, and about
  fifty constructors of widgets. These constructors, `Texmacs/Window` and
  the windows of `Texmacs/Data` are still compiled: they go with their
  callers, in steps 3 to 5. So does the server (`texmacs_server.cpp`,
  `progs/server`), with the review of the glue.
- Gone from the tree: the GUI plugins, those of other platforms, Metafont,
  PDF Hummus, Ghostscript, Cairo, Imlib2, Resvg, the previews by LaTeX, the
  TFM and Type 1 fonts and the Type 1 subsetter. The other builds of
  TeXmacs (configure, CMake, `misc/wasm`) do not work any more.
- Fonts: `roman` is Latin Modern (`roman_fix` in `smart_font.cpp`); the
  families `cal`, `Euler` and `Bbb` are alphabets of Latin Modern Math
  (`Graphics/Fonts/alphabet_font.cpp`, `fonts/fonts-alphabets.scm`, in the
  place of the seven files of rules for TeX fonts); the marks of the
  typesetter ask for Latin Modern by name. The old font menus
  (`fonts/font-old-menu.scm`) still list TeX fonts, and ask whether they
  are installed: the answer is no.
- The test document of Vau (70 pages with the TeX fonts) has 73 pages.

**Step 2 is done** (2026-10-09): one view of the editor in a bare canvas.

    make -C build-tau -f ../misc/tau/Makefile -j8 MUPDF=... web
    make -C build-tau -f ../misc/tau/Makefile serve    # http://localhost:8080/

`index.html?arg=/texmacs/doc/...` opens a document of TeXmacs (an `arg`
is a path under `/texmacs` or `/home/tau`; anything else, an option of
TeXmacs above all, is left out: `-x` would run what a link says), `?log`
sends its output to the console.

- `out/web` has the core for a worker (`tau.js`, `tau.wasm`), the files of
  TeXmacs in packages (`misc/wasm/package.py` and `packages.js`, unchanged)
  and the page: `misc/tau/web/index.html`, `tau.mjs` (the canvas, the
  keys, the pointer, the wheel) and `tau-worker.js` (the messages).
- The core gives control back to the worker (`gui_start_loop` in
  `tau_gui.cpp`). Each message of the page calls a function (`tau_place`,
  `tau_scroll_by`, `tau_focus`, `tau_key`, `tau_mouse`), and ends with a
  turn: the editors are told of new sizes, the pending commands run (the
  interpose handler of the server), and the views which changed are drawn
  and sent. A turn is also made twenty times a second without a message.
- A view (`tau_widget.cpp`) has its pixels: a picture of MuPDF of the size
  of the canvas, drawn by the editor through `handle_repaint` for the
  invalid regions, in the coordinates of the document at the scroll
  position, as the Vue port did.
- Measured in a headless Firefox, a canvas of 2000 x 1354 pixels, a
  document of twelve screens: 10 ms from a key to its pixels in the page,
  and the same for a step of scrolling.

What differs from the protocol above, for now:

- **The whole canvas is sent** at each paint (11 MB for the canvas above),
  not the rectangles which changed.
- **The core has the scroll position.** The page sends steps (`scroll`,
  from the wheel) and each `paint` tells the extents and the position; the
  page keeps no tiles and does not scroll by itself.
- **The cursor is drawn by the editor**, in the pixels. Its position comes
  with each `paint` (`caret`), and is not used yet.
- **`view`** only says which view is shown; the page shows the last one.
- **No welcome message** over a document given as argument: the home
  directory is new at each visit (in memory), so every start is a first
  one.
- (The keys: see "The keyboard, done again" below.)

**Step 3 is done** (2026-10-09): the menu bar, the icon bars and the
footer are in the page.

- `kernel/gui/menu-serial.scm` is the serialiser. It walks the markup as
  `menu-widget.scm` does and makes
  nodes, written as JSON: `entry` (label, icon and its file, shortcut,
  check mark, enabled, help, the number of its action), `submenu` (label,
  the number of its contents), `separator`, `glue`, `group`, `text`, the
  containers (`horizontal`, `vertical`, `hlist`, `vlist`, `minibar`, `tile`,
  `refreshable`). What computes is run (`if`, `when`, `for`, `mini`, `link`,
  `dynamic`, `promise`, `style`). The inputs, the tabs and the layout of
  dialogs come out as nodes marked `unsupported`, until step 4.
- The actions and the contents of the submenus are closures kept in a
  table, by part of the interface: they are forgotten when the part is
  described again. `tau-serialize-part`, `tau-expand`, `tau-invoke`.
- In the core, `tm_window_rep::get_menu_widget` describes the menu instead
  of making a widget (`tau_chrome` in `tau_gui.cpp`): the parts are `menu`,
  `icons-0` to `icons-3`, `side-0`..., `bottom-0`... The window of a view
  passes on the texts of the footer (`footer`) and which bars are visible
  (`visible`). `tau_invoke` and `tau_expand` are called by the page.
- In the page, `chrome.mjs` makes the bars and the menus from the nodes.
  A menu asks for its contents when it opens.
- The icons are files of the core, in the packages and not at addresses of
  their own. The serialiser finds the file as the core does when it draws
  an icon (the SVG of that name in the `light` theme along
  `TEXMACS_PIXMAP_PATH`, then next to it, then PNG files), and the worker
  adds to a description the bytes of the files which the page has not got
  yet (`files`), so that a bar comes with its icons and not before them.
- `load-help-article` was only defined once the help menu had been built,
  which the menu bar was, whole, at the start: it is a lazy definition now.

Not there yet: the side and bottom tools (described, not shown), the
context menu of the editor, tooltips other than the titles of the buttons,
keys in an open menu.

**Step 4 is done** (2026-10-09): the dialogs and the questions are in
the page.

- The serialiser makes the nodes of the dialogs: `input` (type, value,
  proposals, width), `enum` (values, value, editable; with a label for a
  `setting-enum`), `choice` (values, chosen, multiple; with a filter for a
  `filtered-choice`), `toggle`, `box` (a `setting-group`), `aligned` (rows
  with a left and a right side), `tabs` (for each a label, maybe an icon,
  and a page; the responsive tabs are tabs), and the layouts `scrollable`,
  `hsplit`, `vsplit`, `resize`, `division`, `class`. An entry in the style
  of a button says so (`button`). `texmacs-input`, `texmacs-output`,
  `tree-view`, `color-input` and `ink` are still marked `unsupported`.
- An input has a number as an action has; the page sends `answer` with the
  number and the arguments of the command (strings, booleans, lists of
  strings), which the worker writes in Scheme for `tau-answer`. The values
  shown are translated; an `enum` maps the answer back.
- A `refreshable` is a part inside its part (`dialog-3/274`), with its own
  closures. `refresh-now` (`windows_refresh` in the core) reaches
  `tau-refresh`, which describes again the parts of that kind and sends
  `refresh` with the number of the node. Only the dialogs keep the node
  in the page; a refreshable part of a bar is not replaced yet.
- What Scheme has to say by itself (a dialog, a refresh) waits in an
  outbox, which leaves at the end of the turn of the core (`tau-outbox`,
  one message `batch` which the worker splits): no new glue.
- `top-window` and `dialogue-window` make dialogs (`tau-dialog-new`,
  `tau-dialog-show`, `tau-dialog-close`): `dialog` with a number, a title
  and the nodes, `close` when the core takes it away. The cross and Escape
  send `close` to the core (`tau-dialog-closed`), which runs the command
  of the window; the page removes a dialog only when the core says so.
- `interactive` asks in a dialog (`tau-interactive` is the
  `tm-interactive-hook`): an aligned list of inputs with Cancel and Ok, or
  the proposals as buttons for a question. Return in an input validates
  it. The prompt in the footer is gone.
- In the page the dialogs are floating boxes, not modal, moved by their
  title (`chrome.mjs`).

Checked in Firefox: Format → Whitespace → Rigid (question, value typed,
the space is inserted), Edit → Preferences (tabs in tabs, 110 controls; a
preference changed is there when the dialog is opened again), Format →
Font (lists, and three parts refreshed when a family is chosen).

Not there yet: `interactive-window` (the printer and colour pickers of
the toolkits), the tooltips and popups made with `alt-window-*`, the
continuous inputs (a value at each key), the sizes in `w` and `h` of
`resize`, the styles of the texts (bold, grey, monospaced).

**Step 5 is done** (2026-10-09): the documents are tabs, the windows of
the core are panes, and the files and the clipboard are those of the
browser.

- (The window of the core stayed at this step, as the place of a view;
  it is gone since: see "The core without windows" below.)
- At the end of a turn the core says which documents there are (name,
  title, modified) and which view and document each window shows
  (`buffers`), when that changed. The page makes and removes its panes
  from it and draws the tabs, which keep their order. A tab asks
  `buffer` with `switch`, `close` or `new`; the cross of a pane asks
  `close-window`. Closing a modified document asks first, in a dialog
  (`user-ask` goes through the dialogs of the page too now).
- A new document is a tab ("buffer management" is `shared`); "New
  window" makes a pane.
- **The system of the user** is told to the core (`TEXMACS_WEB_PLATFORM`,
  as in the browser build of `maxs_texmacs`), so that the shortcuts are
  those of a Mac on a Mac.
- **Files.** The file system of the core is in memory. `choose-file` asks
  the page (`tau-choose-file` in `texmacs/texmacs/tau-files.scm`): to
  load, the page opens the file chooser of the browser (`pick`) and
  sends the bytes (`open`), which the worker writes under `/user`; a
  file dropped on a pane is opened the same way. To save or export, a
  name is asked in a dialog, the file is written under `/user` and given
  to the user (`download`); saving again a document which lives under
  `/user` gives it again.
  (Later: the files are kept in the browser, and chosen in a panel of
  the page; see "What is kept" and "The files in the browser".)
- **Clipboard.** What is copied stays in the core as a tree, and its
  text goes to the clipboard of the browser (`clipboard`). The key which
  pastes is left to the browser, whose `paste` event gives the text and
  the HTML to the core (`paste`); they replace what the core kept unless
  the text is the one it gave. Files in the clipboard are opened.

Checked in Firefox: a new tab, typing in it, switching, a dropped file,
Load through the file chooser, Save as and Export to PDF arriving as
downloads, Copy reaching the page, the question on closing a modified
tab, a second pane made and closed. The `paste` event of the browser
could not be produced in the headless test: the message it sends was
checked, not the event.

Not there yet: the files of the user do not survive the page (nothing
is kept in the browser); Edit → Paste and the paste keys of Emacs use
what the core kept, not the clipboard of the browser; nothing but text
is copied out (no HTML, no pictures in); "Close TeXmacs" ends the
worker and leaves the page dead; the panes cannot be resized or split
in the other direction; images are not picked in several formats, and
directories not at all.

**Step 6, first part** (2026-10-09): views in dialogs, and the tools.

- **A view in a dialog** is a view as that of a pane, which is what the
  design asks. `texmacs-output` (a document which is shown: the sample of
  the font selector) and `texmacs-input` (a document which is edited: the
  definition in the macro editor) come out of the serialiser as a node
  `view` with the number of the view and the size it wishes. The page
  puts a canvas there, which tells its place and gets its pixels like the
  canvas of a pane; one which is edited also sends its keys and its
  pointer. The core draws every view which has a place, editor or not.
  The serialiser keeps the widget with the part of the interface, so the
  view lives as long as its dialog; the buffer of an edited one is closed
  with it.
- Scheme learns the number of the view from `texmacs-widget-size`, which
  in Tau answers width, height and number: no new glue.
- **The tools** at the sides and under the views are parts of the
  interface which the core already described (`side-0`, `side-1`,
  `bottom-0`, `bottom-1`); the page shows them, laid out as dialogs,
  when the core says they are visible.
- **Inputs which answer at each key** (`search`, `replace-what`,
  `replace-by`) send their text and the key: the search bar searches as
  one types, and Escape closes it.
- **A part is described again only when it changed** (it was described
  at every update before, which would have rebuilt the search bar under
  the fingers), and all the parts when another window takes the bars.

Checked in Firefox: the sample text of the font selector, drawn and
refreshed when a family is chosen; the macro editor, typing in its
definition; Edit → Search, typing in the bar with the hits shown in the
document, Escape.

The side tools did not show at first: the window answered that its tools
were visible before they had ever been shown, so the core never said that
they became so. They are hidden until shown now. Checked with the
preferences "developer tool" and "side tools" on (the side tools are
behind both, as in the other ports): Format → Paragraph opens in the
panel at the right of the views instead of a dialog. The panel at the
left was not tried.

**Step 6, second part** (2026-10-09): the context menu, the plugins, the
remote client.

- **The context menu** of the editor is a part as the others (`popup`):
  the core describes it when the right button is pressed, and the page
  shows it where the pointer was.
- **Plugins.** A worker has no processes, but this tree already had the
  answer of the browser build of `maxs_texmacs`: a plugin is a Web
  Worker which speaks the protocol of the pipes (`worker_link.cpp`,
  `misc/wasm/workers.js`), and the server already takes what the workers
  say at each pass. In Tau the core is itself a worker and starts the
  plugin as a worker of its own; nothing goes through the page. Linked
  in as it is, with the scripts of Python (Pyodide) and R (webR) next
  to the page. The plugins knew the browser by a function of the Vue
  port (`web-files`); they ask `(in-browser?)` now, which is true in a
  page and false under node. This is the *job worker* of "More than one
  worker", for the plugins.
- **The remote client.** Also there already: in the browser Emscripten
  makes the sockets of the program WebSockets, and the servers of this
  branch serve WebSocket clients (`websocket_contact.cpp`). It works
  from the worker unchanged.
- For the tests the page can run a Scheme command (`scheme`), only when
  it was opened with `?debug`.

Checked in Firefox: the context menu under the pointer; with two panes,
the bars of the one which has the keyboard; a Python session computing
6*7 (Pyodide loaded from the network by the worker of the plugin); a
login on a test server of the desktop build (`misc/wasm/remote/server.scm`)
over WebSocket, whose home directory opens as a tab.

Not done then (the JavaScript plugin, TikZ, Asymptote and R: done
later, see "The other plugins" below; the browser tests run a session of
JavaScript, Asymptote and TikZ, 2026-12-08):
`tree-view`, `color-input` and `ink`; tooltips other than titles (done
2026-12-09, below); the pointer of a view which only shows a document (done
2026-12-10, below);
the dialogs of the Remote menu were not gone through (done 2026-12-09,
below).

**The keyboard, done again** (2026-10-09), as the other ports have it
(`lookup_key` and `postprocess_key_event` of the Vue port, `ime.js` of the
browser build): the first version sent the key which the browser names,
and the browsers do not name the keys the same way while Cmd is down.

- **A key press is a key or text** (`misc/tau/web/keys.mjs`, which needs no
  page). A key has a name (return, left...) or is a character key with
  Control, Command or Alt; its name is the character at that place of the
  keyboard with the modifiers as prefixes, Shift folded into the character
  when it changes it (`M-+`, `M-N`, but `S-left`), Option too save on a
  Mac with Command or Control (`M-A-s`). The character is taken from the
  event when it shows the modifier, else from the layout which the browser
  tells (Chromium), from the keys which were seen typing, and from the US
  keyboard where the key is as there. A place which is not Latin gives
  its Latin key for a shortcut (`C-c` on a Russian keyboard).
- **Text does not come from the keys.** The keyboard of the views is one
  text area which is not seen, at the cursor of the view which has the
  keyboard: what comes into it is sent as text (`text`), which the core
  makes keys of, one for each character, by the names of TeXmacs
  (`tau_text`). Its composition (dead keys, the accents of a Mac, input
  methods) is the pre-edit of the editor while it lasts. The canvas has
  no focus any more; `paste` is an event of this text area.
- **The keys of the browser.** Those it keeps anyway and reloading are
  left to it; a key pressed while nothing has the keyboard goes to the
  view of the active pane; the zoom keys never zoom the page.
- `misc/tau/test/keys-test.mjs`, run by `make check`: 59 key presses and
  their names (a Mac and not; US, German, French and Russian keyboards;
  the key given with Shift or without). `?trace-keys` in the address logs
  each key press and what was made of it.

Checked in Firefox: typing with `<`, `>` and `&`, a composition (as the
events of a dead key) shown and committed, text in other alphabets, the
zoom keys, a click which keeps the keyboard, typing in the definition of
the macro editor and in the search bar. Not checked: a real dead key and a
real input method (the test sends their events), Safari and Chrome, a
keyboard which is not US.

**The icon bars at the left, the panes resized** (2026-10-09).

- As in the prototype of the browser build (`docs/wasm/README.md`, "The
  icon bars at the left"): the main and the mode icon bars are two columns
  at the left, from the menu bar down to the footer; the focus bar and the
  user bar stay above the views. It is a layout of the page (a grid,
  `body.tau-bars-left`): in a column the separators lie flat and a menu
  opens at the right of its button. The preference "icon bars" (`left`,
  the default, or `top`; in the General tab of the preferences) goes to
  the page with the state of the buffers; `?bars=top` or `left` in the
  address says it whatever the preference.
- The line between two panes is dragged to share the width otherwise; a
  double click gives them the same width again. The shares are kept when
  a pane comes or goes.
- A bar, a column of icons, the tabs of a pane or a menu whose items do
  not fit scrolls (the wheel too, sideways for a row), with a chevron at
  each end where there is more (`fit` in `chrome.mjs`): a click moves by
  most of what is seen, holding it goes on, and in a menu the pointer
  over it is enough. The bars do not wrap any more.

**The core without windows** (2026-10-09).

What a window did in the core was surveyed first: 68 functions of the
glue and 61 of Scheme have a window in their name, but most of their uses
are dialogs (`dialogue-window`, 126), tools which only need to know for
whom they are, the bars and the geometry of a view. What needed a window
was "which view is shown where", and what a newly opened document
replaces.

- **A place is a number.** `tm_window_rep` is gone. A view has a place
  (`tm_view_rep::place`, 0 when it is not shown): the place of a pane of
  the page, or of a field of a dialog (a negative number, which is not
  listed). The core keeps the list of the places of the panes and the
  zoom factor of each, which stays when another buffer is shown there
  (`Texmacs/Data/new_window.cpp`). Scheme names a place by the url which
  named a window (`tmfs://window/N`), so that `current-window`,
  `window-list`, `window->buffer`, `switch-to-buffer`, `open-window`,
  `kill-window` and the others are what they were, over places.
- **A new place is made by the core at once** (`open-window`, a buffer
  opened in a new window), so that the commands which follow find their
  buffer there; the page learns it with the view which is shown and makes
  a pane. The last place stays.
- **The view answers for itself.** It is its own canvas: its size, its
  extents, where it scrolls and its zoom factor are asked of the editor,
  not of a window which passed the question on.
- **The bars are of the page.** The frame describes the menu, the icon
  bars and the tools for the view which has the keyboard, each when it
  changed and all of them when another place takes them
  (`describe_part` in `tm_frame.cpp`); whether a bar is shown is a flag
  of the Tau layer, and the footer goes straight to the page. The tools
  are kept for the page and not for a place (`window-tools-table`).
- **A view in a dialog** has a place and no window: its widget, for
  Scheme, is the editor itself with what is done when the dialog goes.
- What went with the window: its widgets, its title, the cache of menus
  per window, the prompt in the footer and the old dialogs of
  `tm_dialogue.cpp` (questions are asked by `tau-interactive`).

**The names in Scheme** say what things are since (2026-10-09), about
530 uses in 51 files, the glue with them:

- a place: `current-place`, `place-list`, `places-number`,
  `place->buffer`, `buffer->place`, `buffer->places`, `place->view`,
  `place-focus`, `switch-to-place`, `open-place`, `clone-place`,
  `kill-place`, `safely-kill-place`, `load-buffer-in-new-place`,
  `with-place`, `place-per-buffer?`, the zoom factor and the properties
  of a place; its url is `tmfs://place/N`;
- what a tool is given to know for which document it is:
  `place-get-init`, `place-set-init`, `place-get-env`,
  `place-cell-get-format`, `place-table-set-format*`, `place->tools`...;
- a view: `get-view-width`, `get-view-height`, `refresh-view`,
  `recenter-view`.

Kept: `dialogue-window`, `top-window` and the commands which open one
(`open-preferences-window`...), which do open a window of the page, a
dialog; the labels of the menus ("New window"); the names of preferences;
`alt-window-*`, which do nothing and are still called by the tooltips and
two tools; and in the messages of the page a place is still `window`.

All the tests of the page pass as before: the keys, the dialogs, the
tabs and the files, two panes made and closed, a view shown and a view
edited in a dialog, the search bar, a side tool, the zoom keys, the
columns of icons; and `make check`.

**The tests in the tree** (2026-10-09), in `misc/tau/test`.

- `make check` (node, no browser): the table of the keys
  (`keys-test.mjs`); a document converted to PDF; and the test suites of
  TeXmacs (`TeXmacs/progs/check`, 50 of them) run by the core
  (`suites-test.mjs`). Seven suites cannot pass in Tau and are listed
  with their reason in `suites-expected.txt` (no processes: `glue`, `git`,
  `plugins`; no Ghostscript: `convert-more`; Latin Modern for the TeX
  fonts: `typeset`, `version`; and `parse`, two Julia declarations, not
  looked into). The run fails when another suite fails, or when a listed
  one passes. The suite of the editing, which goes through buffers, views
  and windows, passes on the core without windows; it found that an
  empty clipboard was not the tree "none".
- `make browser-check` (a browser without a display, driven by
  puppeteer-core, which is looked for in `build-tau/tools`:
  `browser-test.mjs`): 14 tests, each on a page opened anew, which do
  what a user does and check the page and the messages: the start, typing
  and a composition, the zoom keys, the menus and the context menu, a
  question, the preferences, a view shown and a view edited in a dialog,
  the search bar, the tabs and the files, the panes, a side tool, the
  bars above, and what does not fit. `ONLY=<name>` runs some of them.
  Not there: the clipboard of the system, a real dead key or input
  method, the file chooser, and what needs the network (Python, a
  server).

**A long document in Safari** (2026-10-09): opening the user manual ended
the core there, with "Maximum call stack size exceeded" and then calls to
functions which are not there. Safari gives a worker a small stack, and
`remove` on a list called itself once for each item (the links of a
manual are thousands). The functions of `Kernel/Containers/list.cpp` do
not call themselves any more (`N`, `copy`, `*`, `head`, `remove`,
`contains`, `<<`, the comparisons...), as the destructor of a list
already did not. Found with a build which keeps the names of the
functions (`--profiling-funcs`) driven in Safari by `safaridriver`.

Two things showed then, which were not of Safari:

- the view told where it scrolls as its top left corner and was told as
  its centre, so that reading the position and setting it again moved the
  view by half its size;
- the manual opened at its last page: the table of contents and the
  index, written at the end, took the cursor there. `delayed-update`
  (`doc/tmdoc.scm`) keeps the cursor where it was.

The build of the page puts the program and its script in place together:
a page loaded while the link ran could get one of each, which fails the
same way. `?trace-scroll` logs where the editor asks its views to scroll.

**What is kept, and what happens when Tau stops** (2026-10-09).

- **The home directory is kept in the browser.** `/home/tau` is in
  IndexedDB (IDBFS, `misc/tau/web/tau-pre.js`): read before TeXmacs
  starts, written back a moment after each change. The preferences
  (`~/.TeXmacs`) and the documents of the user (`~/Documents`) are there
  when the page is loaded again. One page keeps it, the one which holds
  the lock `tau-home`; another page of Tau in the same browser works in
  memory and says so in a line above its views. `?nohome` keeps nothing
  (the tests).
- **Save keeps, Download gives.** A document is saved in `~/Documents`
  and is not handed to the browser as a download any more; File →
  Download gives the file of the current document, and what is exported
  (PDF...) is still given at once. A file which is dropped on a view is
  copied to `~/Documents` and opened. (File → Load first offered a list
  of the documents which are kept; the panel of the files replaced it,
  see below.)
- **Closing TeXmacs** (which asks about what is not saved) writes the
  home directory and starts the page again, as the browser build of
  `maxs_texmacs` does.
- **Leaving the page** with documents which are not saved asks first
  (`beforeunload`).
- **When the program stops** on an error it cannot go on after (a trap of
  WebAssembly, the stack of the browser), the worker tells the page
  (`stopped`), which covers the views with what happened and a button to
  start again, where it went on taking keys for nothing.

(After "Save as" of a document which was saved before with the key, its
tab stayed marked as changed though the file was written: found and
fixed later, see "The files in the browser".)

**Drawing, scrolling and pasting** (2026-10-09).

- **A paint is the rectangle which changed.** The view notes the pixels
  which a repaint touched (`drawn_x1`... in `tau_widget`), and those
  alone are copied and sent, with their place in the canvas; the whole
  canvas goes when the view scrolls or is resized. A key in a pane of
  2074×1318 pixels sent 11 MB before, and sends the line which changed.
- **Scroll bars** on the panes, drawn by the page from what the core
  tells with each paint (the size of the document and where the view
  is): the thumb is dragged, a click beside it moves by what is seen.
  They ask the core to scroll, as the wheel does; the core is still the
  one which scrolls.
- **Paste from a menu** asks the page for the clipboard of the browser
  (`paste-request`; the browser may ask the user), and pastes what
  TeXmacs kept when the page cannot read it. The key which pastes still
  goes through the `paste` event of the browser. Both end in
  `kbd-paste`, so that what a mode does on a paste still holds.

Not done here: the caret and the selection are still drawn by the core
(with the rectangles, a caret which moves is a small paint); what is
copied is text only, as in the other ports. (The keyboard in Chrome, with
an input method and a dead key made by the browser: 2026-12-08 below.)

**Preview, full screen, tooltips** (2026-10-09).

- **Print and Preview** write a PDF and give it to the page
  (`web-open-pdf`, the function which `tm-print.scm` already calls in the
  browser build; `open-pdf`), which opens it in a tab of the browser:
  read, printed and saved there. When the browser refuses the tab (the
  document took long, no click is recent), a line above the views has a
  link to it.
- **The full screen and presentation modes** hide the bars, the tabs and
  the scroll bars, and ask the browser for the screen (`fullscreen`);
  when the user leaves the full screen of the browser, TeXmacs leaves its
  mode. "The header" of TeXmacs is the menu bar with the icon bars: all
  go when it is hidden.
- **Tooltips of a document** (the text of a reference, of a note): the
  widget of `tooltip.scm` is a view, which the page shows in a small box
  over the document where TeXmacs places it (`tooltip`).
- A view whose place is told again is drawn again whole: the page drops
  what was drawn for the place before, and a small view which was placed
  twice stayed empty.
- The warnings of a document do not open the dialog of the messages any
  more ("open console on warnings" is off; errors still do).
- The tools at the sides are made wider or narrower by their edge.

Left: `tree-view`, `color-input` and `ink` in dialogs (one use each
outside the tests: the tool of the patterns and the handwriting), and
panes one above the other.

**The other plugins, and the palettes of colours** (2026-10-09).

- **JavaScript, TikZ and Asymptote** are there as in the browser build of
  TeXmacs. The JavaScript of a session runs in the worker of the core:
  `misc/wasm/javascript.js` (the global `TeXmacs`, with `TeXmacs.scheme`)
  is linked in, and the two functions of the core which it calls have
  their names of the Vue port in `tau_gui.cpp`; there is no `document`
  in a worker. The programs of TikZ (TikZJax) and Asymptote are fetched
  at their pinned versions by the scripts of `misc/wasm` and put next to
  the page (`PLUGIN_PROGRAMS=no` leaves them out).
- Tried in Firefox, each in a session: JavaScript (`TeXmacs.scheme
  ("(+ 1 2)") + " and " + 6*7` gives "3 and 42"), R (`6*7`, webR from the
  network), Asymptote (`write(6*7);`), TikZ (a circle, drawn), and Python
  before.
- **The colour menus have the palettes of the Vue interface**
  (`docs/typographic-palettes.md`): the list "Palette" above the grid
  chooses the standard grid or a typographic palette, and the grid
  changes in the open menu. For this a menu of the page shows a colour
  or a pattern as a swatch (the colour as the core resolves it, the
  pattern as a picture of the core), a row, a list to choose from, and
  keeps a part which the core describes again (`refresh`) as a dialog
  does.

Not gone through then: the dialogs of the Remote menu (done 2026-12-09, see "The windows of Scheme, Chrome, dark colours").

**The icon of Tau** (2026-10-13): a bold upright sans serif tau between
peach chalk angle brackets, centered on a blue slate blackboard with a
faint grid, a soft light gradient and rounded corners. The glyphs and
tile have quiet slate borders. The approved raster master is
`misc/tau/icons/tau.png`, with an editable vector reconstruction beside it
as `tau.svg`; `misc/tau/icons/README.md` describes the exports
and how to regenerate them. The page uses `misc/tau/web/icon.png`, with
192-pixel and 180-pixel exports for the browser and touch icon. The macOS
icon is `packages/macos/Tau.icns`, with standard and Retina representations
from 16 to 1024 pixels. As in the page of TeXmacs Vue
(`misc/wasm/progress.js`, `frame.js`), it is shown:

- on **the panel of the loading** (`app.mjs`): the icon, the name, a few
  words and a link to the sources, a bar and a line which tell the share
  downloaded and the time left, then that TeXmacs starts. The worker
  counts the bytes of the program as the browser compiles them and those
  of the files of TeXmacs (`progress`). The panel fades when the first
  view is drawn; an error stays on it;
- at **the top left of the page**, before the menu bar: a button whose
  menu says what Tau is, what is kept in the browser and how much, the
  options of the address of the page, and has "Start Tau again" and
  "Forget everything kept in this browser".

**Safari, the CI, and the last suite** (2026-10-10).

- `make safari-check` (`misc/tau/test/safari-test.mjs`), by hand on a
  Mac: Safari is driven by `safaridriver` ("Allow remote automation" in
  its settings). The page starts, text is typed, a dialog with a field
  which is edited is opened and closed; `SAFARI=--manual` also opens the
  user manual and waits for its passes of typesetting, which is what
  overflowed the stack of the worker. All of it passes.
- `.github/workflows/tau.yml` builds the slim MuPDF (cached), the page
  and the node build, and runs `make check` and `make browser-check`
  (Firefox) on the branch `tau_ci` only, as the other builds of the
  repository run on branches of their own: `git push origin
  wip_tau:tau_ci`. The page is kept as an artifact of the run. Not run
  yet (nothing was pushed to `tau_ci`); the tests of the page were only
  ever run on a Mac.
- The page is published at https://mgubi.github.io/tau/ from a repository
  of its own, `mgubi/tau`, as Vau has one: the GitHub Pages of this
  repository are those of the browser build of `maxs_texmacs`, and the
  two builds stay independent. That repository holds one workflow
  (`pages.yml`) and no sources: it checks out `wip_tau` here (the
  repository is public, so no token is needed), builds the slim MuPDF
  and `make web`, and deploys `build-tau/out/web` as it is (the page
  only uses relative addresses and needs no special headers). It does
  not run the tests, which are those of `tau.yml`. A push to `wip_tau`
  does not publish: `gh workflow run pages.yml -R mgubi/tau [-f
  ref=...]` does.
- The suite `parse` fails for the fonts too: two Julia declarations are
  read back from the glyphs of an EPS file, which Tau writes with
  OpenType fonts. The check passes in `maxs_texmacs`, native and
  WebAssembly.

### The files in the browser

- **A panel of the page** (`misc/tau/web/files.mjs`), after the one of
  the browser build of `maxs_texmacs` (`misc/wasm/files.js`), shows the
  home directory which is kept in the browser and is where a file is
  chosen. It has three places: the files of the user (`~/Documents`, and
  the home directory above it), the TeXmacs folder of the user
  (`~/.TeXmacs`) and the files of TeXmacs (`/texmacs`), which are only
  read. In it: add files, a folder with what it holds or a zip which is
  unpacked (the choosers of the browser, or a drop on the panel), make a
  folder, rename, delete, save a copy on the computer (a folder as a
  zip), open a document; "customize" copies a file of TeXmacs to the
  same place of `~/.TeXmacs`, where TeXmacs looks first (a folder is
  copied into the one of the user: the files of the same name are
  written over, the others stay). What is added under a name which is
  taken is asked about first: written over, or kept besides under
  another name. A PDF or an image opens in a tab of the browser, unless
  an image was asked for; an image is the picture (`<img>`) of a page
  made for it, never a document of its own: an SVG file may carry a
  script, which would run as a script of Tau and reach all the files.
- **Open and save** are the same panel: `tau-choose-file` posts `files`
  (`mode` open or save, a ticket, the title, the type, for a save the
  name which is proposed and the folder of the document) and the page
  answers `chosen` with the path, or an empty one when the user gives
  up. A save over a file which exists asks first. What is exported is
  still given to the computer once written. File → "Files in this
  browser..." and the menu of the icon of Tau open the panel to browse
  (`tau-files`).
- **The file system is in the worker**, so the panel asks: `fs` with a
  number and an operation (`list`, `read` a file or all the files of a
  folder, `write`, `mkdir`, `rename`, `remove`, `copy`, `backup`,
  `restore`), answered by `fs` with the same number and a value or an
  error; the bytes are transferred, not copied. The worker only writes
  under the home directory and only reads there and under `/texmacs`.
  The zip files are made and read in the page, with the compression
  streams of the browser.
- **Backup**: the whole home directory but the temporary files and the
  caches (the documents, and `~/.TeXmacs` with the preferences and what
  the user added), in a zip with a note (`tau-backup.json`: format,
  date, address of the page, number and size of the files); the entries
  keep the times of the files. Restoring takes such a zip (one without
  the note is refused, an entry whose path would leave the home
  directory is skipped) and asks, showing its date and contents, with
  two answers: "Restore" writes its files over those of the same name
  and keeps the others; "Replace everything" first deletes all that is
  kept, for an exact copy of the backup (the browser build of
  `maxs_texmacs` asks for a Reset before, for that). Only the page which
  keeps the home directory restores; the worker then does nothing more
  (the core would save its preferences over the restored ones), writes
  the home directory to the browser, and the page starts again. Both
  are in the panel and in the menu of the icon of Tau.
- **A restore does not stop half way.** The worker first checks all of
  it (the paths, a file of the backup where a folder is, or the
  reverse) and refuses before anything is written; only then the core
  is stopped (`tau_freeze` ends its turns too) and the files written.
  An error after that (the browser has no room: `tauSaveHome` now says
  so) is told to the user, and the page starts again all the same,
  with what the browser kept. A backup has its folders which are
  empty. A zip of more than 65535 files has the end record of zip64,
  the bytes of each entry are checked when read, and a backup which
  has fewer files than its note says is told as such and is only
  merged, not put in place of everything.
- While the panel is open the keys do not reach the core, and the
  keyboard goes back to the view when it closes. Its questions (a name,
  a confirmation) are a line of the panel, not dialogs of the browser.
- **What is dropped on a view** (files, folders with what they hold) is
  copied to `~/Documents` under names which are free, never over a file
  which is there. Documents are opened; images, when no document came
  with them, are inserted where they fell (`drop` to the worker,
  `tau_drop`, which gives the editor an `image` for each as a drop of
  TeXmacs does); a folder is shown in the panel and its document opened
  when it has one.
- **The address of the page** opens a document once the core is ready:
  `?file=<path>` one which is kept or a file of TeXmacs (a path under
  `/home/tau` or `/texmacs`, nothing else), `?open=<address>` one of
  the web, which the page fetches (the other site has to allow it) and
  the worker puts in `/tmp/web`, not among the documents of the user.
  The address runs nothing (the `?x=` of the browser build is not
  there).
- **A document which was saved looked modified** after "Save as" when
  the first save was made with its key: the shortcut leaves a marker in
  the history of the changes, the save point was recorded with it, and
  when the marker went and the last two entries were joined
  (`archiver_rep::simplify`) the depth changed under the save point.
  The save point at the top of the history now follows the join, and a
  save point above a marker goes down with it when the marker is taken
  out (`forget_marker`: a save from the menu while a shortcut was
  pending, then a change from a menu, left the document held to be
  saved). This is the code of TeXmacs, not of Tau.
- `make safari-check` also goes through the panel (a file added, a zip
  and a backup, a save). The texts of the panel are not translated.

### When the core is busy

- The core works in the worker, which answers nothing meanwhile (a
  document is loaded, a long one typeset, a file of TeXmacs fetched);
  the page stays responsive and says so. It asks the worker a few times
  a second whether it is there (`ping`, answered `pong` by the script of
  the worker, before the core): an answer which is more than 300 ms late
  is the core at work. Then a thin bar runs along the top of the page
  and the views have the cursor of progress; after 2 s the footer says
  "Working…". The answer ends all of it. This needs nothing of the core
  and sees every kind of work, also the one which no message of the
  page started.
- What is typed meanwhile waits in the queue of the worker and is
  applied after. The work cannot be stopped from the page (a program in
  WebAssembly is not interrupted), and how far it is cannot be told: the
  core would have to post that from inside its loops.
- Nothing is asked while the page is hidden, nor shown once the program
  stopped.

### The wheel and the pointer, when the editor takes them

- **The wheel for the editor.** A view is scrolled by the wheel
  (`scroll`), unless the editor which has the keyboard captures it
  (`wheel-capture?`: the graphics, the page of the design of the fonts,
  whose list scrolls in a page which does not): then it gets a "wheel"
  event with the displacement in points, y up, as in the Qt and Vue
  ports (`tau_scroll_by`), at the place of the pointer, which comes
  with `scroll`.
- **The time of a click** is when it happened in the page (`at` of
  `mouse`, which the worker gives the core as an age), not when the
  core comes to it: two clicks which waited behind a busy core were a
  double click.
- **One step at a time.** The wheel and the pointer say more than the
  core may follow when a step is costly (the list of the fonts is
  typeset and drawn again: some 80 ms): the steps waited in the queue of
  the worker and were each done in turn, long after the hand stopped,
  with the bar of a busy core. Now one `scroll` or one move of the
  pointer is with the core at a time: the page sends a `ping` after it,
  and what comes before the `pong` is added up (the wheel) or replaces
  what waited (the pointer), and goes then. Any other message first
  sends what waits, so that a press never overtakes a move. Forty steps
  of a swipe become some eight, the last drawn a moment after the hand
  stops.
- `?profile` in the address sets `TEXMACS_EDIT_PROFILE`: the times of
  the typesetting and of the drawing of TeXmacs in the console, with
  those of a turn of Tau (the editors, the drawing and the sending, what
  is made for the page) and of a wheel which the editor takes. It showed
  40 ms of a step of the list of the fonts in an estimate of its height
  which was computed again each time (`fonts/font-design.scm`, kept
  now); 30 ms of typesetting and 40 ms of drawing remain.
- **A canvas which holds the cursor** is scrolled so that the cursor is
  seen whenever the document changes (`cursor_visible`), and a scroll is
  such a change: once the cursor was in the list of the fonts (any click
  there), its scroll bar and the wheel were undone at once. What the
  user asks of a canvas is now set with `canvas-scroll-set`
  (`generic-edit.scm`: the change with `THE_FREEZE`, which keeps the
  view from following the cursor that time), by the bar
  (`scrollbar_box_rep`), by `mouse_scroll` and by the page of the fonts.
- **A drag belongs to the box which took the press** (`edit_mouse.cpp`):
  the bar of a canvas is narrow, and a drag whose pointer left it
  sideways went to the text under it, which it selected. A bar now
  says where it is when it is pressed (the message "grab"), and the
  drag goes to its nearest point: along it when the pointer is beside,
  to its end when the pointer is past it, never into another box. The
  release on the bar, or at the end of such a drag, does not move the
  cursor, nor does a second click (a double click put the cursor under
  the bar and scrolled the list back). A box which takes the press
  without grabbing (a button) gets the drags over it only, so that it
  is not drawn as pressed with the pointer away. These are in the code
  of TeXmacs, not of Tau.
- **A move which came after its press.** The moves of the pointer were
  kept for the next frame of the page, the presses and the releases sent
  at once: a move from just before a press arrived after it, saying that
  no button was down, which the core took for the release; the release
  itself was then a second click (a click after a move of the pointer
  selected a word, or did nothing). The moves and the steps of the wheel
  now go through the pacing above, which keeps their order.
- Seen, not changed: the page of the fonts is 4 pixels higher than its
  view, which gives the view a scroll bar.

### A thread for the drawing?

- Asked 2026-10-13: the core would write down what is to be drawn (a
  display list) and another worker would draw it, with MuPDF there. The
  typesetter does not call MuPDF (the metrics are FreeType's); the core
  uses it for the sizes of the images, the pictures of snippets, the
  attachments of a PDF and PDF to SVG, which would become requests.
- Measured first (`misc/tau/test/render-bench.mjs`; `tau_dry` makes the
  renderer write its commands down instead of drawing; Firefox, a view of
  1280 × 860 at density 2, means of a step, in ms of the core):

  | document | scroll: turn | drawing | of which saying what to draw | typing: turn | typesetting | drawing |
  |---|---|---|---|---|---|---|
  | prose | 6.8 | 5.4 | 1.1 | 5.0 | 2.5 | 0.7 |
  | maths | 7.0 | 5.3 | 1.6 | 6.7 | 4.0 | 0.7 |
  | tables | 7.4 | 5.7 | 2.0 | 6.7 | 4.0 | 0.7 |
  | pictures | 5.8 | 4.2 | 0.2 | 5.9 | 2.0 | 1.8 |
  | user manual | 7.8–9.5 | 6.1–7.5 | 2.0–2.7 | 139 | 135 | 1.0 |

  A view which is drawn whole is some 1800 commands, 32 KB of them. The
  copy of the pixels for the page is 1.2 ms of a scroll.
- **The user manual as one book** (Help → Manual → User manual: 13000
  lines, 642 views high) scrolls as the others do, and a key costs it
  135 ms, all of it typesetting: 112 ms in the pages (with the breaks
  reused) and 17 ms in the bridges (2 redone, 3028 reused), 1 ms of
  drawing. A thread for the drawing changes nothing there; what a long
  document needs is in the making of the pages. A view of it is some
  9700 commands (5000 rectangles and 4000 changes of state for 640
  glyphs: the backgrounds of all the boxes of the document, drawn for
  any region; fixed 2026-10-15, `box_rep::redraw_background`, see
  "Drawing on the GPU": a whole view of the manual is now some 1600
  glyphs and 90 rectangles).
- **What the key cost in the manual** (looked into the same day): 94 of
  the 113 ms of the pager were the headers and the footers of the 379
  pages, typeset again at every pass, and 12 the texts of the pages,
  stacked again. Both are kept from a pass to the next by the work on
  the typesetter in `maxs_texmacs` ("The pages of the last pass",
  `make_pages.cpp`; `TEXMACS_PAGE_REUSE=check` makes them again and
  compares), which is taken here; a cache of the headers alone which was
  first written for Tau was dropped for it.
  `render-bench.mjs --env TEXMACS_PAGE_REUSE=check --stress 1` (new
  lines, a chapter, a section, all undone) is the check in the browser.
  `?debug&env=NAME=value` sets such a switch of TeXmacs in the page.
- **What is left of an edit in the manual**, stage by stage
  (`render-bench.mjs --only manual --edits 1`, means in ms; measured
  with the cache of the headers alone and with timers in the pager which
  were taken out again):

  | | a character | a new line | a line removed |
  |---|---|---|---|
  | typesetting | 64 | 91 | 73 |
  | the bridges (2 to 8 typeset again, 3000 visited) | 19 | 17 | 17 |
  | the pager: the breaks (signature, matching, search) | 20 | 45 | 29 |
  | of which the search itself | 5 | 13 | 7 |
  | the pager: the format of the pages | 12 | 12 | 12 |
  | the pager: headers and footers | 4 | 7 | 4 |
  | the change log | 4 | 6 | 7 |
  | the environment at the cursor | 3 | 3 | 3 |

  (Some of the twelve characters change the number of lines, hence a
  search in the first column: 8 ms of breaks when there is none.) The
  menus, a moment after the last key: 15 ms, 8 of them the focus icons.
  No footnote or float is formatted by the pager: their boxes come from
  the bridges and are only stacked. One structure which is a single unit:
  a table of 60 rows by 6 costs 7 ms for a character in a cell; a
  paragraph of 4000 words 122 ms, all of it broken into lines again.
- **Not worth it for these**: a step of a scroll would go from 7 ms to
  some 3, a key from 6 ms to some 5.5, both well inside a frame today.
  The page of the design of the fonts (40 ms of drawing for a step) is
  the exception, and a matter of its own.

### Drawing on the GPU (2026-10-15)

- **In a large view it is worth it.** In a view of 1900 × 1180 at
  density 2 (a canvas of 7.9 million pixels, a laptop's screen) a step
  of a scroll is 13–28 ms in the page, the drawing growing with the
  pixels; the maths, the figures and the manual pass a frame of 16 ms.
  Natively the core draws such a step in 10 ms and sends it in 6.6
  (36 MB through the pipe).
- **Two faults first.** The backgrounds of all the pages of a document
  were said for each rectangle cleared (`box_rep::redraw_background`:
  12.8 million rectangles in 70 steps of the manual, 197000 now; also
  in TeXmacs itself, PR 364 for `wip_fixes`), and a key asked for the
  same regions two or three times (the outlines around the cursor:
  `without_repeats` in `tau_widget.cpp`, 70 regions to 19). A key in the
  manual is drawn in 8.8 ms instead of 47.
- **The prototype** (`render-bench.mjs --gpu`, the debug message `gpu`):
  the MuPDF renderer of the core records what it would draw, in the
  pixels of the view (`mupdf_record`: rectangles, glyphs, lines,
  polygons, arcs, the clip, pictures; a glyph and a picture sent once),
  and the page draws it with its canvas. The view of the manual is the
  same but for 8 of its 3.7 million pixels. A step of a scroll, core
  and page, the page waiting for its canvas, in ms:

  | document | CPU | GPU |
  |---|---|---|
  | prose | 15.1 | 10.1 |
  | maths | 14.2 | 9.4 |
  | tables | 14.0 | 9.2 |
  | pictures | 12.9 | 7.6 |
  | figures | 27.6 | 10.0 |
  | user manual | 17.4 | 11.6 |

  The core's part goes from 10–25 ms to 1–4: it is free sooner for the
  next key. Typing changes little (a small region).
- **A scroll moves the pixels** (protocol 3): the core moves those of the
  view (`shift_pixels`) and draws only the strips which come into it; the
  paint says the shift (two more numbers in `PANT`), and the page and the
  shell move theirs first. A step: the core's part 2.5–3.7 ms instead of
  12–25 in the page; natively 2.0 ms of drawing and 2.8 MB instead of
  9.9 ms and 36 MB.
- **The desktop** (`THORVG=<prefix>` for the shell, `TAU_GPU=1`): the core
  sends the commands (`DLST`, after "gpu 1"), and the shell draws them into
  a texture of the view with `vue_gpu` (its glyphs from the atlas:
  `gpu_draw_coverage`). The same to the pixel in the document; 10 KB a
  step through the pipe, the shell's repaint 0.06 ms a frame.
- **Transformations and patterns** (9 and 10: the matrix MuPDF
  concatenates, which the page and the shell apply; a clip under one said
  in the pixels of the view, within the one before); a background or a
  rectangle with a pattern drawn tile by tile, a polygon or an arc with
  one drawn by MuPDF into a picture. Pictures are named by their file
  and size on the screen when the renderer knows them.
- **What the page spends on the commands** (`replay-bench.mjs`; with
  `?gpusync` each frame tells its shift, its calls to the canvas and the
  drawing the canvas does when waited for). Safari, a canvas of 2874 ×
  1848: when the glyphs are known, a scroll step is 4–5 ms with pixels or
  commands, and nearly all of it is the shift (the canvas drawn on itself,
  3.5–4 ms; 6–8 ms in Firefox); the calls are 0.03–0.3 ms, a whole view
  of 3354 glyphs 7 ms against 4 with pixels. Where the glyphs are new (the
  manual: 9 glyphs and 12 inks a step, 48 and 73 a view) a step is 10 ms
  and a view 30: a small canvas made for each glyph and each of its
  colours costs about half a millisecond in Safari. So first one canvas
  for all the glyphs (an atlas, also in 2D), and the shift without
  drawing the canvas on itself (two canvases, or the view moved);
  WebGL after that, if the calls weigh then.
- **The atlas** (done): the page keeps the coverage of each glyph, and
  draws a glyph in a colour, the first time, into pages of 1024 × 1024
  (eight, emptied and filled again from the coverage when they overflow).
  Written into a page between two copies from it, a glyph cost as much as
  a canvas of its own (Safari gives the whole page to the GPU again), so
  the glyphs new to a frame are written into the pixels of the pages,
  kept by the page, and each page gets what changed once before the
  frame. Safari, the manual: a step 10 → 4.5 ms, a whole view 30 → 4.4
  ms (3 with pixels); headless Firefox, which draws without the GPU, is
  as before (a view 12 ms, the calls). The pixels are as before (8 of
  3.7 M differ in a table of the documentation, also after the atlas has
  been emptied many times).
- **Two canvases, and WebGL** (`tau.mjs`, `pairSurface`; `gl.mjs`, `?gl`).
  A pane has two canvases, one over the other: a scroll draws the one
  shown into the other, which is shown then (the one above, which has the
  events, is made transparent). WebGL keeps the view in two textures in
  the same way; rectangles are triangles, glyphs rectangles of an atlas
  of their coverage (a byte a pixel, the colour given with the corners),
  pictures textures, lines, polygons and arcs drawn by a 2D canvas and
  given as pictures; a transformation moves the corners, a clip is the
  scissor. `?gl` asks the core for the commands when the page starts; a
  context of WebGL lost and back asks for the view again (its place).
  The pixels are those of the commands drawn by the 2D canvas (2836 of
  3.7 M differ from those of the core on rotations and patterns, as with
  the 2D canvas; a texture of the view left bound while drawn into had
  made WebGL drop what was drawn). The user manual, a canvas of 2874 ×
  1848 (1792 in Firefox), ms a frame with `?gpusync` (which waits for the
  canvas: WebGL pays a read of the GPU each time):

  | | step, pixels | step, commands | view, pixels | view, commands |
  |---|---|---|---|---|
  | Safari, one canvas | 4.2 | 4.5 | 3.4 | 4.4 |
  | Safari, two canvases | 1.8 | 2.9 | 3.5 | 4.5 |
  | Safari, WebGL | 3.3 | 2.8 | 8.5 | 3.6 |
  | Firefox (a window), one canvas | 13.7 | 35 | 16 | 34 |
  | Firefox, two canvases | 9.5 | 37 | 9.8 | 15 |
  | Firefox, WebGL | 3.4 | 3.8 | 9.3 | 4.4 |

  In Safari two canvases are enough: a scroll step 4.2 → 1.8 ms, and
  WebGL draws the commands as fast as the 2D canvas draws pixels, not
  faster. In Firefox the 2D canvas is slow and uneven, WebGL is not (a
  step 3.4–3.8 ms, a view of commands 4.4). The pixels of the core given
  to WebGL (a texture of the whole view) are the slow case (8–9 ms).
- **Small fixes taken from wip_other_guis** (2026-10-15, `gl.mjs`). A line
  of two points along x or y, 2 pixels wide at most, is rectangles: in
  WebGL the rows it covers, each of its colour times what it covers of
  them; in the 2D replay a `fillRect`. The paths which come one after the
  other are drawn by the 2D canvas together and given once (unless their
  rectangle would be more than twice what they cover). The canvas of WebGL
  is drawn once for a refresh of the screen (`requestAnimationFrame`), not
  for each frame. The textures of the pictures are those used last, 512 or
  256 MB at most. And the paths of the page have round ends and joins, as
  those of the core and of the shell (the canvas cut them square: 3471
  pixels differed from the core on lines, 3350 now; 2777 → 2708 on
  rotations and patterns; what is left is the core's thin lines, whose
  width the commands round up to a pixel and whose ends they truncate).
  `?gpusync` now waits for the texture of the view, not for the canvas:
  the canvas is drawn at the refresh, as a 2D canvas is put on the screen,
  and neither is counted. The manual, ms a frame with WebGL (step, pixels
  / commands; view, pixels / commands): Safari 2.3 / 2.1, 7.3 / 2.5 (was
  3.3 / 2.8, 8.5 / 3.6, with a draw of the canvas in each); Firefox 2.8 /
  3.6, 7.3 / 3.1 (was 3.4 / 3.8, 9.3 / 4.4).
- **The GPU renderer behind a backend** (merged from wip_other_guis
  through maxs_texmacs, 2026-10-15). `vue_gpu.cpp` asks `gpu_backend.hpp`
  for textures, batches, copies and shapes: OpenGL with ThorVG
  (`gpu_backend_gl.cpp`, WebGL2 when built by Emscripten) or Metal
  (`gpu_backend_metal.mm`, its shapes drawn by Core Graphics). The shell
  builds both with `THORVG=<prefix> METAL=1`, and starts on Metal
  (`TEXMACS_VUE_GPU=gl` for OpenGL); its tests pass with `TAU_GPU=1` on
  either. The merge made the glyphs of the MuPDF renderer bolder (text
  filled and stroked, the stroke "gpu glyph boldness" pixels wide, 0.22).
  In the core of Tau that costs much: a stroked glyph is not taken from the
  cache of MuPDF, and the core drew a scroll step of the manual in 7.9 ms
  instead of 1.5, a typed letter in a long paragraph in 85 instead of 3.5.
  The boldness is 0 by default in the core of Tau (`TAUTEXMACS`), the
  preference still makes it bolder; the glyphs it says as commands follow
  it (`mupdf_glyph_bitmap` draws the text of the glyph filled and stroked,
  once a glyph: 58 pixels differ from the pixels of the core on a table of
  the documentation, at the cursor, instead of 62883 with the glyphs not
  made bolder). With the commands drawn by the GPU, the bolder glyphs cost
  nothing: their coverage is made once. The preferences of Tau have the boldness
  (2026-11-08, "Boldness of the glyphs", 0 by default there): the core
  follows it at each turn and draws its views again, and a glyph said as
  commands has a number for each boldness.
- **The renderer in C++** (2026-10-16). The plan: the core in the worker
  draws its own commands with the renderer of the shell (`vue_gpu.cpp`,
  protocol 3 replayed as `tau_shell_view.cpp` does), on a WebGL 2 context of the
  worker, and gives the page what it drew; one renderer for the shell and
  the page, its glyphs and pictures kept in the core (which can forget a
  picture and draw it again). `gl.mjs` stays, for the cores built without
  it. Done: the OpenGL backend without SDL (`gpu_backend_gl.cpp`,
  `GL_OFFSCREEN`: an OffscreenCanvas which the worker makes, found by
  Emscripten as `#tau-gpu`), `vue_gpu_start` (the renderer without a
  window), and the web core built with it when asked (`THORVG=<prefix>`,
  ThorVG built for WebAssembly with its GL engine; 350 KB more, 21.9 MB).
  `tau_gpu.cpp` draws a rectangle, a line (ThorVG), a glyph from its
  coverage (the atlas) and a moved rectangle into a target and reads them
  back, right in Firefox and Safari 26 (the browser test "the GPU renderer
  of the core"). The commands of the views are drawn so in the worker
  (`replay-bench.mjs --native`, `tau_gpu_frame`: as `tau_shell_view.cpp` draws
  them, into a target of each view).
  The user manual, ms a frame (shift + calls + the GPU waited for, a pixel
  read back), two runs each (a target of each view shifted, not shown):

  | | Safari, step | Safari, view | Firefox, step | Firefox, view |
  |---|---|---|---|---|
  | C++, in the worker | 2.7–3.0 | 2.8–4.1 | 2.8–3.1 | 3.3–5.0 |
  | `gl.mjs`, in the page | 2.3–2.4 | 2.4–3.4 | 2.1–3.3 | 2.3–2.8 |
  | 2D canvas, in the page | 2.9–3.3 | 4.0–5.1 | 18 | 10 |

  As fast as `gl.mjs`, within what one run differs from another. At first
  a view took 16 ms on the GPU in Safari (4.5 in Firefox): the glyphs new to
  a frame were put in the atlas as they came, between the draws which use
  it, and Safari copies all of a texture which changes so (as it did with
  the atlas of the 2D canvas); and each of them ended a batch (50 draws a
  view). `gpu_place_coverage` puts all of them first: one draw a frame, the
  shell too (`tau_shell_view.cpp`).
- **Shown** (`?coregl`, 2026-10-16): the worker draws each view into its
  target and gives the page what changed, as an ImageBitmap with the
  message of the frame in place of the commands (`gpu_show_part`: the
  rectangle copied onto the canvas of the context, sized to it, and
  `transferToImageBitmap`; `tau_js_dlist` takes it). The page shifts its
  canvas and puts the bitmap in, as it does the pixels of the core; it
  learns no glyphs and keeps no pictures. A core without the renderer, or
  a worker without WebGL 2, sends the pixels. Right: against the pixels of
  the core, the tables differ by the cursor (60 pixels), the shapes by the
  edges of their anti-aliasing (2963), as with `gl.mjs`; the browser test
  "the views drawn in the worker". Two ways tried first: the whole target
  given each frame (two copies of the view a step, a shift and a copy to
  the canvas: 3.5 ms in Safari, and Firefox reads the canvas back to make
  the bitmap, 9 ms a view), and the rectangle alone from one target for
  all the views (the rectangle which the core says has a margin of 2 or 3
  pixels which the commands do not draw, the pixels shifted from before:
  lines of other text showed there). A "bitmaprenderer" canvas on the page
  was not faster than `drawImage` (Safari, the whole view). The user
  manual, median ms from a scroll sent to the core done with it (the
  page's canvas not waited for: `replay-bench.mjs --nosync`), with a quiet
  machine:

  | | Safari, step | Safari, view | Firefox, step | Firefox, view |
  |---|---|---|---|---|
  | pixels of the core | 3–4 | 14–21 | 3 (WebGL) – 9 (2D) | 15–19 |
  | `gl.mjs` from the commands | 2–3 | 4–6 | 2 | 4 |
  | the worker, a 2D canvas | 4 | 9 | 7–9 | 12–16 |
  | the worker, WebGL (`&gl`) | — | — | 5 | 18 |

  Faster than the pixels of the core for a view, not yet as fast as
  `gl.mjs`. What costs: in the worker, the bitmap (1.5 ms a step in
  Safari, 2.4 in Firefox; a view 2 and 12: Firefox reads the canvas back);
  in the page, the shift of a 2D canvas in Firefox (5 ms a step), which the
  WebGL surface does not have (`?coregl&gl`: an ImageBitmap into a texture,
  `gl.mjs`). With it Safari seemed slower, but in runs on a busy machine
  (`gl.mjs` itself 3 times slower): not settled.
- **On the canvas of the page** (`?coregl&direct`, 2026-10-16): one
  canvas behind the panes (`.tau-canvas-all`) is given to the worker
  (`transferControlToOffscreen`, the message "canvas", before the GPU
  starts) and the WebGL context is made on it. The page says its size and
  where the view of each pane is on it ("layout": at each place of a
  pane, and when a pane goes or the canvas is resized); the view of each
  pane is drawn into its target, and at the end of a turn
  (`tau_gpu_turn_done`) the targets are copied whole at their places
  (`gpu_show_parts`: the canvas keeps nothing between frames), and the
  browser shows it when the worker is done: no bitmap, nothing for the
  page to draw but the scroll bars and the caret. The canvases of the
  panes have nothing drawn on them, and have the events. One canvas
  because a WebGL context cannot share its textures with another (one
  context for each pane would have the glyphs and the pictures again in
  each). The views of the dialogs are pixels (`tau_gpu_records`: only the
  views of the panes are said as commands); a view which comes to a pane,
  or goes, is drawn again. Without a GPU the worker puts the pixels on
  the canvas, each at its place, with a 2D context; a canvas which had
  WebGL is not asked for one (Firefox 157 broke, "not on worker
  thread!", after a few times); nothing is drawn then while the GPU is
  turned off. The page reads the canvas only through `drawImage`; the
  browser test "the views drawn on the canvas of the page" (two panes, a
  dialog); in Safari, two panes read back. The user manual (one pane),
  median ms as above (`replay-bench.mjs --nosync`), the three ways run in
  turn on a busy machine (only the order counts):

  | | Safari, step | Safari, view | Firefox, step | Firefox, view |
  |---|---|---|---|---|
  | `gl.mjs` from the commands | 2–3 | 4–5 | 2 | 4 |
  | the worker, on the canvas of the page | 2–3 | 5–7 | 2 | 3–4 |
  | the worker, bitmaps | 3 | 7 | 11–13 | 19–21 |

  As `gl.mjs` in Firefox, a view 1 or 2 ms slower in Safari; in Firefox 5
  times as fast as the bitmaps (which it reads back). In the worker a frame costs little: WebGL 0.03 ms a step
  and 0.25 a view, some 60 and 550 calls, none of which waits for the GPU
  (each call timed). NOTE: the rows of the worker in the table above, and
  the first runs of this one, waited for its GPU at each frame (the timing
  of `--native`, which `--core` asked for also with `--nosync`: 2.5 to
  3 ms a frame); `--nosync` no longer times the worker.
- **Left** for it: the pixels of a canvas on which WebGL was, when the
  GPU is turned off (only `replay-bench.mjs` turns it off).
- **The turn of the core** (2026-10-16): the round trip of a scroll is the
  turn of the core in the worker (2.3 of 2.4 ms a step in Firefox, the
  messages and the page the rest), and it was nearly the same with nothing
  drawn (`tau_dry`): the renderer, either, costs under 1 ms of it. Timed
  in its parts (a page isolated, `Cross-Origin-Embedder-Policy`, for a
  clock finer than 1 ms; `?profile` prints only with `&log`), a step of
  the wheel with `gl.mjs`: the repaint 1.94 ms, of which 1.22 moving the
  pixels of the view (`shift_pixels`, 20 MB for a view of 2874×1792)
  which a view said as commands does not draw, and 0.69 the editor
  drawing the strip; then the pending commands and `apply_changes` 0.17,
  `tau_state` 0.13 (it is made at each turn, `buffer-in-menu?` asked of
  each buffer), `wheel-capture?` 0.06. The pixels of a view said as
  commands are no longer moved: a step 3.3 ms to 1.2. A view (the whole
  canvas drawn, nothing moved) is the editor drawing it, 2.4 to 2.9 ms.
- **The four ways** (2026-10-17, after that): `replay-bench.mjs
  --nosync`, two rounds of each, a machine with a load of 2 to 5; mean ms
  (the clock has steps of 1 ms), a step of the wheel / a view; the pixels
  as the WebGL surface puts them (`--gl`):

  | | `gl.mjs` | the worker, on the canvas | the worker, bitmaps | the pixels |
  |---|---|---|---|---|
  | Firefox, prose | 0.9 / 2.6–4.1 | 1.2–1.6 / 3.5–4.9 | 9.8–10.5 / 17–18 | 2.2–2.5 / 16–17 |
  | Firefox, tables | 0.9–1.1 / 3.9–4.8 | 1.4–1.5 / 3.8–5.0 | 10.0–10.2 / 18–20 | 2.9–3.2 / 14–15 |
  | Firefox, manual | 1.3 / 3.5–4.8 | 1.3–1.4 / 4.8–4.9 | 9.9–10.1 / 18 | 3.5–3.6 / 18–20 |
  | Safari, prose | 1.0–1.3 / 3.8–3.9 | 1.3–1.6 / 3.9–4.4 | 1.7–2.3 / 4.5–5.0 | 3.1–3.2 / 12–14 |
  | Safari, tables | 0.9–2.0 / 4.0 | 1.5–1.7 / 4.9 | 2.2–2.4 / 5.0–6.1 | 2.5–3.2 / 14–19 |
  | Safari, manual | 1.5–1.8 / 6.1–6.3 | 1.9 / 5.3–5.4 | 2.6–2.8 / 6.5–7.2 | 3.1–3.6 / 20 |

  `gl.mjs` and the worker on the canvas are within half a millisecond of
  each other (`gl.mjs` ahead for a step, the worker for a view of the
  manual in Safari); the bitmaps are near them in Safari and ten times
  slower in Firefox; the pixels three times slower for a view.
- **Left**: a limit to the pictures kept by the page (WebGL has one for
  its textures; the page cannot forget a picture, which the core sends
  once), and to the glyphs of the shell; the pattern of a rotated shape is rotated with it (MuPDF keeps
  it upright); the commands by default (they are asked for, for now).

### On the desktop

- Asked 2026-10-13: a desktop GUI for Tau, with Vue (the GUI of
  `maxs_texmacs` on SDL3, Clay and the renderer of TeXmacs) in the main
  thread and the typesetter in another. Not as two threads of one
  program: Vue is made of the kernel of TeXmacs (strings, trees, fonts,
  the renderer), and the kernel is for one thread (plain reference
  counts, one allocator, caches which are globals, one context of
  MuPDF). As **two processes**, which is what the page and its worker
  are: the core as it is, and a program with the windows, each with its
  own kernel if it needs one, and the protocol between them.
- **A trial** (`misc/tau/native`): the core builds for the machine from
  the same sources and configuration (`Makefile`, `config.h` with
  pointers of 8 bytes; MuPDF, FreeType and SDL3 of the system), with
  three changes of `tau_gui.cpp` (the clock, two stubs whose arguments
  were `int` for `SI`, a font which `widget.cpp` asks for: the link for
  WebAssembly had let them pass). `src/Tau/tau_native.cpp` is the
  transport: what the other side says comes on the standard input, a
  line for each message; what the core says goes to a pipe in frames
  (`VIEW`, `JSON`, `PANT` with the pixels, `PONG`). `tau_trial.cpp` is a
  window of SDL which starts the core, shows its view and sends it the
  keys, the pointer and the wheel; it links nothing of TeXmacs and has
  no menus (the descriptions arrive and are counted).
- **Measured** (`tau_trial --bench`, a view of 2000 × 1400 pixels, an
  Apple M-series laptop): the core paints 0.25 s after the program
  starts; from a key to its pixels in the other process 3.6 ms, from a
  step of the wheel (the whole view, 11 MB through the pipe) 4 ms, the
  pixels into the texture 0.6 ms. In the user manual as one book a key
  is 12 ms, 8.6 of typesetting, where the browser takes 18 ms for the
  bridges alone (the book is not in pages there: the two are not the
  same measure). The pipe is not what limits: shared memory for the
  pixels is not needed yet.
- **What a desktop Tau needs beyond this**: the interface. The page
  builds it in HTML from the descriptions (some fifty kinds of nodes);
  Vue's widgets (8000 lines) are made by Scheme through the widget
  interface of TeXmacs, with closures for commands, and would be made
  from the descriptions instead, with numbers. Its layer of windows and
  events (7000 lines) serves as it is. Or the page itself in a web view,
  which is days and keeps the interface which exists.

- **Vue for the interface** (chosen 2026-10-13; `src/Tau/tau_shell_*.cpp`,
  `misc/tau/shell`). The widgets of TeXmacs (`widget.hpp`), which Vue
  implements, are what `menu-widget.scm` made and what the serialiser of
  Tau describes instead: a description is made into widgets node by
  node (an entry is `menu_button` with a command which sends the number
  of its action, a submenu `pulldown_button` with a promise which asks
  the core for its contents and waits for them, an icon `xpm_widget` of
  the file the core found). So the program is TeXmacs built with Vue as
  usual and the switch `TAU_SHELL`, from the tree of Tau (`Plugins/Vue`
  is back in it, as in `maxs_texmacs`, with three places cut by the
  switch: the window of TeXmacs which is current, twice, and the TeX
  fonts), started at `tau_shell_main` in place of the server of
  TeXmacs: no buffer, no editor, and of Scheme the interpreter alone,
  for the values the widgets give their commands, with a dozen
  definitions for what Vue asks (`wheel-capture?` is true: the wheel
  goes to the core). A view of the core is a canvas of Vue
  (`tau_view_rep`, a `vue_simple_widget_rep`) which draws the pixels of
  the paints and sends the keys and the pointer as Vue gives them to
  an editor; its place is its size.
- Done so far: the window with the menu bar, the four icon bars, the
  footer, the title, and the view; menus open with their contents,
  shortcuts and greyed entries, entries act, typing, clicking and the
  wheel work. Then the rest of the vocabulary: what Scheme says comes in
  batches (`batch`); a dialog is a window of Vue made of its description
  (`plain_window_widget`, whose closing tells the core), with rows and
  columns, tabs, aligned rows, inputs, enums, choices and toggles, whose
  commands send their value under their number (`answer`, the value
  written as Scheme reads it); a part which comes again (`refresh`) is a
  place whose widgets are replaced (`tau_slot_rep`); the tools at the
  sides and under the view are parts like the bars, and a field in one
  takes the keyboard by its name (`send_keyboard_focus_on`, as TeXmacs
  does for the search); the menu of a view is a popup window at the
  pointer; a view in a dialog is another canvas, the paints go to each
  by its number; the clipboard of the system is set by `clipboard` and
  read for a paste (`paste`); a file which the core asks for is chosen
  in the dialog of the system (`chosen`). `TAU_SHELL_DEBUG` prints what
  the core says.
- Seen with the snapshots and the scripted events of Vue
  (`TEXMACS_VUE_SNAPSHOT`, `TEXMACS_VUE_SCRIPT`, docs/vue-testing.md):
  the preferences (tabs, enums; "Simplified menus" chosen there changes
  the menu bar), the menu of the view, the search tool (what is typed
  goes to its field and the matches are marked in the document). Not
  seen: the dialog of the files (it is the system's), views in dialogs.
- **The scroll bars** are those of the canvas of Vue: each paint says
  where the view is in its document and how large the document is, the
  canvas takes these as its extents and its position and draws the frame
  there; when a bar is dragged Vue moves the canvas, and the core is
  asked to scroll by the difference (`tau_view_rep::follow`). The wheel
  goes to the core.
- **The documents are tabs** in the bar just above the view (the place of
  the icons of the user, the fourth bar, which the core seldom uses): a
  click switches (`buffer switch`), the cross closes; one document, no
  tabs. **Closing the window** asks the core to quit
  (`safely-quit-TeXmacs`), which asks first when documents are not
  saved, in a dialog as any other.
- **Icons by their names**: the core gives the file it found for an
  icon, but Vue draws a file at its own size (a flag filled the window);
  by the name of the markup Vue finds it in the icon set and the theme
  and gives it the size of an icon.
- **The other windows of the core** (View → New window) are windows
  here too, each with its view and nothing else (`view_of_place`): the
  bars of the main window are those of the view which has the keyboard,
  as the core says them. A window which is closed gives its place up
  (`buffer close-window`), and the ones which the core has no more go.
- **What is dropped on a view** (Vue makes items of it): the images are
  inserted where they fell (`drop`, as in the page), the other files are
  opened, a text is pasted. **A tooltip** of the core is a view in a
  tooltip window of Vue.
- Seen since: the font selector whole (lists, enums, the sample which
  the core typesets in a view of the dialog; a family which is chosen is
  answered, the styles come again and the sample is typeset anew), a
  second window which takes what is typed, an image dropped on the view.
  `TAU_SHELL_EVAL` is a command of Scheme which the core runs once it
  draws, for such tests. (The script of Vue does not turn its loop while
  it waits: several short waits, not a long one, or what the core says
  meanwhile is handled late.)
- **By itself**: `tau_shell` finds the files of TeXmacs (`../TeXmacs`
  from where it is) and the core (`../build-tau-native/tau_core`, which
  its Makefile builds too) and keeps its settings in `~/.TauTeXmacs`,
  not in those of TeXmacs; `TEXMACS_PATH`, `TAU_CORE` and
  `TEXMACS_HOME_PATH` say otherwise. Started from the desktop (not from
  a terminal) both programs print to `system/tau.log` there.
- **When a side fails** (2026-10-14, after an audit of the split). The
  core says `HELO` with the version of the messages first, and the shell
  uses no core of another version (nor a stream which is not frames: a
  tag it does not know, a length over 1 GB). The shell tells the core
  through a thread of its own (a busy core never blocks the window, a
  line is never cut), and drops the paints of a view which wait before a
  whole one. A core whose shell goes saves the documents aside
  (`tau-rescue`: autosaves, and the documents without a name in
  `texts/rescued`, opened again at the next start) and ends; its pipe is not given to the programs it
  starts, so its end is seen even with a session running. A core which
  ends otherwise than by quitting is said in a box, with "Start again";
  closing the window of a core which has not answered for 3 s asks
  whether to wait or to end it. A menu of a busy core says so instead of
  waiting 3 s; a click on an entry of a menu which was described again
  meanwhile is said in the footer. The core says when a view is no
  longer shown, and drops the keys and the pointer which still come for
  it. The menu of a view opens where the pointer was pressed, a tooltip
  over the view which has the keyboard. Lines whose numbers are not
  numbers, or messages which the core does not know, are said on its
  standard error. Keys are escaped as the texts are. (The answers of
  the dialogs are still Scheme which the core reads: to be thought over.)
- **A second audit** (2026-10-14, four reviewers apart). A document no
  longer runs Scheme through `<use-module|…>`: its text is put into code
  only when it is a list of module names or the name of a plugin (with
  `?open=` a link could give such a document to the page). The core saves
  the documents aside on SIGTERM, SIGINT and SIGHUP too, and ends with 3;
  the shell starts it in a process group of its own, makes its
  environment before `fork`, asks a core which went wrong to end before
  killing it, takes only the last answer for a submenu, sends where a
  scroll bar was dragged (`bar`, absolute, never a wheel for graphics),
  gives the keyboard to the pane which has it (a new pane takes it), and
  checks the sizes and positions which the core gives. JSON numbers are
  decimals only. In the page: the keys of the commands by their letter on
  any layout, a "Copy" button when the clipboard is refused, touch which
  scrolls, `persist()`, no reload after a save which failed, "Forget
  everything" which waits for the other pages, a warning when a page is
  closed during a save, dialogs kept in the window, roles for the readers
  of the screen, and a limit to what a backup unpacks.
- **Answers as data, and tests of the desktop** (2026-10-14). The values
  of the inputs which the page or the shell sends are read as data by
  the core (strings, numbers, booleans, lists), never evaluated, and only
  for the number of an input. On the desktop a field which was typed in
  gives its value before a button acts ("Ok" had the old value).
  `make shell-check` (misc/tau/shell, `misc/tau/test/shell-test.mjs`)
  starts the shell for each test with a script of Vue and a command of
  Scheme, and checks: quitting, typing, a new pane which takes the
  keyboard, a dialog answered and validated, answers which are not data,
  a document which names Scheme in `<use-module|>`, the scroll bar, the
  core asked to end (its documents saved aside), a crash, cores of
  another version or which say no frames, and a core which does not
  answer when the window is closed. The page has tests of the same
  document by `?open=`, of the keys of the commands on a Russian layout,
  of touch, of a dialog in a short window, of a menu which changed.
- **What remained of the split** (2026-10-14). A submenu of the desktop
  no longer waits for the core in the layout of Vue: 80 ms at most (none
  when the core is known to be busy), then it opens with "…" in a slot,
  which its contents fill when they come. A refreshable which is in more
  than one place (a bar and an open menu) has all of its slots
  refreshed; a view which has two canvases for a while (a dialog shown
  again) is drawn on the last one, and the one before takes it again
  when it goes. A tool which comes with a field gives the keyboard to
  that field, not to the first field of its type. The shell's queue of
  frames is held under 256 MB (the core then waits), "Start again" gives
  the new program no descriptor of the old one, and the page paces the
  sizes of its canvases as it paces the wheel.
- **The core and the language, audited again** (2026-10-14). A focus
  which comes late for a view which is not shown no longer makes its
  editor the current one (what was typed went to a document off the
  screen): keys, text and paste make their own view current. A message
  whose handler throws is said and the core goes on; a signal breaks a
  write which waits for the shell; the messages come on a descriptor of
  the core alone (the standard input is `/dev/null`, which the programs
  it starts read). Documents without a name go to `texts/rescued` and
  open again at the next start. A file ticket which no question waits
  for is dropped; a place fits in one frame; returns are written `\r`
  (protocol 2). In the language: a menu item which fails is left out,
  not its bar; the fields which give each key are those of Vue (search,
  replace, spell, forms); the page uses the last answer for a submenu
  asked twice and shows the fields of a bar; return validates a dialog
  which asks for values on the desktop too; `tau-invoke` runs actions
  only.
- **The desktop is not a browser.** The core took itself for one (the
  shell gives it `TEXMACS_WEB_PLATFORM` for the shortcuts of the system):
  the menu had "Files in this browser", the files were asked for in
  `/home/tau`. The shell now also says `TAU_DESKTOP`, `in-browser?` is
  false with it and `in-desktop?` true: the files are those of the
  computer, from the home directory of the user, and a paste from a menu
  still asks the shell for the clipboard.
- Escape closes the menu of a view; full screen and the PDF of Print and
  Preview (opened by the program of the system) are handled.
- Seen since: the close cross of a tab with a document which is not
  saved (the question of the core, and "yes" closes it), Escape on the
  menu of a view. Not seen: the dialog of the files (it is the system's;
  the request comes with the right folder), a tooltip.

- **The machine.** The shell is built for the system it runs on (its
  `config.h` defines `OS_MACOS` on a Mac): Vue then leaves the glide
  after a swipe to the system (it added its own on top: the wheel
  changed speed and did not stop under the fingers), lets option compose
  characters, zooms with command. It tells the core the platform
  (`TEXMACS_WEB_PLATFORM`, which `default_look_and_feel` now reads on
  every build): the shortcuts are those of the system, ⌘Z and not C-z.
  The font of the interface is the one of the system on a Mac (Lucida
  Grande, by its file), which has the signs of the keys; a text of the
  interface which is not ASCII is written by its number (`<#2318>`),
  since `utf8_to_cork` gives names which the fonts of the interface
  show letter by letter. The plugin of TeXmacs for the Mac is not in the
  tree: its three uses (the beep, two calls of the sockets) are cut by
  `TAU_SHELL`.
- **Paced**: the wheel and the moves of the pointer, one with the core
  at a time (a ping answers), and the place which a dragged scroll bar
  asks for: the canvas stays where the frame is, and follows with the
  paint which answers (moved at once it showed white where the document
  had not come). **Palettes**: a color is a patch, a symbol is typeset
  with the smart fonts (`set_new_fonts`). **Input methods**: the cursor
  comes with each paint and is told to Vue, the candidates open there.
- **The merge of `upsilon_texmacs`** (2026-11-07, 1845 commits: tree-sitter,
  the language servers, shared files, MCP, code blocks, the fixes of
  `wip_fixes`). Tau keeps what it cut (the GUI plugins, Metafont,
  Ghostscript, PDF Hummus, the TeX fonts) and its places: upsilon's fixes
  of windows are taken where they mean something for a place (the zoom
  capped in long documents, the bars around the presentation mode, the
  close of an embedded editor which keeps the name of its buffer, #775, a
  deleted view replaced at its place, a buffer closed with its last place),
  the url of a window (`window->file`) is left out. Tree-sitter is in the
  core (`USE_TREE_SITTER`, as in the browser of upsilon); the language
  servers are not (programs which TeXmacs starts). Upsilon's test suites
  showed what a worker's stack does not take: a step of the history of a
  Replace All of thousands of hits and the list of their observers were as
  deep as they were long (now loops, and a balanced list); the guard of the
  recursion of macros counts with the engine's stack; a PDF which cannot be
  written ended the core (an error now). The node core for the tests has
  4 GB of memory (the suites, all in one process, took more than 2).
  The suites run without `-headless` (a headless TeXmacs skips
  apply-changes, which the checks of the cursor, the mouse and the
  presentation mode need). Eleven suites of upsilon, or new checks in
  them, do not pass in Tau: they are in `misc/tau/test/suites-expected.txt`
  with their causes (no processes, no TeX fonts, no alternative windows...);
  math-edit's is still to be understood. SI is of 64 bits in WebAssembly
  too (`basic.hpp`), although its pointers are of 32: a document taller
  than 2^31 units (about 1300 pages of A4) wrapped around; it costs about
  10% more memory for a long document.

### The interactive status bar (2026-11-08)

The interactive footer of upsilon (`docs/vue-interactive-footer.md`) is in
the page too: with View › Interactive status bar (the preference
`interactive footer`, offered when `(gui-version)` is `"tau"`, so in the
page and on the desktop) the footer shows on the left the Document menu
and the properties at the cursor as menus, on the right the tags around
the cursor, from the outermost to the innermost (in bold), each a menu
(Select, then its Focus menu, run in that tag without moving the cursor),
the outer tags which do not fit folded into a `…` menu, then the
character before the cursor. Messages stay text.

- **The core** describes the two menus as the parts `footer-env` and
  `footer-path` and says `footer-menus {on}` after the texts of the
  footer, for the page as for the desktop (it did so only with
  `TAU_DESKTOP`): `tau_footer_menus` in `tau_gui.cpp`. A part is described
  again when its expansion changed or when `(footer-menu-key)` did (the
  buffer and the paths of the tags: the menu of a tag holds its tree, and
  two theorems at different places have the same expansion: the menu of
  the tag of before would have stayed).
- **The serialiser** keeps what `menu-widget.scm` does for these menus: a
  promise may set a wrapper of the commands of its items
  (`menu-wrap-commands`, read with `menu-commands-wrapper`), which the
  entries and the submenus inside it keep (`serial-wrapped`,
  `serial-with-wrapper`): the commands of the menu of a tag run in the
  tag (`footer-run-in`). It had been dropped, and "Lemma" from inside a
  strong acted on the innermost tag of its kind from the cursor. A node
  in bold says `bold` (entries, submenus, texts).
- **The page** (`chrome.mjs`, `index.html`) draws the two parts in
  `#tau-footer-env` and `#tau-footer-path` in place of the texts while
  `footer-menus` is on (`body.tau-footer-menus`). The menus open upwards,
  above the footer, kept in the window (`place`, `"up"`); the pull-downs
  have a small chevron; a colour is a patch; the properties scroll with
  the chevrons of the bars when they do not fit, the path is clipped on
  its left (it is right-aligned in a box which hides what overflows).
  The room of the path is told to the core in characters of 7 pixels
  (`footer-budget`, `tau_footer_budget`, which calls `footer-set-budget`
  and describes the path again), each time the box of the path changes
  size (a `ResizeObserver`) and when the menus come back. A right click
  on a tag asks for the contents of its menu, runs its first entry
  (Select) and asks for the menu of the view (`context`,
  `tau_context_menu`, which was only for the desktop).
- Tests (`browser-test.mjs`): the menus come with the preference; the
  menu of a theorem, from inside a strong, opens upwards in the window,
  makes the theorem a lemma, and a letter then lands in the strong; a
  message is text, the menus come back; the Document menu opens above the
  footer; a right click on a tag selects it and opens the menu of the
  view; in a narrow window the outer tags fold into `…`, the innermost
  one and the character stay in view. The page keeps nothing in the tests
  (`?nohome`): the preference does not stay.
- Not done: the budget is the
  estimate of upsilon (measuring the names would be exact); the desktop
  shell does not draw the bold of the innermost tag (Vue's widgets of a
  description have no bold yet), and still sets the budget by a command
  of Scheme, after which the path is described again only at the next
  change of the footer.

### Where the code lives (2026-12-02)

What Tau decides is Scheme's; the C++ does what has to be fast (drawing,
keys, pointer, scroll, the turn) and is cut into files with one job each.

**Scheme** (`TeXmacs/progs/kernel/gui/`):

- `tau-json.scm`: the only writer of JSON (`json-write`).
- `menu-serial.scm`: the parts of the interface as nodes, the numbers of
  the actions and the contents, the dialogs, the outbox (`tau-post`).
- `tau-turn.scm`: what the core decides for the page: the bars which are
  shown and the full screen, the parts (`tau-chrome`, `tau-popup`), the
  footer and its menus, the state of the buffers and of the places
  (`tau-state`, said when it changed), what is pasted and dropped, and
  the messages of the page which are not input (`tau-call`: `invoke`,
  `answer`, `close`, `context`, `fullscreen-left`, `footer-budget`,
  `chosen`, `buffer`), each with the types of its arguments: what does
  not have them is dropped. `tau-turn-end` is called at the end of each
  turn and gives what is said to the page.

**C++** (`src/Tau/`, `tau_core.hpp` lists them):

| File | What |
|---|---|
| `tau_loop.cpp` | the turn: the sizes, the editors, the drawing, `tau-turn-end`; the services of `gui.hpp` which run the loop |
| `tau_input.cpp` | `place`, `scroll`, `bar`, `focus`, `key`, `text`, `mouse`, `paste`, `drop` |
| `tau_call.cpp` | `tau_call (name, args)`: the arguments read as data (never evaluated) and given to `tau-call`; `expand`; Scheme for the tests and for the JavaScript of the worker |
| `tau_hooks.cpp` | what the windows and the editor of the core say (`tm_frame.cpp`, `new_view.cpp`, `edit_mouse.cpp`), given to Scheme |
| `tau_clipboard.cpp` | the selections |
| `tau_stubs.cpp` | the widgets, which are nothing, and the rest of `gui.hpp` |
| `tau_glue.cpp` | the primitives of Scheme which only Tau has: `tau-view-number`, `tau-picture-size`, `tau-default-with-simplify` |
| `tau_widget.cpp` | a view: its place, its pixels |
| `tau_host.hpp` | the host which runs the core: `tau_host_web.cpp` in a worker (and under node), `tau_native.cpp` in a process of the machine. One is linked: the rest has no `#ifdef __EMSCRIPTEN__` |

The worker of the page (`tau-worker.js`) and the native core
(`dispatch_now`) keep a case of their own only for the input; the other
messages go to `tau_call`. The messages of the page and of the shell are
unchanged.

Tests: the suite `tau-serial` (`TeXmacs/progs/check/tau-serial-test.scm`,
in `check-master`: what Scheme writes for the page) and
`misc/tau/test/native-test.mjs` (`make native-check` in
`misc/tau/native/Makefile`: the native core without the shell and without
a display, driven by the messages of the shell).

**The desktop shell** (`src/Tau/tau_shell.hpp` lists its files) has
the kernel of Scheme of TeXmacs (`init-s7-kernel.scm`, without the
editor) and makes its interface there, in `TeXmacs/progs/tau-shell/`:

- `shell-menus.scm`: a description of the core (the same JSON as for the
  page) made into the widgets of TeXmacs (`widget-hmenu`,
  `widget-menu-button`, `widget-input`...), with closures which say the
  numbers of the actions and the answers to the core; a submenu asks for
  its contents when it opens and waits for them a little.
- `shell-chrome.scm`: the parts of the window (with the logo of Tau before
  the menus), the tools which take the keyboard, the parts which are sent
  again, the dialogs, the menu of a view, the tooltips, the files.
- `shell-panes.scm`: the places of the core as panes side by side, the
  pane which has the keyboard, the documents as tabs.
- `shell-messages.scm`: what each message of the core does
  (`shell-message`, which the C++ calls with the JSON as data).
- `shell-stubs.scm`: what Vue asks of the editor, which is in the core.

| File | What |
|---|---|
| `tau_link.cpp` | the core as a process: its pipes, the threads which read and write them, the frames, the contents of a submenu waited for, the end and the start again. Nothing of TeXmacs: the system, SDL and the standard library |
| `tau_shell_view.cpp` | a view of the core: a canvas of Vue which shows its pixels or replays its commands on the GPU, and sends the keys, the pointer, the wheel and the scroll bars, one request with the core at a time |
| `tau_shell_glue.cpp` | the primitives of the Scheme of the shell (`shell-say`, `shell-expand`, `shell-view-new`, `shell-slot`, `shell-frame-set`, `shell-window`...), and the JSON of the core as data of Scheme (`json_to_tree`) |
| `tau_shell_main.cpp` | the window, the turn of the loop of Vue, the frames given to the views and to Scheme, a core which is busy, the quit |

The views stay in C++ (they are what is fast), as do the process, a busy
core (pings, the footer which says "Working") and the end. In lines:
`tau_shell.cpp` had 2668; the C++ of the shell has 2557 in six files
(`tau_shell_glue.cpp`, 733, is mostly the checks of the arguments of its
primitives), and its Scheme 914. `shell-test.mjs` (`make shell-check` in
`misc/tau/shell/Makefile`) opens windows: under the dummy video driver of
SDL the scripted events do not reach them.

The trial program (`misc/tau/native/tau_trial.cpp`) keeps its own reader
of the frames: it links nothing of TeXmacs and measures the transport, and
the queue of `tau_link.cpp` (paints dropped when a whole one follows,
frames put aside while a submenu is waited for) would change what it
measures.

### The layers (2026-12-03)

Tau diverges from TeXmacs to try another organisation. The C++ is
being put in layers, from the bottom; a file may include the headers of
its own layer or of a lower one (`misc/tau/layers.txt`):

| Layer | What |
|---|---|
| L0 base | the kernel, the system, the data structures (trees, strings, the DRD, the history, the observers, the parsers) |
| L1 graphics | fonts, renderer, pictures, colours, FreeType and MuPDF |
| L2 document engine | the typesetter and the styles of the documents (`Typeset/`, `Data/Document/`) |
| L3 editor | `Edit/`, with its part of the buffer |
| L4 application | Scheme, the converters, the buffers, views and windows (`Texmacs/`), the widgets; the interface itself is in Scheme |
| L5 hosts | the core of Tau (`src/Tau`), the shell, Vue |

**The check.** `misc/tau/check-layers.py` (`make layers-check`, part of
`make check`) follows the includes of the three builds, with their `#if`
evaluated, and the functions declared by hand in the lower layers which
only a higher one defines. What is still wrong is listed in
`misc/tau/layers-allow.txt`, which only shrinks: the check fails on what
is new and on what was fixed and is still listed.

**The services.** The layers below the application do not know the
interpreter. What they ask of it (a function by its name, now or later, a
script of a document, its module, whether a call is secure, the
preferences) goes through `Kernel/Abstractions/services.hpp`, whose values
are blackboxes (tree, string, url, path, modification, int, double,
bool, symbol, list). A function of Scheme given to a lower layer (the
callback of an asynchronous command, of a request on the web) is a
blackbox too, which that layer keeps and calls back (`apply_service`; in
the glue, the type `service_callback`). Scheme implements it
(`Scheme/Scheme/scheme_services.cpp`), registered by `initialize_scheme`;
without it a service does nothing and says so once, and a preference is
that of the file.

**Below the application (stage C).** The formats which the lower layers
read and write (TeXmacs, Scheme, verbatim, the XML parser, JSON, and the
format of a file by its suffix) are in `Data/Format/data_format.hpp`
(L0); `Data/Convert/convert.hpp` includes it and keeps the conversions of
the application (LaTeX, HTML, BibTeX, the AI). The kernel, the data, the
languages, the files and the links ask the application only through the
services; what a lower layer needs of a higher one in C++ is given to it
when that one starts: the default background of the typesetter
(`set_default_paper_color`), the request links of the pipes
(`set_request_links`). Some files are in the layer of what they use rather
than of their folder (`layers.txt`): the tree cache, `make_file` and the
zip archives in L1 (pictures, MuPDF), the spell checkers in L0. L0, L1 and
L2 have no violation left.

**The proof (stage D).** The checker sees the includes, not what the
linker needs. `misc/tau/native/Makefile` makes the libraries
`libtau_l0.a`, `libtau_l1.a` and `libtau_l2.a` from the files of each layer
(`check-layers.py --sources N`), and links `proof_typeset`
(`misc/tau/native/proof_typeset.cpp`) with them alone: it loads a
document, makes its environment from its style, typesets it and prints its
pages to a PDF, with no service registered and no Scheme (`make
proof-check`, part of `native-check`, also fails if a symbol of S7 is
linked). What the link found still above the layers was moved down:
- the cache of the included documents (`Data/Document/new_inclusion.cpp`),
  which reads files of TeXmacs by itself; the application gives it its
  importer of all the formats (`set_inclusion_import`, from
  `init_texmacs`);
- the report of an error (`get_crash_report` in `basic.cpp`: the message
  and the stack; the application adds the system and the editor,
  `set_crash_report`);
- the temporary folder (`url_temp_dir`, `file.cpp`), `use_which` and
  `use_locate` (`url.cpp`), `texmacs_started` (`basic.cpp`),
  `tm_style_sheet` (`renderer.cpp`), the Cork table of the unaccented
  letters (`universal.cpp`);
- the default `apply` of a command with arguments (`command.cpp`): it takes
  `const object&`, so that the kernel has the vtable of the commands with
  the object only declared.

A host gives the platform services of `gui.hpp` (the proof: `check_event`)
and the choices of the application at its start (the proof turns on the
fonts of the database, `set_new_fonts`, as Scheme does). What Scheme
gives as data is missing in the proof, and shows on its pages: the grammar
of the formulas (`lazy-language-force-impl`: no spacing of the operators,
the brackets not matched) and the profiles of the math fonts (the letters
from the text italic). The macros which run scripts print "no scripts".

**The buffer of the editor (stage E).** The editor reads a buffer through
`Edit/editor_buffer.hpp` (L3): its file (`new_buffer`, moved there from
`Texmacs/Data/new_buffer.hpp`), its data, its project, its place in
`the_et`, and the editors of its views (`editors ()`, a virtual). The
buffer of the application, `tm_buffer_rep`, derives from it and adds its
views, its links and its notifier: nothing moved, one object per buffer as
before. `Edit/` no longer includes `tm_buffer.hpp` nor `tm_window.hpp`;
it still includes `server.hpp` (through `editor.hpp`), which goes at stage
F with `SERVER`.

**The host of the editor (stage F).** What the editor asks of the
application is `Edit/editor_host.hpp` (L3), one object which the
application sets at its start (`init_editor_host`, in
`Texmacs/Server/tm_editor_host.cpp`): the current editor and that of a
buffer without a window, the keyboard tables (a hot path, kept in C++),
the menus, bars and footers of the window of an editor, its scrolling and
extents, the scroll bars, header and footer of the current window, and
the default zoom. A call for the window of an editor is made with its view
as the current one, as the macro `SERVER` did. Without an application the
default host does nothing. `Edit/` no longer includes `server.hpp`, nor
calls `get_server`, `get_current_editor` or `buffer_to_windows`; it now
includes `scheme.hpp` itself (the calls to Scheme of the editor, stage J).

**The editor is no widget (stage G).** The editor is the client of a
drawing area (`Edit/canvas.hpp`, L3): `canvas_client_rep` has the
`handle_` methods which a GUI calls, and `canvas_host_rep` what the client
asks of its area (invalidate, keyboard focus, mouse grab and pointer, the
cursor of the input methods, the sizes and positions of the canvas and of
its window, whether it is shown). A GUI makes the area from its simple
widget: `canvas_widget_rep<W>` (`Graphics/Gui/canvas_widget.hpp`, L4)
passes the `handle_` calls to the client and answers it with the widget
messages which the editor used to send to itself, so the widgets of Tau and
of Vue did not change; each provides `canvas_widget (client)`. The widget
holds a reference to its client; each forgets the other when the widget
goes. A view keeps its editor and its area (`tm_view_rep::cv`), which is
what goes into a window. The box widget of the dialogs (`tm_button.cpp`)
is a client too. The context menu of an editor is shown by its host
(`popup_menu`: in Tau the page shows it). `Edit/` no longer includes the
widgets of Tau or Vue, nor `widget.hpp`, `message.hpp` or `window.hpp`.

**The text of the footer in Scheme (stage H1).** The editor gathers what
the footer shows and Scheme says it (`kernel/texmacs/tm-footer.scm`). For
the left side the context is the environment at the cursor: each variable
with its value and its initial value, the size, the main font family, and
the state of the connection in a session. `footer-left-text` keeps the
text of the last context and runs `footer-hook` each time, as before. For
the right side it is the nodes around the cursor as far as the focus (the
label, the name in the DRD, the place of the cursor, the node itself) and
the node of the cursor, or the character before it with the name of its
emoji. `footer-right-text` composes it each time. The words are those of
the C++ they replace: the footers at every position of the cursor in
seven documents (the samples of `tests/documents` and one with most of the
primitives) are the same before and after. In the native core the new
part costs about 35 µs per update of the footer; `footer-hook`, which ran
before as well, costs about 220 µs.

**The messages of the keyboard in Scheme (stage H2).** When a shortcut of
several keys is typed, the editor rewrites the keys with the keyboard
tables (a hot path, in C++) and Scheme says it
(`keyboard-shortcut-message`): whether a message is shown, the name of a
symbol which it inserts, and for how long. The footers of a LaTeX command
and of a hybrid one (an argument, a primitive, a macro or a value) are
composed by `command-footer-text`; the editor still finds what the
command is. The messages and footers after hybrid and LaTeX commands and
after shortcuts in text and in math are the same before and after.

**The bars in Scheme (stage H3).** Which part of the interface is
described to the page, and when, is decided in Scheme
(`tau-describe-part` in `kernel/gui/tau-turn.scm`): a part again when its
expanded menu changed, all of them when another place takes the bars. The
frame (`tm_frame.cpp`) asks it, with the DRD of the current view, and asks
Scheme directly whether a bar is shown, to show or hide it, for the footer
and for full screen; the hooks of `tau_hooks.cpp` which only passed these
on, and their stubs in the shell (which has no frame), are gone. An error
in the expansion of a menu is caught there as the calls from C++ catch it
(s7's own `catch`, as in `s7_tm.cpp`): it is said, and the part is
described again, as before. The messages to the page (which parts are
described and shown, after loading documents, going into math and tables,
switching documents and showing or hiding bars) are the same before and
after.

**The names in Scheme (stage H4).** The registry of the buffers
(`new_buffer.cpp`) keeps the buffers; which name a new buffer gets
(`new-buffer-name`, the first free `no_name_N.tm`) and which title a
buffer shows (`buffer-propose-title`: "No name [N]", the name of its file,
the title given by its file system for `tmfs`, with " (2)", " (3)"... when
another buffer has it) are said by `kernel/texmacs/tm-names.scm`. A window
of the core is a place, a number, and has no name to choose. The dialogs
of the old interface (a window of fields, which the core never opens: the
files are chosen and the questions asked in the page) are gone from
`tm_dialogue.cpp`, with `dialogue-end`. The names and titles of new,
closed, loaded, renamed and reloaded buffers, two of them on files of the
same name, are the same before and after.

**The layers enforced (stage I).** The native build compiles each file of
L0 to L3 from a tree of its own (`layers/N` in the build folder, made by
`check-layers.py --trees` at each `make`, in about 0.1 s): links to the
files of its layer and of the lower ones, and to the headers which
`layers-allow.txt` still lets that layer include. A file which includes a
header of a higher layer does not compile, also when that header is in its
own folder (`widget.hpp` beside `gui.hpp`, the application's links in
`System/Link`); the checker still sees the `#if` of the other builds and
the functions declared by hand. Before it, the editor gave up what was the
application's: the bibliographies (BibTeX, the styles of TeXmacs and of
CSL, the database, `.bbl` files) are made by
`Texmacs/Data/new_bibliography.cpp`, which the editor asks through its
host (`compile_bibliography`), as it asks it to tell the boxes shown
outside the editors (`broadcast`). What remains in `layers-allow.txt` is
the editor's use of `scheme.hpp` (five files), which itself includes only
L0 headers (stage J, optional, would move those calls to the services).

**The registry in Scheme (stage K).** The registry of the buffers and their
views (`Texmacs/Data`) keeps the objects (the buffers, the views with their
editors) and finds them from their names, in C++, as fast as the editor
needs; what is kept about them and the rules are in
`kernel/texmacs/tm-registry.scm`. K1: the places (their numbers, the list
of the panes, the zoom factor of each, the properties of a place) and the
history of the views, with the choice of the most recent view of a kind
(`view-recent*`). The view shown at a place is found from the views of the
buffers, in C++. A probe which records the buffers, their views and their
places, the current view, the places and their zoom and the history of the
views, after new buffers, loads, new and cloned places, switches, a buffer
closed at two places, a place killed, a rename, a project, a view deleted,
a buffer opened at a new place and a place killed with its buffer, gives
the same before and after.

K2: the rules about the views and the places. Which view of a buffer a
place shows (`view-passive`, `view-recent`), what a place shows when its
view goes and which view is current after it (`view-delete`), showing a
buffer or a view at a place (`switch-to-buffer`, with the zoom of the place,
`place-set-view`, `place-set-buffer`), the focus (`place-focus`,
`buffer-focus`, `buffer-focus*`), new and cloned places, the buffer killed
(`buffer-kill`: the places which showed it show another buffer) and the
places killed. The C++ keeps the primitives which do what is decided
(`cpp-view-attach`, `cpp-view-detach`, `cpp-view-delete`,
`cpp-view-set-current`, `cpp-view-take-focus`...), making a view with its
editor and the init files of the buffers (`view-new`), and the C++ callers
(`get_passive_view`, `delete_view`, `kill_buffer`...) ask Scheme. The same
probe gives the same before and after.

K3: the life of the buffers and the fields of the dialogs. What goes with a
buffer (`buffer-remove`: its views, the programs which follow it, the end
of TeXmacs with the last buffer when it serves no other) and the sequence
of a rename (`buffer-rename`: the buffer of the new name goes, then the
title) are rules in Scheme; the C++ takes a buffer away
(`cpp-buffer-forget`) and renames it, its views keeping their numbers
(`cpp-buffer-set-name`). The buffers edited in the fields of dialogs
(`texmacs-input`) are counted in Scheme (`buffer-embedded?`), which chooses
the view a field made again takes over (`embedded-view`) and what is done
when the dialog goes (`embedded-close`: the keyboard back to the place
which opened it, the buffer closed); the C++ keeps the widget and the
history of the field. The projects stay in C++: they are data of the
buffer (`buf->prj`), which the typesetter reads, with no rule to move.

The view of a field of a dialog (`texmacs-input`) is closed when its
widget goes, which Scheme keeps: the collector of S7 may let it go in the
middle of a collection, where nothing may call Scheme, and closing the
view now asks Scheme for its place. What a widget leaves to be done is
therefore queued (`tau_run_deferred_quits`, `Tau/tau_stubs.cpp`) and done
at the next safe point: at each turn, and in `delete-deferred-widgets`,
which the suites call after each group. (Before, the closing could already
call Scheme, to say that the buffer was closed.)

The calls from C++ which K1 adds made a fault of the bridge to S7 show:
the list of the arguments of a call from C++ was built while the
collector could run, and a collection at that moment freed its cells
while they were in use (`TeXmacs_call_scm`, `s7_tm.cpp`). The heap was
then damaged and the suites stopped at random places, out of the 4 GB of
WebAssembly or with the marking of the collector overflowing the stack:
4 runs of 4 with K1, about 1 in 5 before. The list is now built with the
collector paused (`tmscm_builder`); 3 runs of 3 pass. Upsilon has the same
bridge and the same fix.

**More of the interface in Scheme (stage M).** What `Texmacs/` still
decided about the interface goes to Scheme. M1: how a shortcut is shown
(`kbd-system-rewrite`, `kernel/gui/kbd-render.scm`, was in
`tm_config.cpp`): the keys as the system writes them (the signs of the
Mac, the names to translate, or as typed), upper case unless the
shortcuts are case sensitive, Alt and a character as escape on a Mac, each
key in a `render-key` with the fonts of the Mac or of the browser.
Memoised on the shortcut and what it depends on; it now follows a change
of the look and feel, which the table of the C++, made at the first call,
did not. The C++ asks it through the server (`kbd_system_rewrite`), and
Scheme asks `use-macos-keys?`, `use-macos-fonts?` and `os-browser?`.
Finding the binding of a key stays in C++ (each key press). A probe of
690 shortcuts, for the look of the Mac, of Windows and of GNOME, with the
case sensitivity off and on, gives the same before and after.

M2: the start of a session (`session-start`, `kernel/texmacs/tm-session.scm`,
was written as Scheme code in strings by `texmacs.cpp`). The C++ gives the
command line as data: the files (an existing file with an odd name, #905,
by its literal name), the code of `-x`, the conversions and the websites
of `-c`, `-W` and `-U`, `--mcp`, in their order; the manual or the suites
asked for; whether TeXmacs was just installed or upgraded; whether to quit
at the end. Scheme decides the rest: the first file in the first place and
the others in new places, the first window, the welcome page or the recent
changes (none before quitting, none in Tau when arguments are given), the
focus on the canvas, the order of all of it. The code of `-x` is still the
user's: Scheme writes the command line as one body (`session-code`),
which the C++ queues and evaluates as before, so that a definition of a
`-x` is seen by the next and an error stops the rest. A probe of 13
command lines (none, one or two files, odd names, code between files, an
error, `-q`, `-c`, a missing file, an upgrade, a first install) gives the
same calls, in the same order, and the same buffers and places, before
and after.

M3: the policies of the window (`tm_frame.cpp`). The bounds of the zoom
(0.04 to 25, a whole number of 320ths in its inverse, and at most 2^30
over the farthest extent of the view) are `place-zoom-bounded`
(`kernel/texmacs/tm-registry.scm`), given the extents, which the C++
measures; the default zoom takes the same bounds. Presentation mode hides
the header and the footer and gives them back as they were when it is
left (`tau-full-screen`, `kernel/gui/tau-turn.scm`); the C++ keeps only
the two flags of the modes, which the typesetter asks. The bars and the
full screen are of the page, which has one set of them for all the
places, so what was shown is kept once, for the page. A probe of 16
zooms out of bounds and 15 states of the bars, in and out of both modes
in every order, gives the same before and after.

M4: the documents of the fields and of the boxes of dialogs
(`kernel/texmacs/tm-fields.scm`). The document around the content of a
field (`texmacs-input`) or a box (`texmacs-output`): the margins of the
page on the screen, the variables of a `with` around the content, the
dpi, the zoom, `no-zoom` and the project (`embedded-document`); the zoom
of the place of a field (`embedded-document-zoom`); the background of a
box, the color of the fields of the page when the document is white and
its body sets none (`output-box-background`). The C++ makes the editor
and typesets the box. A probe of 7 contents gives the same documents and
zooms before and after.

M5: the bibliographies and the end of a session. What makes the
bibliography of a document is `compile-bibliography`
(`kernel/texmacs/tm-bibliography.scm`, was `Texmacs/Data/new_bibliography.cpp`):
the .bib file found (as named, next to the document, or in a folder
above it) or else the .bbl file, the style of a BibTeX style when BibTeX
is not installed, the entries of `*`, the styles of TeXmacs, of CSL, the
database or BibTeX itself, the dashes of the entries; the C++ runs BibTeX
and reads its .bbl (`bibtex-run`, `bibtex-load-bbl`, and
`bib-select-entries` for the entries of the .bib file, which are glue).
A probe of 14 bibliographies (a missing file, a .bbl, the styles of
BibTeX, of TeXmacs and of CSL, `*`, unknown keys, relative names, a .bst
next to the document) gives the same before and after. Whether to quit
at the end of the start of a session is decided by `session-start` too:
when `-q` asks it, and in headless mode unless `-X` asks to stay, a
server runs, MCP is served or the manual or a suite is made; the C++
gives the options. The rest of the command line stays in C++: it is read
before Scheme starts (the debugging, the files of initialisation, the
font, the geometry).

The stages, each tested by the suites, the browser check, the native core
and the shell:
- A: the check and its baseline.
- B: the services; the typesetter and the graphics without Scheme.
- C: the base clean (`convert.hpp` split, the kernel and the data off the
  interpreter, files moved where they belong).
- D: the lower layers linked into a program without Scheme.
- E, F, G: the editor's buffer (`editor_buffer`), its window
  (`editor_host`, no more `SERVER`), the editor not a widget
  (`docs/editor-frontend-separation.md`).
- H: what the interface decides into Scheme (the footer, the messages of
  the shortcuts, the bars, the names of the buffers).
- I: the layers enforced by the native build; the bibliographies out of
  the editor.
- K: the registry of the buffers, views and places: the objects in C++,
  what is kept about them and the rules in Scheme (K1: the places and the
  history of the views; K2: the rules about views and places; K3: the
  life of the buffers and the fields of the dialogs).
- M: more of the interface in Scheme (M1: how the shortcuts are shown;
  M2: the start of a session; M3: the zoom and presentation mode; M4: the
  documents of the fields and boxes of dialogs; M5: the bibliographies,
  and when a session quits).

### The windows of Scheme, Chrome, dark colours (2026-12-08)

- **The windows of Scheme.** A window made by `alt-window-handle` and
  `alt-window-create-...` of a menu (the font inspector, the documentation
  window) was kept by nothing and shown by nobody: the page now shows it
  as a dialog. While such a window is built, `make-menu-widget` only
  remembers the menu (`window-menu-only?`, `tm-registry.scm`), which the
  page describes when the window is made, so that its fields are made
  once; the user closing the dialog runs the command of the window. A
  window which hides itself ends: the page keeps nothing of a dialog which
  it does not show, and the documentation window makes itself again. The
  windows and their openings, and the fields made in each, are kept by
  the registry: deleting a window or a failed build ends its fields at
  once, as in the other ports (the suites `editing` and `read-only`).
- **Chrome.** The tests of the page pass in Chrome too (`--browser` with
  the program of Chrome; the `BROWSER=` of make does not take a path with
  spaces). Chrome sometimes makes the document of a tab opened by
  `window.open` again, and what the page wrote into it was lost: a picture
  of the files panel is now a small page of its own (a blob), to which the
  tab goes. A test in Chrome alone types with an input method and a dead
  key as the browser makes them (the protocol of its DevTools:
  `Input.imeSetComposition`, `Input.insertText`, `Input.dispatchKeyEvent`):
  the word comes once, its preview goes, the dead key sends no key.
- **Dark colours.** The page follows the colours of the system
  (`prefers-color-scheme`), or `?theme=dark` or `?theme=light`: the
  colours are the variables of `index.html`, and the icons, made for light
  bars, are inverted with their hues kept. The document keeps its own
  colours, and so does what is drawn over it (the scroll bars, the
  tooltips).
  Around the pages the views follow the page (2026-12-11): the core is
  told whether the page is dark (`theme`, when it starts and when the
  system changes its colours) and `tau_theme` sets `tm_background`, the
  colour around the pages, to that of the Vue port, (30, 30, 32) in the
  dark, the grey of TeXmacs in the light, and draws the views again. The
  pages themselves keep their colours. Test "the colour around the pages
  follows the theme".
- **The documentation of the Scheme functions** read `symbol-property`,
  which S7 has not: `prologue.scm` gives it (and `set-symbol-property!`,
  `source-property`) where the Scheme lacks it.
- **The sessions of the plugins** in the tests of the page: JavaScript
  (with `TeXmacs.scheme` from it), Asymptote and TikZ, whose programs are
  next to the page (Python and R load theirs from the network: not in
  the tests).
- **The clipboard.** What is copied goes to the clipboard of the browser
  as text and as HTML (the export of TeXmacs), and the HTML carries the
  snippet of TeXmacs (`data-texmacs-snippet`, `%XX` for what HTML would
  change): pasted in a page of Tau, this one or another, it is the
  document as it was; other programs read the HTML or the text
  (`tau-clipboard-post`, `tau-paste-convert`, `tau-turn.scm`).
- **Ink and colours in dialogs.** `ink` (the handwriting tool) is a canvas
  of the page: after each stroke its command gets all of them, as points
  in pixels with y going up, and a right click erases the strokes near
  the pointer, as in the Vue port; `color-input` is the picker of the
  browser and the colours proposed. `tree-view` is still not shown:
  nothing of TeXmacs uses it.
- **A message while a dialog is open.** The footer is updated with the
  menus, which wait for the editor to be idle with the keyboard; in
  Chrome a dialog takes the keyboard from the view, and a message given
  then (`set-message`) never reached the footer of the page, which stays
  in view. An editor without the keyboard now shows a message at once
  (`edit_footer.cpp`).
- **Tooltips other than titles** (2026-12-09). The menus of TeXmacs only
  have balloons which are texts (`(balloon label "text")`: the grammar of
  `menu-widget.scm` says `:translatable?`), a title in the page. The one
  balloon of the core which is not a text is that of a symbol of a
  palette: its markup, drawn, and its keyboard equivalent after it. A
  symbol of the page says it as a `tip`: the nodes of a small widget (the
  picture of the symbol, which the core makes as for the button, and a
  text for the shortcut), next to its `help`, which stays the text. The
  page shows the nodes of a `tip` (any node may carry one: `renderItems`)
  in a `tau-balloon`, in the place of a title (under the item, over it at
  the bottom of the page) after the pointer rests for 0.4 s, and takes
  it away when the pointer leaves or clicks; an item with a `tip` has no
  title. A finger has none (it has no hover). Test: `menus` of
  `tau-serial-test.scm` (the help of a symbol, no tip where the page has
  no pictures) and the browser test "the balloon of a symbol is its
  picture".
- **The pointer of a view which only shows a document** (2026-12-10). A
  `texmacs-output` of a dialog or a tool is a box of the core
  (`box_widget`), which the other ports give the pointer: what is under it
  is entered and left (the hover of a button) and clicked, as the buttons
  of the `new-gui` style (`relay` to `gui-on-select`), with which the
  keyboard on the screen (preference "keyboard tool") is drawn. The page
  gave such a view nothing; it now gives it the pointer (moves, presses,
  releases, a finger which taps), not the keyboard and not the wheel (which
  scrolls the dialog around it). The command of such a button waits for
  the editor to be idle with the keyboard (`delayed :idle`, `idle_time`
  needs `got_focus`) after `keyboard-focus-on "canvas"`, which did
  nothing in Tau: in Chrome, where the dialog has the keyboard, the
  command never ran. It now asks the page to give the keyboard back to
  the view (message `keyboard`), unless a field has it (the search bar
  says it when it opens). Test "a click in a document which is only
  shown".
- **The keyboard on the screen** (Tools, preference "keyboard tool",
  2026-12-10) is such a document, under the views. It was drawn half its
  width to the right and cut, as was any document which a view only
  shows: `repaint` (`tau_widget.cpp`) centered a document narrower than
  the view, as for an editor, and a box has no extents, so its origin
  went half a view to the left. A view which is not an editor keeps its
  origin at the top left. Its keys type in the document, with the mouse
  and with a finger (a tap, tried in Chrome); test "the keyboard on the
  screen".
- **The dialogs of the Remote menu** were gone through (2026-12-09) in the
  page, against the test server of `misc/wasm/remote/server.scm` (the
  desktop build of `wip_pdf_tagging` with a scratch home, admin/secret123
  and bob/secret456; its WebSocket at the port after 6561). All open as
  dialogs of the page and work: Login (a wrong password says so in a
  dialog, the right one opens the home directory), New account, Reset
  credentials (both), Client preferences (a toggle changes the
  preference), Edit account (the full name is kept by the server), Server
  infos, Send message, Share, Permissions (the toggle for all users hides
  the list of users and is kept by the server), New remote file, Rename,
  Remove, New chat room, the accounts of the server (choose one, Edit),
  Synchronize, and the panels of Download and Upload (the files of the
  page). The server preferences are a document of a form, not a dialog.
  Found and fixed: the password of a form (`form-input` of type
  `password`, whose type is `name#form-n:password`) was shown in clear;
  the field was taken for text unless its type was exactly `password`.
  Also fixed: a field which is not continuous (the questions of
  `interactive`: "Name:") gives its value when it changes, that is when it
  is left; a page which has no focus of the system (in the background, or
  driven by a script) gets no `blur`, so no `change`, and Ok sent an empty
  value (a new remote file without a name). A button of a dialog now first
  sends the texts of its fields not yet sent (`commitFields` in
  `chrome.mjs`); test "a field not left before Ok". Fixed (2026-12-10):
  "Rename" did nothing, at random: the dialog of the name lists the
  directory, which comes from the server after the dialog is shown, and
  the part made again replaced the field being typed in by one with the
  old name (the proposal of the field, which the core also took again);
  Ok renamed the file as itself. A field being typed in, in a part made
  again, now keeps its text, the keyboard and the selection, and tells
  the core the text again when it tells each key (`keptField`,
  `restoreField`); test "a field typed in while its dialog is refreshed".
  The test of the server waits for the list before typing (a script types
  in the element it found, a user in the one shown). A login to a
  port where nobody listens says so in a dialog ("no connection with the
  server could be made...") and in the footer, and the page stays usable;
  the browser reports the refused WebSocket as an error of the page, which
  a test now declares (`expectPageError`): test "a remote login where
  nobody listens" (two free ports found by the test). Tests: "the dialogs of the Remote menu without a server"
  (from the menu) and "... against a server" (skipped when nothing
  answers at localhost:6562).

### A compact interface (planned 2026-12-11)

Tau shows the interface of TeXmacs as it is: a menu bar of ten menus, a
main icon bar, a mode icon bar, a focus bar, tabs and a footer, plus about
110 places which open a dialog. A catalogue of all of it (856 items: 677
entries of the menu bar, 179 parts of the bars, the footer, the tools and
the dialogs) was made on 2026-12-11 and the maintainer chose, item by area,
what a more compact interface keeps in view. Findings of the catalogue:

- Insert alone has 254 entries, most of them environments and tags which
  are rarely used.
- The Focus menu exists four times (focus bar, right click, the tags of the
  interactive footer, the Context tool) besides the menu bar; search,
  replace and spelling three times each (bottom bar, dialog, side tool);
  the settings of the document three times.
- The right click is the Focus menu of the tag only: no Cut, Copy, Paste.
- The largest dialogs: the symbols (about 1400 buttons), the preferences
  (about 130 controls), the page format (about 35).

**The choices.** One menu button instead of the menu bar (the menus stay
complete behind it); two rows above the document: the tabs with a command
search, then a strip for the thing at the cursor; the properties of the
thing at the cursor in a panel at the right, opened on demand; a command
search (Ctrl/Cmd-K) which finds any entry of the menus by name; the small
format dialogs as sections of the panel, the preferences as a full page,
the other dialogs floating as now; icons with short labels; a footer of the
tag path, the number of words, the language and the zoom. Of the 856
items, 54 stay in view, 460 come in context (the panel, the insert button,
the right click), 323 are reached by the command search and 19 go (the
named clipboards of Emacs, PostScript, the physical text bar of TeXmacs 1).

**The layout.**
- First row: the menu button, the tabs of the documents, the command
  search, the menu of Tau.
- Second row, the strip: Undo, Redo; in text the style of the paragraph
  (paragraph, section, subsection...), Strong, Emphasize, lists, a
  formula (inline or displayed), a table, an image, a menu of links
  (label, reference, hyperlink, citation, footnote) and Insert for the
  rest; in maths, tables and graphics a short set of their own (the
  structures, one popover of symbols...); at the end the toggle of the
  panel. It replaces the main, mode and focus icon bars.
- The panel: the tag at the cursor (its variants, numbering, actions),
  then Paragraph, Page, Document, and Cell and Table in a table. It
  replaces the focus bar, the Focus menu and the small format dialogs. The
  side tools of TeXmacs (`tm-tool`, a column at the side of the views)
  are the place for it.
- Search, replace and spelling stay in the bar under the views.
- The right click: Cut, Copy, Paste, the actions of the tag, Properties.

**The work, step by step** (each a commit with its tests):
1. The frame behind `?ui=compact`, the present interface staying the
   default: the menus behind one button (one popup of the serialized menu
   bar), the tabs and the search field in one row, the present mode bar in
   the place of the strip and the focus bar in the panel, for now. No
   change in Scheme.
   Done (2026-12-11): `tau-compact` on the body (`tau.mjs`); the button
   opens the last menu bar which the core described, its rows taken apart
   into one column (`menuButton`, `chrome.mjs`: a popup may now be given
   its items instead of asking them); the main and the mode icon bars in
   one row; the focus bar in `#tau-panel`, at the right of the views,
   behind the Properties button. The tabs stay at the top of each pane
   (with several panes, each has its own). Test "the compact interface".
2. The command search: an index of the menus made in Scheme (label, path,
   shortcut, enabled), searched by the page, an entry run by the actions
   which the menus use. To watch: the lazy menus and those made at run
   time, the translated labels.
   Done (2026-12-11): `commands.mjs`, a field in the top row (Ctrl/Cmd-K)
   over the entries of the menu bar and of all its submenus, which the
   core gives when the field is entered (`tau-index-menu`,
   `menu-serial.scm`: the menus described in a part of their own, each
   submenu expanded as when it opens, breadth first so that a limit of
   time takes the deepest entries; the symbols of the palettes left out,
   their pictures not made). All the ten menus, 1354 entries, in 1.4 s the
   first time, 0.5 s after (in the core under node); the words typed are
   looked for in the label, then in the path; Return runs the entry as a
   menu does; with nothing typed, the entries run last. Making the index
   showed `get_current_editor` making the name of the current view and
   parsing it back to the same view, 28% of the time: it gives the editor
   of the current view now. Test "the command search".
3. The strips: menus of Scheme, one per mode, of the items kept in view;
   in the compact interface they replace the icon bars.
   Done (2026-12-11): `texmacs/menus/compact-menu.scm`, the strip
   (`tau-compact-strip`): Undo, Redo, Save, then in text Section,
   Theorem, List, Emphasize, Strong, Formula, Table, Image, Link, Note and
   Insert; in a formula Fraction, Root, Script, Operator, Relation, Arrow,
   Symbols, Text, Table and Insert; graphics, programs and the source keep
   their bars. The page says "compact" to the core, which then describes
   the strip in the place of the mode icon bar and no main icon bar
   (`tau-turn.scm`); the page shows the balloon of each button of the
   strip beside its icon. Test "the strip of the compact interface in a
   formula".
4. The panel: the menus of the tags as labelled controls, then the dialogs
   Paragraph, Page, Cell, Table and Font as its sections.
   First part done (2026-12-11): in the compact interface the core
   describes the menu `tau-compact-panel` (`compact-menu.scm`) in the
   place of the focus bar, and the page shows it in the panel as the
   entries of a menu: buttons for the sections (Paragraph, Page, and Cell
   and Table in a table), then the Focus menu of the tag at the cursor,
   its entries named (the variants, Numbered, moving, inserting and
   removing, the label...), its submenus opening at the side. A section
   opens a tool of TeXmacs (`tm-tool`: `format-paragraph-tool`,
   `document-page-tool`, `cell-properties-tool`...) in the column of the
   tools at the right, which the page puts in the panel under the menu;
   `side-tools?` (`tm-modes.scm`) is true in the compact interface, so
   Format > Paragraph and the other dialogs of the format open there too,
   and the panel opens when a tool comes. Tests "the panel of the
   properties", "the sections of the panel". Left: the tabs of the
   sections of a tool (`section-tabs`, Format, Breaking... of the page)
   are cramped at the width of the panel; the Font dialog.
   Done after (2026-12-11): the tabs of the sections of a tool are a row
   of tabs, the one shown marked (`section-tabs` of `menu-define.scm`
   gives a division "section-tabs" and a class "section-active-tab",
   `chrome.mjs`); a section Font opens the tool of the font
   (`open-font-selector`, which asks `side-tools?` as the others).
5. The right click and the footer.
   Done (2026-12-11): the right click shows `tau-compact-popup`
   (`compact-menu.scm`, in the place of `texmacs-popup-menu`, `tau-popup`):
   Cut and Copy (with a selection), Paste, then the Focus menu of the tag.
   The footer is the interactive one (the document, the language, the
   font, its size, shape and colour as menus, the tags around the cursor
   as menus), whatever the preference "interactive footer". Not done: the
   number of words and the zoom in the footer. Test "the right click and
   the footer of the compact interface".
6. The preferences as a page.
   Done (2026-12-11): `open-preferences` asks `compact-ui?`
   (`tm-modes.scm`) first and opens the dialog of the preferences as a
   page (`tau-dialog-as-page`, `menu-serial.scm`: the dialog says
   `page`), which the page shows over the whole window, its contents
   centered. Test "the preferences as a page".
   Undone (2026-12-16): the maintainer wants dialogs of their size, not
   over the whole window; the preferences are an ordinary dialog in the
   compact interface too (`tau-dialog-as-page` and the `page` of a
   dialog removed). Test "the preferences in a dialog of their size".
7. The compact interface by default, the present one behind a preference;
   the browser tests and these notes.
   Done (2026-12-11): the page is compact unless the menu of Tau chose the
   classic interface (kept in the storage of the browser, `tau-interface`)
   or the address asks for one (`?ui=classic`, `?ui=compact`); the choice
   is the page's, which lays itself out before the core starts. The
   browser tests open the classic interface unless a test asks for one,
   and so do the benchmarks. Test "the compact interface by default, the
   classic one in the menu of Tau".

The icon set of the preferences changes the icons at once (2026-12-11),
as in the Vue and Cocoa interfaces: `notify-icon-set` (`tm-server.scm`)
calls `tau-follow-icon-set` in Tau (`tau-turn.scm`), which puts the set in
front of the path of the icons (`tau-apply-icon-set`, `apply_icon_set`),
forgets the files of the icons found before (`tau-forget-icon-files`,
`menu-serial.scm`) and has all the parts described again at the next
update of the menus. (Not `update-menus` there: the preferences are said
at the start too, when there is no view, and the core stopped.) Test "the
icon set changes the icons at once".
Fixed (2026-12-16): nothing else may update the menus after a change made
in the dialog of the preferences, and the bars kept their icons; the
dialog kept its own too (its tabs). After the change, delayed and when
there is a view (`current-view-url`), `update-menus` and the dialogs which
are open described again (`tau-dialogs-again`, `menu-serial.scm`; not a
dialog with fields, `texmacs-input`, which would be made again and lose
what is typed: `window-has-fields?`). Test "the icon set chosen in the
preferences changes the icons of the dialog".

In the desktop program the core draws the views too, and the shell tells
it the theme of its widgets (2026-12-12): \`surround_theme\` in
\`tau_shell_main.cpp\`, at each turn, says \`(tau-theme 0|1)\` when the
colour which \`set_vue_theme\` chose changes (at the start, a change of the
preference, a change of the appearance of the system). The icon set needs
nothing more: the shell has the preference from the core and its loop of
Vue follows it (\`vue_follow_icon_set\`). Test of the shell "the colour
around the pages follows the theme of the window".

The rest of the compact interface (2026-12-15):
- **The strips of the other modes** (`compact-menu.scm`): in a drawing the
  shapes used most (Line, Polygon, Curve, Circle, Text), the others in
  Shapes, Select, Arrange (move, resize, rotate, group, animate), Grid,
  Canvas and Done, the properties of the mode (colours, widths, snapping)
  in the panel (`graphics-focus-menu`); in a session Run all, Stop (not
  for Scheme), Session and Options, before the strip of the mode of the
  input; in a program the insertions; in the source Macro, Variable, Flow,
  Operation, Activate and Layout. Their menus are in modules loaded when
  first used: declared with `lazy-menu`.
- **The words and the zoom** at the end of the footer (`tau-compact-footer`,
  part "footer-doc", also while the footer says a message). The words of
  the document, or of the selection, are counted when the core is idle,
  and only when the buffer, the undo steps, the cursor or the selection
  changed (about 30 ms for 7000 words); the zoom with - and + and a menu.
  When the count changes the width, the room of the tags changes: it is
  told to the core (which sends the tags again, closing their menu) only
  once no menu of the footer is open (`footerRoom`, chrome.mjs).
- **Remote** in the strip, with the remote tool: one button, whose cloud
  says how the connection is, opening the Remote menu; while connected,
  the remote file or directory shown and the messages
  (`compact-remote-icons`, `client-menu.scm`).
- **The paper dark in the dark**, on the screen only: when the page is
  dark (`tau_theme`, also from the shell) and the preference "dark paper"
  is on (View > Dark paper in the dark), the editor typesets with the
  theme of dark documents added to the style of the document
  (`screen_dark_paper`, `edit_typeset.cpp`; `tau-screen-style` adds
  "dark-mode" unless the document has a theme of its own, or is a
  presentation or a poster). The document keeps its style, and what is
  printed or exported as PDF is typeset with it (`print_doc`:
  `printing_preamble`, then the preamble of the screen again). Tests "the
  paper is dark on the screen in the dark" (browser) and "the paper of the
  PDF is white" (native, a control without `printing_preamble` fails).

One row above the views (2026-12-11): the button of the menus, the strip
(moved into the top row, between the menus and the search), the search,
which is a button until it is used (then a field over the end of the
strip, which goes when it is left), and Properties. The strip shows the
names of its buttons when they all fit in the row, else only the icons,
whose names are their tooltips (measured with the names after each
description and when the row changes width, `stripLabels`). A field which
was not shown gets the keyboard without a focus event in some browsers:
opening the search does what entering the field does.

## Order of the work

1. **The core alone.** Cut the tree; build without a GUI; under node:
   start, load a document, typeset, write a PDF. Fonts on Latin Modern.
2. **One view.** The protocol for `place`, `paint`, `caret`, `key`,
   `mouse`: editing in a bare canvas.
3. **Menus.** The serialiser; the menu bar, the icon bars and the footer
   in the page; lazy submenus; `invoke`.
4. **Dialogs.** `dialog`, `answer`, `refresh`; `interactive`.
5. **Buffers and views.** Tabs and panes in the page; opening, saving and
   downloading files; the clipboard.
6. **The rest.** Views inside dialogs, `texmacs-output`, tools, the remote
   client, plugins.

## Open

The questions of the start, and how they were settled (2026-12-10):

1. **Drawing.** Pixmaps first, as proposed; then the views said as
   display lists, which the page draws on two canvases or with WebGL
   (*Drawing on the GPU*: `dlist`, `mupdf_record`, `gl.mjs`).
2. **The code of the page.** Plain ES modules, without a build step
   (`misc/tau/web/*.mjs`).
3. **Plugins.** In workers of their own, started by the core in its
   worker (step 6): Python, R, JavaScript, Asymptote and TikZ (*The
   other plugins*).
4. **The files of the user.** A home directory kept in the storage of
   the browser, with its panel (*The files in the browser*).
5. **Editing from the start**: so it was.
6. **Interrupting the core**: not done, and not worth it (measured
   2026-12-10). TeXmacs interrupts only a repaint, when a key or a click
   waits (`check_event (INTERRUPT_EVENT)`), never the typesetting nor
   Scheme; in Tau a repaint takes at most about 5 ms (`render-bench.mjs`:
   0.3-2.3 ms a scroll step, 1-5 ms the drawing of a key, in the manual and
   a large table too), so there is nothing to cut short. What a key waits
   for is the typesetting: see *Typing in a long paragraph*.

**Typing in a long paragraph** (2026-12-10). A key costs time in
proportion to the length of its paragraph, wherever the key is: the
paragraph is broken into lines again, whole, at each key (about 5 us a
word in the core under node: 4.8 ms for 1000 words, 21 ms for 4000; in
`render-bench.mjs`, a paragraph of 4000 words, 97-102 ms a key). 39% of it
was the hyphenation of every word of the paragraph by its patterns, again
at each key: the text languages now remember the hyphens of a word
(`remembered_hyphens`, `text_language.cpp`; the patterns of a language do
not change once loaded). A key then costs 12 ms for 4000 words under node,
35 ms in `render-bench.mjs`. What remains: the line breaker itself, over
the whole paragraph (44%; a total fit, so a change may move the breaks
before it too), the boxes of the paragraph made again (17%), and the
paths which the line breaker uses as keys, hashed and compared (about
15%).

What is still open:

- **The job workers** of *More than one worker* (a second core for an
  export or a print, so that a long job does not freeze editing):
  proposed, not done.
- **Typing in a long paragraph** (above): the line breaker, which breaks
  the whole paragraph again at each key.
- **The caret and the selection drawn by the page**, with each paint,
  so that a move or a blink of the caret costs no paint of the core: the
  largest gain left in how typing feels; on hold.
- **`tree-view`** is the one widget which the page does not draw;
  nothing of TeXmacs uses it.
- **A remote file renamed, then removed within a second**: the question
  of the title of its new name, still on its way, comes back as an error
  of the server.
