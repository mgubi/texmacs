# Testing the Vue GUI

Neither screenshots (`screencapture`) nor synthetic input (CGEvent) are
available to a process without the macOS permissions, so the plugin has its
own in-process development aids. Each is switched on by an environment
variable and inactive otherwise: `TEXMACS_VUE_SNAPSHOT` and
`TEXMACS_VUE_SCRIPT` below, `TEXMACS_VUE_THEME` and `TEXMACS_VUE_DENSITY` to
force the appearance and the resolution, and `TEXMACS_VUE_DUMP` to print
every Clay render command of every frame (type, id, box, colour, label).

## Snapshots

`TEXMACS_VUE_SNAPSHOT=<dir>`: every redraw of a window writes
`<dir>/window-<id>.png` (the rendering, without decorations). Window ids: the
main window is 2, later windows 4, 6, ... (each window consumes two serials).
A script command `snapshot <name>` additionally saves the next redraw of the
target window as `<dir>/<name>.png`.

## Scripted events

`TEXMACS_VUE_SCRIPT=<file>`: the event loop replays the file line by line,
one command per iteration and only when no SDL event is pending, by pushing
synthetic SDL events. The driver is the one of every port, in Scheme
(`check/gui-driver.scm` and `check/gui-script.scm`, see
[gui-scripting.md](gui-scripting.md)), and Vue runs the commands of its own
(`script_exec` in `vue_gui.cpp`). Coordinates are window *points* relative to
the content area of the target window.

```
# comment
wait <ms>
idle                        wait until no event came for a few turns of the loop
activate <selector>         click a text or an icon of the window, by the bars
                            and menus it is in ("Format > Font", "footer >
                            equation*", "mainbar > icon:tm_save"; see
                            gui-scripting.md)
expect <text>               a line which the output must have (run.sh checks it)
exit                        quit at the end, with the status of the checks
window <substring of title> | window #<id>    (default: the last created window;
                            prints its position and size on the screen)
move x y
press x y [left|right|middle]
release x y [left|right|middle]
click x y [left|right|middle] [n]   n: the count of a double (2) or triple (3) click
wheel x y dx dy
key [S-][C-][A-][M-]<name>   an SDL key name (Return, Escape, Tab, Backspace, Down,
                            Home...) with shift/control/option/command prefixes;
                            keypad keys as Keypad_1, Keypad_Plus...
key <name> <text>           the key and the text the system sends with it
text <string>               one text-input event per character
resize w h                  resize the target window (points)
repaint                     invalidate every editor (repaint from scratch)
scheme <expression>         run a Scheme command, as -x does (at the next turn of
                            the loop): a zoom, or a marker printed in the log, e.g.
                            scheme (display* "PHASE scroll\n"), in the order of
                            the events around it
compose <text>              composition of an input method (no text: ends it)
commit <text>               an input method commits a text (one key per character)
drop x y <path>|text:<text> a drag and drop of one item at that position
open <path>                 a file given by the system (the Finder, the Dock,
                            open -a), as SDL sends it on macOS: a drop with
                            no window; a relative path is from the current
                            directory
focus                       pretend the target window got the keyboard focus
snapshot <name>             save the next redraw of the target window
clipboard <text>            the text on the clipboard of the script, which is
                            not the system's while a script runs
close                       close request on the target window
```

`update_mouse_state` returns the buttons held by the script while it is
active, so drags work. `text` sends one event per UTF-8 character. A test
instance launched while another application is in use never gets the
keyboard focus, and the editor's idle time (hence the pre-edits and the
`:idle` delayed commands) stays zero without it: `focus` fakes it. The tests
are checked on what the callbacks print to standard output with `display*`
(`choice: ...`, `got: ...`), and a few on lines the code logs, which then
need `-debug-events` on the command line.

`TEXMACS_VUE_TAB_MODE=top|side|mobile|grid` stands for the preference
"gui:responsive tab mode" (test `responsive-tabs`), so that no test has to
set it, and `TEXMACS_VUE_FOOTER=plain|interactive` for the preference
"interactive footer" (test `footer-emoji`).

`tests/scheme/check.sh` runs the Vue build with `-headless` (it finds
`-DVUETEXMACS` in `src/makefile`), since Vue has no offscreen platform and
its window would open; `TM_TEST_HEADLESS=0` keeps the window, and
`TM_TEST_HEADLESS=1` runs another build headless too (a Vue build made with
CMake needs it) (#980). Under `-headless` the view of Vue is attached to a
virtual window, which gets the focus (Qt's headless stand-in does not), and
the office export writes no picture made by the editor, which needs a
window: drawings are left out, and an image in a format the office
programs do not read (PDF, Postscript, SVG, bytes of no known format) is
written as its name, `[name]`. A check must not depend on either.

`TEXMACS_VUE_CLIPBOARD=private` keeps the selections of the clipboard
commands inside TeXmacs (`selection_t`, `selection_s`), never on the clipboard
of the system, as while a script of the driver runs and under `-headless`
(#894): the runners of `tests/scheme`, `tests/startup`, `tests/shared` and
`tests/gui` set it (with `TEXMACS_NS_PASTEBOARD=private` for Cocoa), so that
the copies of their runs with a window never replace the user's. Any other
value (the headless startup cases of #708 give `system`) means the clipboard of SDL.
No image is kept on a private clipboard: `graphics-file-to-clipboard`
returns `#f` and "Copy to > Image" puts nothing anywhere (the private
pasteboard of Cocoa and the offscreen clipboard of Qt take it). The tests of
`tests/Plugins/Vue` (`run.sh`) don't set it: `copy-image`, which has no
driver script, uses the clipboard of the system.

`TEXMACS_VUE_THEME=light|dark` forces the theme of the interface. The
`theme` and `icons` tests each render one window under whichever theme is
forced, so comparing the two means running them twice; `icons` shows one row
of buttons per icon set, drawn from the vector icons of
`TeXmacs/misc/pixmaps/light` and `TeXmacs/misc/pixmaps/dark`.
`TEXMACS_VUE_DENSITY=1` runs at one device pixel per point, the layout of a
display without HiDPI whatever the screen: worth a pass over the visual
tests after a change to the sizing of the widgets.

## Running the tests

`tests/Plugins/Vue/` holds Scheme files building test widgets (loaded with
`-x`) and the scripts driving them (`README` there). Run one with
`run.sh`, from the top of the source tree:

```sh
sh tests/Plugins/Vue/run.sh widgets 25        # widgets.scm + widgets.script
SCM=wheel-travel.scm SCRIPT=scroll-shift.script \
  sh tests/Plugins/Vue/run.sh scroll-shift 28  # a script with another .scm
```

It prints what the test prints (`choice:`, `got:`...), the errors and the
end of the script, and leaves the snapshots in `/tmp/vue-tests/<test>`. Its
last line is `PASS <test>` or `FAIL <test>: <why>`, and so is its status: a
crash, a script which did not end, a failed check (`FAILED`), an exit status
other than 0, or a line asked for by an `expect` of the script which is
missing from the output. With `expect` lines the run stops as soon as the
script ended and they all showed. A test may also be steps of the driver
in its `.scm` alone, without a script, which quit by themselves with
`gt-exit` (`footer-activate.scm`).
**TeXmacs runs with a home of its own**, a copy of `~/.TeXmacs_Upsilon` made for
the run (`cp -Rc`, copy on write, instant on APFS) and removed afterwards:
a test must never change the user's settings, and it did when it ran in
the real home -- `change-zoom-factor` saves the zoom as a preference,
`load-buffer` adds to the recent files. That is also what makes the boot
lock below harmless: a run killed while it boots can only wipe its own
copy. Run TeXmacs by hand for a test only with `TEXMACS_HOME_PATH` set to
such a copy (and in zsh, with the assignments written out: a variable
holding `A=1 B=2` is one word, and `env $vars ...` sets one garbled
variable and runs in the real home).

Boot takes 5 to 15 s, more under load: scripts start with `wait 5000` or
more, and a missing `vue script: done` usually means the run was killed too
early. Leave a few seconds between two runs and kill only the test process,
as above, not every `texmacs.bin`, since the user may be running one.

**Never boot two instances at once, and never kill one while it boots.**
`acquire_boot_lock` writes `~/.TeXmacs/system/boot_lock` at boot and removes
it once the event loop starts. A run which finds the lock assumes the last
boot crashed and **wipes the settings and the cache**. The next run then
says `Installation completed successfully`, opens a Welcome window, which
the tools go to rather than to the window you meant (`current-window`), and
the snapshots of window `#2` are meaningless. Rerun it.

Two lines in the log are worth grepping for. `vue script: no window matches`
means a `window` command matched nothing; the commands after it are skipped
until another `window` command matches, so nothing is sent to the wrong
window. `Error message:` is a crash report with a C++ backtrace
(`get_crash_report`); addresses without symbols can be located with
`objdump -d --disassemble-symbols=<mangled>` on `texmacs.bin`.

## The tests

Each test is a `<name>.script`, most of them with a `<name>.scm` building the
widget it drives. Two of the checks need `-debug-events` on the command
line, as marked, because the lines they look for are traces rather than
callback output.

| Test | What it checks |
|---|---|
| `widgets` | choice, multiple choice, enum, toggle, filtered choice, tree, ink |
| `dialog` | an `interactive` prompt: tab order, keyboard routing |
| `dialogs` | colour picker, printer dialog, popup window |
| `palette` | the colour palette of the document "Color" menu, in a popup sized to its contents: flat cells, framed only by the highlight of the one hovered, sitting next to each other |
| `typographic-palette` | a typographic palette of the "Color" menu (preference `typographic palette set`): eight families of hues in columns, their tones in rows under Text, Accents and Backgrounds; the list of the palettes opened (Classical, the standard grid, first), and "Earth" chosen: the grid is made again while the menu stays open (a promise in a refreshable, which Vue refreshes at once) |
| `typographic-palette-bar` | the same list in Format › Colour of the menu bar: "Earth" chosen, its palette appears in the open menu (moved up if it no longer fits); "Classical" chosen, the standard grid. The refresh comes from a menu of the editor window, which `windows_refresh` reaches since 2026-10-02 (before, it reached only the other windows, and nothing changed until the menu was opened again). The test home is a copy of `~/.TeXmacs`: with a typographic palette chosen there, `pattern-palette` clicks a colour of the palette instead of a pattern |
| `pattern-palette` | the pattern cells of the document "Color" menu, drawn from the images of `misc/patterns/vintage`; one chosen colours the text inserted next (`got: (document (with color (pattern ...) ...))`) |
| `choice-style` | the four styles of a choice list side by side; a click on the inert one neither selects nor calls back |
| `input-mouse` | `input-edit.scm` under `input-mouse.script`: the mouse in a text input. A double click selects a word (cut), a triple click the whole field, the context menu of a right click pastes over it (`got: Smith / 42`) |
| `input-edit` | editing in a text input: select all and replace, word selection, cut and paste (`got: Bob Smith / 42`) |
| `math-backspace` | typed symbols are keys named without their brackets, as in the Qt port: `x<y` and `$a<=` then two Backspaces; F12 prints the tree, `(math "a<leqslant>")`, `(math "a")`, `(math "")`. `<` was the key `<less>`, inserted as `<<less>>`, and a Backspace then crashed (`bad path`) |
| `math-cursor` | the cursor in a formula with primes, wide accents and negations, which the OpenType math fonts box (C5 of `src/docs/opentype-audit.md`): Right through it in the TeX font and in STIX Two Math gives the same 23 paths (`same-steps-as-roman #t`), and a click at the position of each step gives back its path, except at the 4 positions which two paths share (the end of an accent and after it, the end of the formula), reported as `click N ... gave` and the same in both fonts. `math-cursor.py` makes the script |
| `pre-edit` | the composition of an input method in the editor: a dead key then a letter, shown in a pre-edit box and replaced by the committed text |
| `pre-edit-input` | the same inside a dialog field |
| `focus-windows` | the keyboard focus moves from a prompt to the editor and back (`got: BobBy / 42`) |
| `aligned` | aligned rows and splitter drags |
| `tabs` | switching tabs, and the layout of each page |
| `prefs-tool` | the section tabs of the preferences tool react to clicks |
| `prefs-dialog` | the preferences window with icon tabs: tabs of equal height |
| `menus` | a pull-down menu opens (on press) and closes; in a window narrowed to 640x200 the Help menu is shifted back inside |
| `submenu` | a submenu opens without closing its parent; another menu of the bar closes both |
| `checks` | the check marks of the View menu |
| `popup` | the context menu of the editor opens with its corner at the pointer, an item runs and closes it, near the screen border it is moved back. Needs `-debug-events`: the check compares the logged `set_position` with the window position and the click |
| `icons` | one row of buttons per icon set: a vector icon must be drawn at the size of its set, so the flags of `16x16/focus`, whose files declare widths of 600 to 1500, must not be larger than the rest. Run it under both themes |
| `theme` | the widgets under the theme forced by `TEXMACS_VUE_THEME` |
| `font` | open the font selector window and close it from its title bar |
| `macro-editor` | the macro editor dialog: typing goes into the embedded editor |
| `macros-editor` | the macros editor dialog: selecting a macro updates the embedded editor |
| `macro-tool` | the macro editor as a side tool, `side-tools?` forced |
| `macros-tool` | the macros editor as a side tool: list inside its box, selection rebuilds the tool without misdrawn widgets |
| `two-tools` | three tools at once: top right, bottom right and left |
| `tools-close` | replacing a tool, adding a bottom one, closing the top one; the paper follows the canvas |
| `tool-replace` | replacing the font tool, whose sample text is an editor, must not crash the redraw |
| `debug-view` | the Clay debug view of F1 over a window with a tool; hover and click while it is shown. Needs `TEXMACS_VUE_CLAY_DEBUG=1`: without it F1 goes to TeXmacs |
| `drop` | a dropped file name and a dropped piece of text reach `mouse-drop-event` and are inserted |
| `system-open` | files given by the system (`open`, a drop without a window, as SDL sends the files of the Finder on macOS) are opened, the second in a new window (#768) |
| `entrypoints` | the wait indicator appears over the window and is popped by the empty message; the help balloon appears and a pointer motion dismisses it |
| `figures` | PDF figures drawn by MuPDF as drawing (a form XObject), upright and turned by `/Rotate 90`, one at half opacity (where its squares overlap: pale blue, never purple), at a size where pixels would show, and an EPS figure made a PDF once (`-debug-convert` shows one `image_to_pdf` and no `image_to_png`); the figures are those of `Plugins/MuPDF/tests` |
| `pattern-zoom` | a pattern fill and pattern glyphs at zoom 1 and zoom 2: the stripes of the fill must double with the glyphs'. The zoom is set with `set-window-zoom-factor`: `change-zoom-factor` saves it as the user's preference, which a test must never do |
| `pattern-scroll` | `pattern-scroll.scm` under `scroll-shift.script`: a patterned page with patterned text, where scrolling must move the pattern with the page. s1 = s2; s3 and s4 still differ on one row of the surround (see the MuPDF renderer in vue-graphics-stack.md) |
| `pattern` | paper mode and glyphs filled with patterns: the MuPDF renderer's `draw_bis` and tiling patterns |
| `wheel` | scrolling with the wheel, then a balloon from a hovered toolbar button |
| `title` | the title of the window names the document (`No name [n]`) and takes a `*` at the first change. Needs `-debug-qt-widgets`: the checks are the `window title` lines |
| `bars` | contents which do not fit: in a narrow window the bars are clipped and carry a marker at the end (b1), a wheel turned over one scrolls it sideways (b2) and a click on its marker brings the next screenful in (b3), and a window made wide enough for the whole of them puts them back at their first button with no marker (b4); a menu taller than the window is shifted up to fit inside it and marked at the bottom (m1), and the wheel scrolls it (m2). No scroll bar anywhere |
| `wheel-travel` | a wheel notch is travelled over some twenty frames rather than jumped (i0, 30 ms in, has moved much less than i1) and several notches add up (i2); a swipe which opens with a whole delta scrolls the ten points of a unit and not the eighty of a notch. Needs `-debug-events`: the checks are on the deltas of the `handling wheel` lines, see the script |
| `scroll-shift` | scrolling shifts the backing store: the snapshots before and after a `repaint` must be identical in the editor area |
| `balloon` | the help balloon of a menu item: near the pointer, above everything, not clipped by the menu and not covering the next item |
| `styles` | the widget styles side by side, to compare with the Qt port: bold, mini, monospaced, grey, inert and centered |
| `tmoutput` | the extent of the typeset boxes: on its own a `texmacs-output` is as wide as what it typesets, and inside a `resize` it fills the pane it was given |
| `interactive` | the query line of the footer: the prompt and the field appear in place of the footer, the answer comes back (`answer: Bob`). It sets the "interactive questions" preference and puts it back in the same turn, since a test must not leave the settings changed |
| `search-focus` | the search toolbar asks for the keyboard with `keyboard-focus-on`, so what is typed next lands in its field rather than in the document |
| `search-return` | after the search toolbar is closed with Escape, typing goes back to the document (`got: (document xyz)`) |
| `drag-scroll` | a drag selection past the bottom of the window scrolls the document and extends the selection; a move after the release changes nothing |
| `resize-pos` | the initial scrolling position of a resize: a box starting at the bottom of its lines (Line 20 at its foot), a wide row starting in its middle (Line 11) |
| `copy-image` | "Copy to > Image": a selection exported as a PNG goes to the system clipboard under `image/png`, and pasted back is an `image` (`got: pasted (image ...`). It replaces the contents of the clipboard |
| `tree-observe` | a tree view follows its tree: nodes inserted and removed by Scheme show at once (zero, one, two and no three in the snapshot) |
| `responsive-tabs` | run with `TEXMACS_VUE_TAB_MODE=side`, `mobile`, `grid`: the column of tabs, the list with its pages and Back, the grid of pages |
| `wheel-graphics` | in a graphics with `wheel-capture?`, the wheel goes to the editor and does not scroll |
| `enums` | an editable enum (typed and picked values), an enum as wide as its widest value, a long list near the bottom opening above and scrolling, a choice list which scrolls |
| `menu-drag` | a menu title opens on press and a drag-release chooses an item, also after dragging to another title; resting on a disabled item, a separator or a group title closes a submenu; with a menu open, the pointer on a plain button of the bar closes it (d12) and going back over the titles opens none (d13). Give it 40 s under load |
| `sockets` | the TeXmacs server and an anonymous legacy client in the same instance (see below) |
| `footer-menus` | the interactive footer: the menu of a theorem from inside a strong makes it a lemma, the letter typed then lands in the strong; the Document menu (`got: (lemma strong) (0 0 0 0 1 0 2)`) |
| `footer-variants` | the menu of a displayed formula in the footer makes it inline while the cursor is in an inline formula inside it, and the cursor goes back there (`got: (math text math) ...`) |
| `named` | `(named "name" ...)` in the menus: two buttons with the same label told apart by the names of their groups (`#second`, `#first > Same`); steps of the driver in its `.scm`, without a script |
| `footer-activate` | `footer-variants` written as steps of the driver in its `.scm`, without a script: the menus are found by their texts (`gt-activate`), the result is checked (`gt-check`) and TeXmacs quits with the status |
| `footer-emoji` | the footer says which emoji is before the cursor: a sequence (a family, a flag, a keycap) whole, as a text of its own drawn with the emoji font, then its name (`(emoji-family-man-woman-girl)`); an emoji typed comes into the document by its name (`<emoji-rocket>`), a family typed code point after code point by the name of the family. Run it with `TEXMACS_VUE_FOOTER=plain` and with `TEXMACS_VUE_FOOTER=interactive` (the footer of the editor, the interactive footer) |

One more is not run this way. `sockets-tls` repeats the `sockets` exchange
over TLS and is run by hand:

```sh
TEXMACS_SERVER_CERT_DIR=<scratch dir> \
  TeXmacs/bin/texmacs.bin -tls-no-verify \
  -x '(load "tests/Plugins/Vue/sockets-tls.scm")'
```

It generates a self-signed certificate there and expects `SOCKETS-TLS
roundtrip:` in the log; the `GnuTLS ERROR (-110)` reported for one client is
the losing half of the dual IPv4/IPv6 connection attempt. The `sockets` test
creates the server database `~/.TeXmacs/server` with an admin account and
switches the `tls-server` preference off for its duration, and its log line
is `SOCKETS roundtrip: ((server license ...`.

`resize.scm`, `styles.scm` and `tools.scm` have no script: they open a window
to be looked at (a window sized from a `resize` widget, the widget styles
side by side, and the three tool areas of the main window).

## Writing a test

1. Build the widget in a `.scm` file with the `tm-widget` markup and open it
   after boot with `(delayed (:pause 1500) (top-window my-widget "Title"))`;
   modules of real dialogs must be imported with `use-modules` since `-x`
   runs before lazy loading. Use `:pause`, not `:idle`: the idle time of the
   editor is zero while its window has no keyboard focus, and a test
   instance launched while another TeXmacs is in use never gets it.
2. Take a first snapshot, read the pixel positions from the PNG (divide by 2
   for points) and write the clicks.
3. Print the callback results with `display*` and check them in the log.
