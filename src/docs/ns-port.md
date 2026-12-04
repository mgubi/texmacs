# Native Cocoa (NS) interface: status of the port

Branch `wip_other_guis` (worktree `~/t/lab/ns-port`). The port was made on
the branch `ns-port`, based on `svn_sync` (8629ced4f7), from the `ns` branch
(715c2ffbdc, 2018) and the uncommitted work of its worktree `~/t/lab/ns`;
`ns-port` was merged in `wip_other_guis` (8a3aa0f503) and deleted.

## Building

```sh
cd src
./configure --with-guile=/Users/mgubi/t/guile-1.8.7/usr/bin/guile-config \
            --with-gui=cocoa
make -j8
```

`--with-guile` must name the `guile-config` of Guile 1.8: the Guile 3 of
Homebrew is rejected. The dependencies of the headers are followed
(`src/Deps`), also of the NS headers which `editor.hpp` includes.

`--with-gui=cocoa` defines `AQUATEXMACS` and compiles `Plugins/NS`, together
with `Plugins/MacOS` (so `--disable-macosx-extensions` is refused). The old interface (`Plugins/Cocoa`, with its nibs) and
the branch `ns` were removed (the branch is kept in the local tags
`archive/ns-2018` and `archive/ns-worktree-2026-09-27`).

## State (2026-09-28)

**TeXmacs compiles, links and runs with the NS interface, with the features
of the Qt interface.** Documents are drawn and edited (text, mathematics,
pictures, graphics, patterns and picture effects), at the right scale on
Retina screens; scrolling is synchronous, as in Qt, and the document is
centered when it is narrower than the window. The menus are in the menu bar
with their keyboard shortcuts and check marks; the icon bars have their
buttons, labels and input fields (the focus bar), row by row; the footer
shows the messages and the interactive prompt, and can be interactive
(View › Interactive status bar: the properties at the cursor as menus, the
tags around it as buttons, see src/docs/vue-interactive-footer.md). Dialogs made with
`tm-widget` work (tabs, icon tabs, pop-up menus, lists, filtered lists,
tree views, resizable parts, refreshable parts, embedded editors, pull-down
buttons, editable enums, hidden password fields), and so do the side tools
(resizable with a handle) and the bottom tools, tooltips and help
balloons, the wait indicator, the file panels (with the filters of the
file types), the color picker, printing (the PDF written by TeXmacs with
PDFHummus, handed to the print panel of the system; PostScript only through
Ghostscript), the clipboard (text, HTML, TeXmacs, images, both ways),
drag and drop, trackpad gestures (pinch, rotate, swipe) and the wheel
(command-wheel zooms; the wheel and the trackpad scroll the distances of
the Qt port, `-[TMView scrollLikeQt:]` and `Graphics/Gui/wheel_steps.hpp`:
three single steps of a sixteenth of the view plus a point per notch,
at once, and for a trackpad an angle delta of twice its scrolling delta
in points, as `-[QNSView scrollWheel:]` and `QScrollBar` do, #971; an
editor at its end passes the event to the views around it, as Qt passes
an event which the scroll bar ignores to the parent widget, and the scroll
views of widgets, `TMScrollAreaView`, scroll by the single steps of a
`QScrollArea`, 20 points; a canvas which is not the document of a scroll
view of its own, a box widget say, passes the event on to them; as in Qt,
the end of a gesture which a momentum follows is dropped, and a cancelled
gesture is a wheel of (0, 0) for an editor which captures it; command
alone zooms an editor by the pixel delta as `QTMWidget::wheelEvent`;
shift alone, command with other keys, and command alone over a scroll bar
or a scroll area page, a page a notch (`scrollByDelta`); the modifiers are
those of the gesture during its momentum (one latch for all windows,
where Qt has one a window); over a scroll bar, a legacy one beside the
view or an overlay one over it (which owns its strip at the edge whenever
it has a range, as the transient bars of Qt), the wheel scrolls that bar
as `QScrollBar`, a vertical wheel also a horizontal bar, with no zoom nor
capture, and the square between two legacy bars passes it on. A deliberate deviation from Qt: over the margins
beside a centered page, where Qt does nothing (only the surface gets the
wheel), the document scrolls as over the page, which is more natural;
`ns_wheel_margins_scroll` in `TMView.mm` is the switch). The keys are named as in Qt (`space`, `S-tab`,
`enter`, `<` and `>`, the cork names of the other characters; Option with a
letter gives `A-<letter>` when it is bound, the composed character
otherwise); an input method gets all the keys while it composes. Only the
canvas which is the first responder of the key window has the focus.

macOS itself: the files and URLs given by the Finder, the Dock or `open`
are loaded (the first one in the current window, as in Qt), in the format
of their suffix (`load-buffer-from-system`, as File › Open); the
application declares the documents of `document-formats` (tm-convert.scm,
the formats of the Import menu) in the `CFBundleDocumentTypes` of
`packages/macos/Info.plist.in`, as an alternative application (the suite
`open-formats` checks that the plist has their suffixes; a format added to
the Import menu gets an entry there; `Info-Xcode.plist.in`, of the Xcode
project, still declares only the TeXmacs files; `packages/macos/Info.plist`
is made from it by configure, so that an existing build tree needs
`./config.status packages/macos/Info.plist` after a change); a document dropped on a
canvas is opened the same way (`dropped-documents`, tm-files.scm: full
names of local files only, so that a dropped text is inserted); a quit from the
Dock or at logout goes through `safely-quit-TeXmacs`; the close button of a
window runs its quit command (`safely-kill-window` for the main windows);
each main window has its own menu bar, installed when it becomes main (not
while a menu is open); the menus are computed each time they are shown, as
in Qt; the moves and sizes of the windows are kept; the full screen of
macOS and the one of TeXmacs are the same. The windows are not restored at
the start (`ApplePersistenceIgnoreState`).

The appearance is light or dark after the preference `gui theme`, and by
default that of the system; a change of the preference shows at once
(`ns_follow_theme`, in the update loop). The icons are drawn from the SVG files of the
light or dark variant of the icon sets on `TEXMACS_PIXMAP_PATH`, as in Qt
(so the set of the preference `icon set` is used), otherwise from their PNG
equivalents. They follow a change of the appearance of the system: the
icons of the native controls are drawn in the appearance of their view
(`to_nsimage`), and the canvases are drawn again with the other variant
(`TMAppearanceObserver`). A change of the icon set in the preferences shows
at once, as in Vue (`ns_follow_icon_set`, in the update loop: the set is
put on the path again, `ns_icon_generation` is a part of the keys of the
images of `xpm_image`, and all the views are drawn again).

The look follows macOS where Qt has its own: the selection is translucent
as in Qt; the icon bars are flat, with a small triangle in the corner of
the icons with a pull-down menu (a chevron after text buttons), and a line
with a shadow separates the focus and user bars from the main and mode
bars; the menus show the shortcuts as native key equivalents (they are
drawn by the menus, but the keys go to the editor, which handles them as
in Qt). Dialogs are laid out as in Qt (fields and lists take the extra
space, grids keep their size, glues share it), and a dialog with tabs is
resized to the tab shown. The color palettes show the patterns, and the
typographic palettes as in Vue.

The main and mode icon bars are above the document, or in two columns at
its left (the preference "icon bars", General tab, followed at once as in
Vue; `TEXMACS_NS_BARS=top|left` overrides it): the rows of
`TMButtonsController` are turned around (`setSide:`, `orient:vertical:`),
their separators become horizontal, their menus open to the right, and the
columns scroll when they are too long (a legacy scroller, when the system
always shows the scroll bars, widens them: `sideWidth:`;
`TEXMACS_NS_SCROLLERS=always` gives that setting to the process, for the
tests); the focus and user bars stay above the document, at the right of the
columns.

The responsive tabs follow the preference "gui:responsive tab mode", read
when they are made, as in Vue (`responsive_tab_mode` in `ns_widget.mm`;
`TEXMACS_NS_TAB_MODE` overrides it): "top" plain tabs, "side" (the default)
a column of tabs on the left of the page, "mobile" the list of the tabs,
each page with a button back to it, "grid" all the pages in two columns,
scrolled when they are higher than 640 points (`responsive_tabs_view` in
`ns_ui_element.mm`, with a tab view without tabs, as large as its largest
page). Only a few dialogs have them (the consoles of the Debug menu); the
preferences have icon tabs.

A change of the zoom of an editor is smooth, as in Vue: the pictures of
the canvas at the old zoom and at the new one move together, from the place
and size of the first to those of the second, the old one fading out over
the new one (150 ms); the canvas is hidden meanwhile, then shown again
(`start_zoom_transition`, `run_zoom_transition` in `ns_simple_widget.mm`:
layers above the scroll view, on its background, animated by Core
Animation; moving the old picture alone, over the canvas already at the new
zoom, showed both). The preference
"smooth zoom" (default on) turns it off; zooms by less than 3% are
immediate. With `TEXMACS_NS_DEBUG_DRAW` the geometry of each transition is
printed.

`qt-gui?` holds for this interface, since it implements the widgets of the
Qt one: the Scheme code uses the same native dialogs and shortcuts.

Testing aids (other programs are not allowed to capture or control the
windows). NOTE: with them, TeXmacs becomes the active application, so that
keys typed meanwhile go to TeXmacs, and the real mouse also reaches it.
* with `TEXMACS_NS_SNAPSHOT` or `TEXMACS_NS_TYPE`, TeXmacs activates itself
  and its window becomes the key window;
* `TEXMACS_NS_SNAPSHOT=<dir>`: the windows are saved as
  `<dir>/window-<i>.png` every 3 seconds;
* `TEXMACS_NS_TYPE=<text>`: after 2 seconds, the text is sent as key events
  to the canvas (`\r` is return, `\b` backspace);
* `TEXMACS_NS_CLICK=<x>,<y>[,right|,move|,drag,<x2>,<y2>]`: a click (or a
  mouse move, or a drag to the second point) at this point of the canvas
  (in points), before typing;
* `TEXMACS_NS_PRESS=<steps>`: after 4 seconds, the steps separated by `;`
  are done, one per second; a label presses the button, the tab or the
  segment with this label; `field:<n>=<text>` types the text in the n-th
  editable field of the window, followed by return; `abort-modal` closes
  the modal window (such as a file panel); `dump-views` prints the views of
  all the windows, with their frames;
* `TEXMACS_NS_MENUS=<depth>`: after 3 seconds, the menu bar is printed with
  its submenus up to this depth (with the shortcuts and check marks); with
  `TEXMACS_NS_SNAPSHOT`, the images of the items (and of the views of the
  items, such as the grid of colours) are saved as `item-<i>.png`, and
  their names printed under the item;
* `TEXMACS_NS_SCROLL=<points>`: after 3 seconds, the document is scrolled
  in steps of 40 points, and with `TEXMACS_NS_SNAPSHOT` the window is saved
  after each step (`scroll-<i>.png`);
* `TEXMACS_NS_DROP=<file>`: after 3 seconds, the file is dropped on the
  canvas;
* `TEXMACS_NS_SCROLL_STEP=<points>`: the steps of `TEXMACS_NS_SCROLL`
  (trackpads give fractional ones); with `TEXMACS_NS_SNAPSHOT`, the backing
  store of the canvas is saved as `backing.png` at the end (upside down);
* `TEXMACS_NS_BENCH=1` (or phases separated by commas: `repaint:<n>`,
  `scroll:<n>`, `zoom:<z>`): after 4 seconds, the front window is set to
  `TEXMACS_NS_BENCH_SIZE` points (default `1000x800`) and the canvas is
  timed a step at a time (each step returns once TeXmacs has updated and
  the canvas has repainted): `repaint:<n>` repaints the whole canvas n
  times, `scroll:<n>` scrolls n steps of 40 points down and n up,
  `zoom:<z>` sets the zoom with `set-window-zoom-factor` (not saved as a
  preference), `hscroll:<n>` scrolls to the right and back, `down:<n>`
  and `right:<n>` only down or to the right (up or left if n < 0), `snap`
  saves the window as `bench-<i>.png` in `TEXMACS_NS_SNAPSHOT`; then a
  table is printed, the window is put back at its size (a preference) and
  TeXmacs quits (see "Benchmark" below);
* `TEXMACS_NS_PASTEBOARD=private`: the clipboard commands of TeXmacs go
  to a pasteboard of the process alone (`pasteboardWithUniqueName`,
  released at the exit), not to the clipboard of the user (copy and cut in
  the native text fields of the dialogs still use it: AppKit does them);
  the test runners (`tests/scheme`, `tests/startup`, `tests/shared`,
  `tests/cocoa`, `tests/gui`) set it for their runs with a window.
  Under `-headless` there is no pasteboard at all, as in Qt (#708): the
  selections stay in TeXmacs, and no image is put on the clipboard;
* `TEXMACS_NS_OPEN=<file>|reopen`: after two seconds, the process sends
  itself the Apple event of an open of the file (the Finder, `open`) or of
  the reopen of the application (`open -a`), which reach the delegate
  (`TMNSAppDelegate`) as from macOS; `TEXMACS_NS_HAND_OVER=log`: a
  headless process only says what it would hand over (see "Headless and
  LaunchServices" below), without starting anything (the case `handover`
  of `tests/cocoa/check.sh`);
* `TEXMACS_NS_THEME=light|dark`: the appearance, instead of the preference
  `gui theme`;
* `TEXMACS_NS_GLYPHS=bitmap`: all the glyphs from the bitmaps of
  `shrink`, as before the outlines (to compare); the preference
  `gpu glyphs` set to `texmacs` does the same (General: "Glyphs on the
  screen", followed at once);
* `TEXMACS_NS_GPU=0`: the canvases drawn by Core Graphics, as before the
  GPU renderer (see "Drawn by the GPU" below);
* `TEXMACS_NS_PRESENT=metal`: the canvases drawn by the GPU are presented
  as before #988, through the drawables of a `CAMetalLayer`, paced by a
  display link, and not as IOSurfaces set as the contents of their layer
  (see "Drawn by the GPU"), to compare;
* `TEXMACS_NS_SCROLL_SYNC=0`: the frame of a scroll drawn by the GPU is
  presented at the next refresh (by the display link of the canvas), and
  not with the transaction which moves the view (see "Drawn by the GPU": a
  flicker);
* `TEXMACS_NS_WHEEL=native`: the wheel scrolls as `NSScrollView` does (a
  line of 10 points per notch), not as the Qt port;
* `TEXMACS_NS_GLYPH_BOLD=<pixels>`: how much bolder the outlines are made
  (they are stroked too, that wide), instead of the preference
  `gpu glyph boldness` (0.22 by default: the weight of the bitmaps of
  `shrink`, which thickens their strokes, and of the Qt port; 0 is the
  outline as it is, lighter);
* `TEXMACS_NS_DEBUG_RED=1`: when the backing store moves (scrolling), the
  parts which it does not keep are red until they are repainted;
* `TEXMACS_NS_DEBUG_DRAW=1`: the rectangles redrawn by the canvas are
  printed (the snapshots redraw everything, and do not show what is on
  screen; other programs cannot capture the windows of TeXmacs), and the
  latency of the wheel can be read: `WHEEL event <t> now <t>` when a wheel
  event was made and when the canvas handled it, `SURFACE <t> wait <ms>`
  when the contents of the layer were set (after a wait for the GPU),
  `COMMIT <t>` when the transaction was committed and `SHOWN <t>` when the
  compositor let go of the frame before, that is, once the new one is on
  the screen (all times in ms of `CACurrentMediaTime`, the clock of the
  events; see "Drawn by the GPU");
* `TEXMACS_NS_WINDOW_TEST=<steps>`: after 4 seconds, the steps separated
  by `;`, one per second, on the windows: the close and full screen buttons,
  moves and sizes, a window becoming main, the menu bar and the last pop-up
  menu printed, the tracking of the menu bar, the buttons with a menu of
  the dialogs, the rows of the lists, the combo boxes, Scheme expressions
  (the list is at the end of `ns_tm_widget.mm`).

For example, to check the result:

```sh
TEXMACS_NS_CLICK=30,113 TEXMACS_NS_TYPE='X' texmacs.bin -x \
  '(delayed (:pause 5000) (display* (buffer-get-body (current-buffer))) (quit-TeXmacs))'
```

### Headless and LaunchServices

A headless process run from the executable of the bundle (`texmacs --mcp`
started by the Claude app) is a running instance of the application for
LaunchServices (type `BackgroundOnly` in `lsappinfo`), which may give it
the documents opened in the Finder and the reopen, even while a TeXmacs
with an interface runs (#891). It does not open them (nobody would see
them): it hands them over to a new instance with an interface
(`NSWorkspace`, `createsNewApplicationInstance`; not the running one,
which LaunchServices does not let us choose, and an Apple event to
another process needs the permission to control it); out of a bundle
they are refused, with a line on the terminal (`mcp.log` for the MCP
server). The test aids are `TEXMACS_NS_OPEN` and `TEXMACS_NS_HAND_OVER`
(above).

### Benchmark

```sh
HOME=<test home> TEXMACS_PATH=$PWD/TeXmacs TEXMACS_NS_BENCH=1 \
  [TEXMACS_NS_GLYPHS=bitmap] TeXmacs/bin/texmacs.bin TeXmacs/doc/main/faq/faq.en.tm
```

For each phase, in ms a step: the time of a step (mean, median, worst);
in it, what the canvas spent drawing into its backing store (`paint`:
TeXmacs and the renderer), showing it (`display`), moving it (`move`), and
all it did (`canvas`: the three and the checks of its size); and the
Mpixels drawn a step. The rest of a step is the update of TeXmacs (at a zoom,
mostly typesetting) and the moves of the backing store. `retina_factor`
is that of the main screen when TeXmacs starts (2 on a Retina screen, 1 on
most external ones): for runs which compare, put `("retina-factor" "on")`
(or `"off"`) in `.TeXmacs/system/preferences.scm` of the test home.

Results (2026-10-05, Apple M4, the FAQ, a canvas of 1000x641 points,
retina_factor 2, outline glyphs vs bitmap glyphs, ms):

| phase | outline: step | paint | bitmap: step | paint |
|---|---|---|---|---|
| repaint at zoom 1 (1.9 Mpixels) | 4.1 | 4.0 | 4.2 | 4.0 |
| scroll at zoom 1 | 1.7 | 0.4 | 1.8 | 0.5 |
| zoom to 2 (new glyphs) | 52 | 6.4 | 70 | 22.7 |
| repaint at zoom 2 (2.6 Mpixels) | 4.5 | 4.4 | 5.0 | 4.8 |
| zoom to 0.75 (new glyphs) | 57 | 6.8 | 62 | 10.4 |
| repaint at zoom 0.75 | 4.1 | 3.9 | 3.8 | 3.7 |

Once the glyphs are cached, both draw a screen in the same time (the
images of the glyphs are the same size); the outlines make the new glyphs
of a zoom three times cheaper than `shrink` at zoom 2. With retina_factor 1
(0.5 Mpixels) a repaint is 1.4-1.6 ms and a scroll 0.6 ms.

The backing store wraps around in both directions (`cring`, `ring` in
`ns_simple_widget_rep`): a scroll changes where the view starts in it and
paints the strips uncovered, where it used to make a new backing store and
copy the old one into it at each step (`move` about 1 ms of a step of 1.6
ms at retina_factor 2; moving the pixels in place with `memmove` costs as
much). The canvas paints, and the view draws, in up to four pieces where it
wraps; `unroll_backing_store` puts the pixels back in order (before a
resize, and for `backing.png`). The view draws the backing store through a
`CGImage` which reads its pixels where they are: drawing the
`NSBitmapImageRep` made its memory copy on write, so that the first change
of each page after it was shown copied the page (0.7 ms for the columns of
a horizontal step, which touch all the pages; a part of each repaint too).

A step, before and after (ms; horizontal: a window of 600x700 points at
zoom 2):

| | retina_factor 2 | retina_factor 1 |
|---|---|---|
| vertical scroll | 1.5-2.0 -> 0.5-0.6 | 0.55-0.6 -> 0.4-0.5 |
| horizontal scroll | 1.1-1.3 -> 0.3-0.5 | 0.45 -> 0.3 |
| repaint, 1.3 Mpixels | 2.9 -> 2.0 | |

The windows of each step of `TEXMACS_NS_SCROLL` (steps of 40 and of 13.5
points, both factors) and the backing stores are the same as before, to
the pixel; after scrolls down, right, up and left (`down`, `right`), the
window is the same as after a repaint (but for the scroll bars, which
fade).

### What was done

* **Widget layer** (the 2018 refactoring, completed on the model of Qt):
  `ns_widget.mm` holds the factories and the base, window, popup and view
  widgets; the main window is in `ns_tm_widget.mm`; `ns_ui_element.mm`
  builds menu items (menus and icon bars) and views (dialogs);
  `ns_menu.mm` has the Objective-C menu classes and `ns_menu_rep` (popup
  menus); `ns_dialogues.mm` implements the file chooser, questions and
  input dialogs, line inputs (as `QTMLineEdit`), the embedded editor, the
  color picker and the printer.
* **Event loop** (`ns_gui.mm`): queued keyboard, mouse, resize and command
  events and the update cycle of `qt_gui.cpp`, with an NSTimer and
  `[NSApp run]`.
* **Canvas** (`ns_simple_widget.mm`, `TMView.mm`): a document view in the
  scroll view, and the canvas which follows its visible part, with a
  backing store of that size (as in Qt); scrolling repaints at once, and
  the backing store only moves by what it copies (also when the scale of
  the screen differs from `retina_factor`); only the canvases of a visible
  window are repainted (as `isVisible` in Qt); mouse state as in Qt; input
  methods (`NSTextInputClient`); gestures; drops.
* **Renderer**: clipping as `QPainter::setClipRect` (the graphics state is
  restored before each new clipping), the glyphs in the color of the pen
  (and text with a pattern, as `draw_bis`), pictures and the picture
  renderer, patterns (cached as in Qt, at the size asked for), effects,
  arcs, shadows drawing in the context of their master (which they do not
  end when they are deleted).
  The glyphs of the fonts with a file (what FreeType reads: TrueType,
  OpenType, Type 1) are drawn from their outlines (`tt_glyph_outline`),
  filled by Core Graphics with its antialiasing into images cached as the
  bitmaps were (one per glyph, size and color), at the place of the bitmaps
  to the pixel; the other glyphs (TeX's bitmap fonts, patterns) keep the
  bitmaps made by `shrink`, which are a little bolder. Checked against the
  bitmaps (`TEXMACS_NS_GLYPHS=bitmap`) on a help page and on
  `examples/texts/{bracket,root,greek,bigtable,roman-sup}-test.tm` (big
  delimiters made of pieces, roots, Greek, a big table, STIX and Termes):
  the glyphs are at the same place to the pixel, at most 1% of the pixels
  differ by more than a quarter, with 1-12% less ink.
* **Generic code**: `AQUATEXMACS` is treated as Qt where the generic code
  has Qt specific parts (delayed commands, native pictures, drops, bitmap
  exports, texmacs output widgets, the repainting and the mouse of the
  editor); `exec_pending_commands` (needed by the sockets, for a server in
  the same process) runs the delayed commands, in `ns_gui.mm`.
* **Strings**: the labels and the inputs are in the cork encoding (converted
  once); the names of files may be in cork (drops, as in Qt) or UTF-8 (the
  file chooser, the files given by macOS): `to_nsstring_utf8` keeps a
  string which looks like UTF-8, as `to_qstring` does.

### Failures made visible (#621)

* the conversions of strings (`to_nsstring`, `to_nsstring_utf8`,
  `from_nsstring`, `from_nsstring_utf8` in `ns_utilities.mm`) print a
  warning on the channel `debug-aqua` when they fail or when `to_nsstring`
  takes its fallback (a string in the cork encoding where UTF-8 is
  expected: its caller should use `to_label` or `to_nsstring_utf8`), with
  the string (escaped) and the function which called it; once for each
  string, at most 50;
* the entry points from AppKit into TeXmacs catch the exceptions,
  Objective-C (`NSException`) and C++ (the `ASSERT`s and `FAILED`s), and
  report them as errors (`failed-error`, with the backtrace of the
  exception): `NS_ENTRY_BEGIN` and `NS_ENTRY_END (where)` of
  `ns_utilities.h`, in `sendEvent:` of `TMApplication` (the application:
  keys, mouse, menus, the actions of the controls, the delegates of the
  windows, drag and drop), the update timer (`TMUpdateHelper`, which then
  updates again 100 ms later), the presentation of the canvases drawn by
  the GPU, the actions of the menu items and of the buttons, the delegate
  of the application; an error in a delayed command is reported and the
  other delayed commands still run. The same exception again is only
  counted (reported at its 10th, 100th... time). Also the entry points
  which do not come within an event: the display (`drawRect:` of the
  canvas), the layouts (`resizeWithOldSuperviewSize:`,
  `intrinsicContentSize`, the notifications of the frames and of the
  scrolling, `TMWidgetHelper`), the notifications of the windows (key,
  main, full screen, moves and sizes, `windowShouldClose:`), which also
  come while a window is being destroyed (`orderOut:` in
  `~ns_window_widget_rep`, where an exception would have ended TeXmacs:
  destructors are `noexcept`), the drops from other applications, the
  text of the input methods, the monitor of the pop-up windows, the
  delayed calls (`performSelector:afterDelay:`), the change of the
  appearance (KVO), the lazy images of the menu items, the delegates of
  the lists, trees and text fields, and the timers of the test aids
  (`TEXMACS_NS_*`, the scripted tests);
* an editor typeset again from scratch at least 20 times in a row, during
  more than 5 seconds, without any key or mouse event, gets a warning
  (`std-warning`, once for each editor, from `apply_changes` in
  `edit_interface.cpp`, for every interface) with the document, the
  variables of its initial environment which changed, the size of its
  canvas and its zoom (#620);
* the sizes, positions and lengths computed by TeXmacs which reach AppKit
  go through `ns_safe_size`, `ns_safe_point`, `ns_safe_rect`,
  `ns_safe_length` (or `ns_fix_size`, `ns_fix_point`, `ns_utilities.h`):
  not a number (AppKit raises), negative or beyond a bound (10^7 points,
  10^5 for the windows) is replaced by 0 or the bound, with a warning on
  `debug-aqua` once for each place. They guard the windows and the pop-up
  windows (`SLOT_SIZE`, `SLOT_POSITION`), the frames of the canvas and of
  its document view, the size hints, and the constants of the constraints
  of the glues, the resize widgets, the fields and the pop-up buttons;
  `ns_decode_length` reports bad lengths too. The document view of an
  editor is cut at that bound (10^7 points) silently for the embedded
  widgets with infinite extents; a document taller than that (about 7000
  A4 pages at a zoom of 100%, 280 at 2500%) gets a `std-warning` once for
  each editor, since its end cannot be shown (the canvas, which follows
  the visible part, is bound to it too). Before #661 the frame was cut
  at 5*10^6 points without a word; checked up to 10^7 points with
  `TEXMACS_NS_WINDOW_TEST=scroll` (the sizes of the documents and their
  visible parts) and `TEXMACS_NS_SNAPSHOT`: the end is reached by
  `go-end` and drawn. The window of an embedded editor (a console)
  answers the queries of the bars and of the prompt (`false`), as in Qt:
  the menus built while it was the current editor failed on
  `visible-header?` (#661). The titles and labels need
  no check: `to_nsstring`, `to_nsstring_utf8` and `to_label` never return
  `nil`. An icon which is not found (`to_nsimage`, a button or an item
  without its picture) is reported once on `debug-aqua`;
* `gui_set_next_window_without_focus` (a console which opens by itself): the
  window is shown by `orderFront:`, not `makeKeyAndOrderFront:`. Its canvas
  takes the first responder of its window, but gets the focus, and its editor
  becomes the current one, only when the window becomes the key window
  (`windowDidBecomeKey:` of `TMView`), by a click for instance (#679);
* `tests/cocoa/check.sh` checks a French dialog title (#468), the close
  of the console with several tabs (#619) and an idle console (#620); it
  runs on the Cocoa disk image in `upsilon-macos.yml`.

### Teardown review (#621)

The files of `Plugins/NS` are compiled without ARC (`cocoa_mm_obj` in
`src/Makefile.in`; only `gpu_backend_metal.mm` has `-fobjc-arc`), so that
their `retain`/`release` were reviewed with the observers, delegates,
timers and delayed calls, as of 2026-10-30:
* the observers of the notification center are removed in `dealloc`
  (`TMView`, `TMDocView`, `TMRefreshView`, `TMMenuHelper`) or in the
  destructor of the widget (`TMWidgetHelper`); the KVO observer of the
  appearance and the helpers of the tests live as long as TeXmacs;
* the delegates and data sources are cleared (`setDelegate: nil`: the
  windows, the save panels, `TMLazyMenu`) or are associated objects of
  their view, which outlive its `dealloc`; the pointers from AppKit
  objects to the C++ widgets (`wid`) are cleared by the destructors of
  the widgets, and the methods check them;
* the timers and display links of the GPU canvases are invalidated by
  `stop`; the delayed calls retain their target and check its widget;
  the pending `dropDefaultSize` is cancelled in `dealloc`;
* fixed: the pop-up window, whose quit command (from the monitor of the
  events) may delete its widget and release it, stays until the end of the
  event; the text field of an input widget shown twice was forgotten by
  the widget when the helper of the first field was released (the helper
  now clears only its own field); the presentation of a GPU canvas whose
  widget was deleted by the error being reported no longer uses it.

### Known gaps

* as in the Qt interface: no ink widget, no empty widget, no mouse pointer
  shapes, no proposals in the color picker;
* not tested with real hardware: printing on a printer, a real input method
  (Japanese, Chinese: the keys were tested with marked text made by the
  tests), a real click in the menu bar while the menus change, help balloons triggered by hovering (the tooltip
  windows themselves work), trackpad gestures other than scrolling (which
  was used on a trackpad);
* the bottom and extra tools have no handle (their contents have a fixed
  height, without a scroll view);
* Option with a letter is decided when the key is pressed (`A-<letter>` if
  it is bound), where Qt lets the kernel decide (its fallback to the
  composed character, in `edit_keyboard.cpp` and `tm_config.cpp`, is only
  compiled for Qt);
* tree views ignore their roles; the XPM icons without a PNG equivalent
  lose their transparency; shadows with their own context are not copied
  back (they always share the context of their master here).

## PDF

The PDF is written by TeXmacs itself, with PDFHummus (`src/Plugins/Pdf`,
`PDF_RENDERER`), as in the Qt interface: the exports, and the printing,
which gives that PDF to the print panel of the system (PDFKit), with no
Ghostscript, which is not in the application. Configure enables it for
Qt and Cocoa (`misc/m4/hummus.m4`) when it finds `png.h` and libpng: with
Homebrew, pass `CPPFLAGS=-I/opt/homebrew/include LDFLAGS=-L/opt/homebrew/lib`
to configure (build-ns-app.sh passes the prefix of the dependencies). The
parts of the renderer which used Qt (the tiles of the patterns and their
pixels, the pictures drawn) go through the pictures of the interface
(`load_picture`, `save_picture`) when Qt is not there. Without MuPDF, the
Cocoa interface has no other writer of PDF (see docs/build-and-debug.md).

## Drawn by the GPU

With Metal (`USE_METAL`, on by default on macOS; `--with-metal=no` leaves
it out) the canvases are drawn by the GPU renderer of the Vue port
(`src/Plugins/Vue/vue_gpu.cpp` and its Metal backend
`gpu_backend_metal.mm`, compiled into the Cocoa port too), unless
`TEXMACS_NS_GPU=0`. The backing store of a canvas is then a texture
(`gpu_store`, `gpu_backing_picture`) drawn by `gpu_renderer_rep` (glyphs
from the atlas, the same glyph settings as the Vue port, vector shapes by
Core Graphics over their box), instead of the bitmap drawn by
`ns_renderer_rep`; a scroll copies it, shifted (`gpu_translate_picture`:
`ring` and `cring` stay 0), a resize makes a new one, painted again. It is
copied into the layer of the view (made by name, so that a build without
Metal needs no QuartzCore) scaled when the pixels of the screen are not
those of the store. Without MuPDF (the Cocoa port has none) the pictures and the
patterns reach their textures through the pixels of the pictures, and Slug
and the glyphs of MuPDF are not available. The snapshots draw the views,
which do not show the layer: the store is read back and drawn where the
canvas is (`ns_draw_gpu_canvases`).

**Presented as IOSurfaces (#988).** The view hosts a plain `CALayer`
(`gpu_new_layer`), and every repaint (a scroll, typing, a selection) is
shown at once (`show_gpu_store`, `present_gpu_store`, `gpu_show_picture`):
the store is copied into the next IOSurface of the canvas (a texture of
Metal made on it, `newTextureWithDescriptor:iosurface:plane:`), the main
thread waits for the GPU to be done with it (`waitUntilCompleted`, 0.3 to
0.6 ms for a window of 2000 x 1600 pixels on an Apple M4), and the surface
becomes the `contents` of the layer, in the Core Animation transaction of
the thread: that of the event, which for a scroll also moves the view
(`-[TMDocView scrolled:]`), so that the move and the new pixels are shown
together, with no flicker (#971). As `QCALayerBackingStore::flush` of Qt 6,
the window is then marked as needing display, so that the transaction is
committed with its display cycle. This is how the Qt port presents, and
what made its wheel scroll with less lag: before, the frames were Metal
drawables, of which a layer has three, given back by the compositor about
once a refresh. More presents than refreshes blocked in `nextDrawable`, so
the repaints were presented by a display link (`TMGpuPresenter`) at the
next refresh, and only the frame of a scroll with the transaction
(`presentsWithTransaction`), at most once per 0.9 refresh period: the
frames of a fast wheel reached the screen at once or one to three
refreshes later, alternately, which showed as judder.

The surfaces of a layer are a ring kept by the Metal backend
(`metal_backend::take_surface`, `present_surface`; see the comment
"Presenting by IOSurfaces" in `gpu_backend_metal.mm`). A frame goes to a
surface which is neither shown nor still held by the compositor
(`IOSurfaceIsInUse`; the surface shown has a use count of ours, as in Qt,
and the one it replaced keeps it until the transaction is committed, by a
completion block, which also releases the surfaces replaced before it: two
repaints in one pass of the run loop do not draw into what the compositor
still shows),
another one is allocated when all of them are in use (up to eight), and the
free ones beyond three are released, so that nothing waits for the screen.
The surfaces are BGRA8, premultiplied, in sRGB (as the `CAMetalLayer` was),
of the pixels of the view on its screen (`backingScaleFactor`): the store is
scaled into them when the two differ (a retina_factor of 1 on a Retina
screen), the surface being cleared first, since a scaled copy is composed
over it. A change of size or of screen allocates surfaces of the new size
(the one shown stays until replaced); occluded windows present as the
others, which no longer blocks anything. The snapshots still read the store
back. A canvas which is deleted releases its surfaces (`gpu_forget_layer`).
**The pixels of a canvas follow its screen (#989).** Each canvas has its
own factor, the pixels of its store per point (`ns_simple_widget_rep::
factor`): that of the screen of its window (`backingScaleFactor`, 1 or 2,
`canvas_factor`). When the window goes to a screen of another scale
(`-[TMView viewDidChangeBackingProperties]`, which asks for an update only
when the factor changes), the next repaint makes a new store at the new
factor and paints all of it (`set_factor`), so a window
dragged from a Retina screen to a screen of 1x and back is drawn at the
pixels of each screen, never scaled; two windows on two screens each have
theirs. The global `retina_factor`, which the renderers (their zoom), the
pictures (their cache) and the editor read, is set to the factor of a
canvas while it is painted, with the shared renderer `the_ns_renderer`
reset to it (`ns_canvas_scope`, in `repaint_invalid_regions` and, at the
default, `impress`); the rectangles which the editor invalidates are turned
into the pixels of the store from the factor of the canvas alone
(`ns_store_pixels`), not from the state of the shared renderer. Otherwise
the global is the default: the largest scale of the screens (of those
attached at the start; the windowless canvases and `impress` take those
attached now), for the canvases in no window, the images of the widgets,
Scheme (`get-retina-factor`) and headless runs. It was taken once from `[NSScreen mainScreen]`, the screen of
the window with the keyboard focus, so that TeXmacs started from a terminal
on a screen of 1x drew all its canvases at 1x, scaled up and blurred on the
Retina screen; a store of 2x shown on a screen of 1x, the other way, is
filtered down, which greys the lines of one pixel and softens the glyphs.
`-retina`, `-no-retina`, `TEXMACS_RETINA` and the preference `retina-factor`
fix the factor of all the canvases, as before. `TEXMACS_NS_DEBUG_DRAW`
prints the changes of factor (`CANVAS <p> factor 1 -> 2`), those of the
backing scale of a window (`CANVAS backing 2.0`), the pixels of a store and
of the screen when they change (`CANVAS <p> store ... (scaled up)` when the
store has fewer), and the scale and bounds of the layer in the `SURFACE`
lines.
Should three IOSurfaces in a row fail to be made, TeXmacs says so and goes
back to the drawables (`metal_backend::surface_failed`; the layer of a
canvas is replaced by a `CAMetalLayer`; a frame which could not be shown is
tried again by the display link, a few times).

`TEXMACS_NS_PRESENT=metal` goes back to the drawables: the view hosts a
`CAMetalLayer`, and a repaint only marks the canvas (`show_gpu_store`): its
`TMGpuPresenter`, woken up, copies the store into the layer and presents it
at the next refresh of the screen (`present_gpu_store`), then sleeps until
the next mark. It is driven by a `CADisplayLink` of the view (macOS 14,
made through AppKit, so that QuartzCore is not linked to), which follows
the refreshes of its screen, or else by a timer at 120 Hz. A scroll marks
the canvas (`gpu_sync`), and its next frame, the one of the update which
`scrolled:` forces or, for a scroll made by an update (the cursor kept
visible), the one which ends that update, is presented at once with the
transaction (`metal_backend::present_in_transaction`:
`presentsWithTransaction`, the commands committed and scheduled, the
drawable presented by the main thread), at most one a refresh of the
screen (0.9 of `minimumRefreshInterval` of its `NSScreen`, a frame closer
to the last one goes to the link); the mark is used up by that frame; the
property is cleared by the next present of the link.
`TEXMACS_NS_SCROLL_SYNC=0` turns that off; with the IOSurfaces, it sends
the frame of a scroll to the display link instead of the transaction (a
flicker, to compare).

`TEXMACS_NS_DEBUG_DRAW=1` prints the times of a wheel event and of its
frame (`WHEEL`, `SURFACE`, `COMMIT`, `SHOWN`, see above): the latency from
the event to the screen is about `SHOWN` minus the `event` time of the
`WHEEL` line before it. `tests/Plugins/MacOS/gpu_present_test.cpp` checks
the ring without a window (`make -C tests`): the layer drawn by Core
Animation (`renderInContext`) shows the store the right way up, scaled,
from two surfaces in a burst, and a present of 2000 x 1600 pixels takes
less than a millisecond.

`TEXMACS_NS_BENCH=1` on the FAQ (Apple M4, retina_factor 2, ms a step;
two runs of each):

| phase | Core Graphics: step | paint | GPU: step | paint |
|---|---|---|---|---|
| repaint at zoom 1 | 4.7 | 4.5 | 0.29-0.31 | 0.24 |
| scroll | 0.6-0.7 | 0.36 | 0.25-0.27 | 0.08 |
| repaint at zoom 0.75 | 3.4-3.6 | 3.3-3.4 | 0.50-0.52 | 0.43 |
| zoom (new glyphs) | 51-56 | 6.6-7.4 | 47-52 | 3.5-4.8 |

The worst step of a repaint or a scroll is 1.1 ms (98 ms when presented at
each repaint). In a run of 70 repaints and scrolls the store was presented
12 times, 8 ms apart (the refreshes at 120 Hz), a present taking 0.3 ms.
(These numbers are those of the drawables, `TEXMACS_NS_PRESENT=metal`: with
the IOSurfaces every repaint presents, adding 0.3 to 0.6 ms to its step;
the bench is still to be run with them, on a screen.)
The first repaint after the start takes some 13 ms (the first textures
and glyphs). The shaders are compiled in the background from the start of
the GUI (`vue_gpu_warm_up`): when Metal has not cached them (the first
start after an update) they take 150 to 300 ms, which the main thread no
longer waits for. The store of a canvas is transparent until painted, as the
bitmap was (`gpu_backing_picture (w, h, true)`: the background of the
window shows where TeXmacs does not paint; the editors of the Vue port
start opaque white).

## Packaging

```sh
cd src
packages/macos/build-ns-app.sh --guile-config <guile-config of Guile 1.8> [--dmg] [--sign IDENTITY]
```

configures (`--with-gui=cocoa`, which does not link X11; the default
`guile-config` is usually not Guile 1.8, so give it),
builds, and makes `../distr/TeXmacs.app` with `make MACOS_BUNDLE`; with
`--dmg`, `make MACOS_PACKAGE` then makes `../distr/macos/TeXmacs-<version>.dmg`
(and removes the application, as for the Qt version). The libraries which
do not come with macOS (with the configuration here: Guile, FreeType, GMP,
libltdl, libintl, libpng) are copied in `Contents/Resources/lib` and relinked by `bundle-libs.sh` (now
also from `/opt/homebrew`); they are signed one by one, and the application
is signed with the identity given, or ad hoc (an application which is
signed ad hoc and not notarized opens on the machine where it was built,
but Gatekeeper rejects it elsewhere). The script checks the signature, the
`Info.plist` and that no library outside the application is used.

Checked: the application, copied elsewhere and started with an empty
environment or with `open`, finds its files in the bundle and edits
documents.

### Older versions of macOS, both architectures

The libraries of Homebrew are built for the version of macOS where they are
installed (and so is an application which uses them). For a version of macOS
which runs on other machines:

```sh
cd src
packages/macos/build-deps.sh ~/tm-deps-arm64 arm64 12.0
packages/macos/build-deps.sh ~/tm-deps-x86_64 x86_64 12.0     # under Rosetta
packages/macos/build-ns-app.sh --deps ~/tm-deps-arm64 --arch arm64 --min-macos 12.0
```

`build-deps.sh` builds GMP, libltdl, libpng, FreeType and Guile 1.8.8 from
their sources, as static libraries for this architecture and version of
macOS (with the parts `vue`, SDL3, MuPDF and ThorVG for the Vue port, and
`tls`, Nettle and GnuTLS: the connections to the TeXmacs servers, such as
cloud.texmacs.org, which `build-ns-app.sh` enables with `--with-gnutls`
when the libraries have GnuTLS; the CI builds `vue,tls`); `build-ns-app.sh --deps` then builds with them only (not with
Homebrew: its `PATH` and `pkg-config` exclude it), with
`MACOSX_DEPLOYMENT_TARGET` and `--with-osx` (hence `LSMinimumSystemVersion`)
set to the version. x86_64 on Apple silicon is built under Rosetta (both
scripts run themselves again with `arch -x86_64`). With the application
made for each architecture (from the same sources, in two copies of them),
`packages/macos/merge-universal.sh ARM64.app X86_64.app OUT.app [OUT.dmg]`
makes one of both with `lipo`, signs it again, and makes its disk image.
`packages/macos/check-app.sh` (run by both) checks the signature, and that
every program and library of the application, for each architecture, only
uses the libraries of macOS and its own (the references `@rpath`,
`@loader_path` and `@executable_path` must lead to files of the
application, and no library path leads outside), and does not need a
version of macOS after `LSMinimumSystemVersion`; for an application made for
an older macOS (`--deps`, `merge-universal.sh`), the main program must be
linked against an SDK newer than that version (#662). The sources of the
libraries are checked with their SHA-256 (in `build-deps.sh`).

The version is 13.0 in CI (12.0 is the default of `--min-macos`). The
sources compile down to 10.13 (the oldest target of the current Xcode) for x86_64, except for a few calls, all in the
tool bars: `separatorColor` and `controlAccentColor` (10.14) and the symbol
images (11.0), which would need `@available`.

### Continuous integration

`.github/workflows/upsilon-macos.yml` (GitHub Actions, macOS 15 runners) does
the above: a job per architecture builds the libraries (cached, until
`build-deps.sh` changes) and the application, and a last job merges them
into `TeXmacs-<version>-<gui>-universal.dmg`, then starts the application of the
disk image with each architecture (x86_64 under Rosetta), a test home,
`TEXMACS_NS_SNAPSHOT` and the document `packages/macos/ci-colors.tm` (big
red text) on the command line: the run fails unless a window shows the red
text (`packages/macos/png-has-red.py`). The disk
image and the snapshots are artifacts of the run. The disk image is signed
ad hoc: after installing it elsewhere, `xattr -dr com.apple.quarantine
"/Applications/TeXmacs Upsilon.app"`. It runs on the branch `upsilon_ci`,
which publishes, or by hand on any branch, which does not:

```sh
git push origin upsilon_texmacs:upsilon_ci
gh workflow run upsilon-macos.yml --ref <branch>
```

or by hand from the Actions tab.

## Next steps

1. Use it with real input and hardware: input methods, the contextual
   menu, drag selection, gestures, full screen, printing, several windows
   and screens.
2. Notarization of the application, for distribution.

(Done: the bundled GNUstep AutoLayout was removed, the views use
`NSStackView` and `NSGridView`; the deprecated AppKit constants were
replaced; the unused `NSToolbar` of the main window was removed.)
