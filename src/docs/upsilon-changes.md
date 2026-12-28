# TeXmacs Upsilon: recent changes

The changes and revisions of [TeXmacs Upsilon](../../README.md), the newest
first: what was added, what was fixed, and what changed in the builds. Items
which concern only the desktop applications or only the browser version say
so; the others concern both. This page is also on the site, at
**<https://mgubi.github.io/texmacs/changes.html>**, next to the
[latest builds](https://mgubi.github.io/texmacs/), the
[features in pictures](https://mgubi.github.io/texmacs/features.html) and
[TeXmacs in the browser](https://mgubi.github.io/texmacs/texmacs.html). The commits of the
branch [`upsilon_texmacs`](https://github.com/mgubi/texmacs/commits/upsilon_texmacs)
have the details, and the problems go to the
[issues of the repository](https://github.com/mgubi/texmacs/issues).

## 28 December 2026

- **The Windows Qt package is built in the UCRT64 environment of MSYS2** (on
  the Universal C Runtime of Windows): MSYS2 no longer has Qt 6 for MINGW64,
  where it was built before, so the package could not be built any more.

## 27 December 2026

- **Help > AI agents tells how to connect Codex** (`codex mcp add`, or
  `~/.codex/config.toml` with longer timeouts for the first start and for
  `check`, `render`, `export`), next to Claude Code and Claude Desktop.

## 24 December 2026

- **AI agents can check, see and export documents, and are told what you change**
  (`texmacs --mcp`, desktop applications; steps 5 and 6 of the
  [MCP server design](https://github.com/mgubi/texmacs/wiki/MCP-server-design)).
  New tools: `check` typesets the document in the agent's TeXmacs and lists its
  problems (references to missing labels, labels defined twice, citations missing
  from the bibliography and whether they are in its `.bib` file, undefined tags,
  wrong numbers of arguments, broken tables, missing images and included files, the
  warnings of the typesetter), each with the handle of its block; `render` gives a
  PNG image of a page as it prints, or of one node (a formula, a figure) typeset in
  the style of the document; `export` writes PDF, LaTeX, HTML or Markdown (inside
  `TEXMACS_MCP_ROOTS`, never through a symbolic link; a PDF replaces an existing file
  only with `overwrite`, never the file of an open document; LaTeX, HTML and Markdown,
  which write images and other files next to their file, go into a new folder, made
  by the export; not offered with `TEXMACS_MCP_READONLY`). None of them changes
  the document. The content an agent writes may no longer name files with a `*` (a
  pattern for TeXmacs, which could reach files outside the roots), and the `.bib`
  file of a bibliography (also `bibliography*`) is checked by its full name; the style
  of a bibliography is a plain name. The LaTeX export writes the `.csl` file of a CSL
  style next to the `.tex` file only for a plain style name (a document with
  `csl-../x` no longer writes `x.csl` in another folder). `get_changes` tells what changed since a hash of an earlier answer,
  block by block, and who changed it (the agent, or others); the note "the document
  changed" names it. The open documents are MCP resources
  (`texmacs://document/d1`): an agent can read their text and subscribe to them, and
  is notified (`notifications/resources/updated`) when the person changes one. Help >
  AI agents and [mcp-server.md](mcp-server.md) describe them; tests in `tests/mcp`
  (`view`, `changes`).

## 23 December 2026

- **The previews of the navigation panel** (View > Navigation panel,
  Equations and Environments; desktop applications): smaller, with a small
  header in a sans serif font which goes to the item, the formulas
  centered, in the colors of the document: a document shown dark (in the
  Dark mode theme, or in the Plain theme on a dark interface) has dark
  previews, and the page of the previews takes the width of the panel. A
  click on the formula of an equation with a label inserts a reference to
  it at the cursor of the document (`eqref`, `\eqref{...}` in LaTeX), a
  click on the text of a theorem, a lemma... with a label a reference to
  it (`reference`, `\ref{...}`); a click on an item without a label goes
  to it, as a click on its header.
  In Contents and the other lists, the item of the cursor is on a
  background, not only in bold.
- **No ghosts or lines when a preview or a field is scrolled** (Cocoa,
  drawn by the GPU): the strip which a small step of a trackpad uncovers,
  one or two rows of pixels, lost its edge rows when it was repainted, and
  they kept the picture of an earlier scroll: dotted remains of the lines
  of text, or thin lines across the previews of the navigation panel. The
  rows beside the strip are repainted too, and what a scroll uncovers is
  cleared first (Cocoa and Vue).
- **macOS: an application made with the libraries of Homebrew**
  (`packages/macos/build-ns-app.sh` without `--deps`): the libraries found
  by a relative rpath (`@loader_path`, libbrotli of Homebrew) are bundled
  too, and named as the other bundled ones.

- **A document in the Plain theme is dark on a dark interface** (desktop
  applications): while the interface is dark (View > Preferences, or the
  appearance of the system), a document whose theme is Plain (Document >
  Theme) is shown in the Dark mode theme, without any change of the
  document: it is saved, printed and exported in its own style, and it is
  white again on a light interface. Slideshows and posters, and the
  documents with a theme of their own, are not changed. Document > Theme >
  "Plain is dark on a dark interface" (on by default) turns it off, so that
  Plain stays white.
- **The balloons in a document stay while the mouse is on them** (the
  previews of the references of the package preview-ref, and the other
  balloons of the mouse): a balloon could close a moment after it opened,
  more often with the navigation panel open. Whether the cursor had moved,
  which closes the balloons, was decided from the cursor of the last
  editor updated, of any window: the update of another editor (the
  balloon itself, the previews of the navigation panel) looked like a
  move.
- **The navigation panel in the Cocoa application** (View > Navigation
  panel): the tabs (Contents, Equations, Environments, Figures, Labels)
  stay at the top of the panel, and only the list below them scrolls: the
  list, or the typeset previews of the equations and the environments,
  takes the height of the window, where the whole panel used to scroll
  away with a long list, and the previews stopped at a fixed height. The
  tabs are the segmented control of macOS, and the entries of the lists
  are plain lines, highlighted under the mouse, cut with an ellipsis when
  they are long, rather than rounded push buttons of every width; the
  panel keeps the same width on every tab. More generally, in the Cocoa
  application a button of a dialog or a tool is a push button only when it
  is an explicit one (`explicit-buttons`, the bottom buttons of a dialog),
  as in the Qt interface; the others are flat. In all the interfaces, a
  side tool whose menu has a `class` (the active tab of `section-tabs`)
  was made again at each update of the menus, since the name of a class
  was compared as a procedure, a new one each time.

## 15 December 2026

- **Tab completion inside parentheses in a Scheme session, and the
  symbol under the cursor** ([#1100](https://github.com/mgubi/texmacs/issues/1100)):
  Tab after `(scheme-` in `(scheme-)` offered no completion. Since the
  Scheme code was ported to s7, the symbol under the cursor was cut at a
  wrong place when a delimiter (a parenthesis, a space) followed it, so
  that Tab on a symbol, the entries "Help with" and "Definition of" of the
  Scheme menu, and in developer mode Ctrl+F1 (Cmd+F1 on macOS, go to the
  definition) and Alt+F1 (help), failed or used a wrong word, in a Scheme
  session and in Scheme programs. The
  same port made a jump to a definition or to the API documentation,
  when the symbol was not found on its line, select a wrong piece near
  the start of the line instead of leaving the cursor where it was.
- **A part of a formula is pasted as a formula**
  ([#1099](https://github.com/mgubi/texmacs/issues/1099), the Vue interface
  and the browser version): copying `g(x)` out of `g(x)+1` and pasting it
  into a text gave the plain text `g(x)`, outside math mode. The copy came
  back from the clipboard of the system, whose TeXmacs format has the tree
  but not the mode it was copied in; TeXmacs now recognizes its own copy
  there (by the TeXmacs format and the process which copied), as the Qt and
  Cocoa interfaces do, and pastes the selection it kept, with its mode; as
  there, a text copied into a formula is refused ("invalid paste of text
  into a formula") rather than pasted as symbols. A copy exported as LaTeX,
  HTML or Markdown (Edit > Copy to) no longer offers its text as the TeXmacs
  format, which pasted `$\frac{a}{b}$` back as `$frac{a}{b}$`: it is pasted
  as the text it is.

## 11 December 2026

- **Windows: the outline of program code goes to its definitions, and a
  closed source file leaves its language server** (desktop applications on
  Windows): a click on an entry of the page of the outline (Focus >
  Outline) did nothing, and closing a source file left its document open
  on the language server and its coloured lines decorated. On macOS and
  Linux the click and the language server failed the same way for a file
  whose name has a colon. As in the navigation
  panel the day before, the buffer was found again from its name read as
  a URL in the syntax of Unix, where the drive of a Windows name
  (`C:\...`) separates a list. Every program which gets a buffer by its
  name (the outline, the language servers, the shared files, the views of
  parts) now finds it among the open buffers, with one shared function.
- **Big uplus** ([#1078](https://github.com/mgubi/texmacs/issues/1078)):
  `\biguplus` typed in a formula inserted a big operator which no font
  has, drawn as its name `<big-uplus-2>` with every font but STIX. It
  now inserts the big ⨄ of the Mathematical symbols menu (`pluscup`), and
  documents which have the former one draw it as that. The LaTeX import
  of `\biguplus` gave an unknown macro, and the export of the big ⨄ the
  small `\uplus`; both are `\biguplus` now.
- **SVG pictures: units of text and of dashes read as the renderer reads
  them**: in the Qt builds, labels in an SVG image whose
  `<tspan>`s are moved (gnuplot's superscripts) are placed by TeXmacs
  itself, which read `pt` as 4/3 of a pixel and `em` as the font size, where
  QtSvg reads `pt` as 1.25 pixels (as a pixel before Qt 6.2.1) and does
  not read `em`: in a figure with sizes in points, those labels came out
  larger than the others. They are now read as QtSvg reads them, a
  text sized in `em` is left to QtSvg, a text without a size takes the
  size of the font of the application (as QtSvg, not 16 pixels), and the
  `dx` and `dy` of a `<text>`, which QtSvg ignores, are ignored. In the browser version and with
  MuPDF, the dashes and the hatching that TeXmacs draws for MuPDF read
  `pt` as MuPDF does (one unit, not 4/3), so that a dashed shape is as
  large as a solid one.
- **The text of a PDF: wide braces, leadsto, the double-struck digits**
  ([#1082](https://github.com/mgubi/texmacs/issues/1082)): a wide brace
  of the Computer Modern fonts, and a long or extensible arrow built
  from slices of a glyph, read as dozens of junk characters (`z{|}` or
  U+FFFD, once per slice); they now read as one ⏞ or → (in
  Acrobat, MuPDF and the readers of the `/ActualText`). `<leadsto>` and
  `<nleqslant>` (and the other negations of no character of their own,
  when a font draws them with one glyph) read U+FFFD, now ↝ and ⩽̸; they
  are also exported so to HTML and plain text (the negations come back
  as themselves). The PDFs written without tagging gave the
  codes of the TeX fonts for the glyphs of no character, and the Type 3
  fonts (the fonts made by Metafont) theirs for all glyphs (`�quotes��`
  for “quotes” –); they now give their characters, or U+FFFD. The
  double-struck digits 0 and 3 to 9 were not drawn at all with the
  default fonts, whose bbm font has only 1 and 2, and now are; and the
  ligature ff of the font Almendra, whose glyph is an fh, drew `ofhice`
  for office: a font's ligature whose glyph is named after other letters
  is no longer used. Nor is U+FB05, the ligature of a long s and t, which
  TeXmacs took for one of f and t: "after" was drawn "aſter" with DejaVu,
  EB Garamond, Baskerville or Linux Libertine O.
## 11 December 2026

- **Chez Scheme: the plug-ins keep their own helpers** (builds with
  Chez): the Scheme modules of the plug-ins are loaded from their
  sources, where their private definitions were global, so that a plug-in
  replaced the helpers of the same name of another: once an R session was
  opened, the automatic indentation of Mathemagix followed the rules of R.
  A module loaded from its source, of a plug-in or of the user, now has an
  environment of its own, as a compiled module does, and as on the other
  builds: its private names, also those defined by its macros, by `eval`
  while it is loaded and by the files it loads, are its own.

## 10 December 2026

- **Windows: the navigation panel keeps its lists while one types**
  (desktop applications on Windows): with the panel shown (View >
  Navigation panel), each change of the document dropped the lists of the
  panel, which were then made again at once, without the pause which
  lets one type in a long document, and the panel was empty meanwhile.
  The panel looked for the windows of the buffer from its name read again
  as a URL in the syntax of Unix, where the drive of a Windows name
  (`C:\...`) is the separator of a list, and found none. It now finds the
  buffer among the open ones by its name.

## 9 December 2026

- **Chez Scheme: the navigation panel once the remote client is loaded**
  (builds with Chez): the navigation panel (View > Navigation panel) was
  not among the modules which the Chez build compiles, and was loaded from
  its source, where its own helpers are global: the file browser of the
  remote client, loaded after it, replaced one of them, and the lists of
  the panel then failed (and the other way round). The panel is now
  compiled with the other modules, and the regression suites fail when a
  module of `progs` is not.
- **A macro which calls itself: the same error on every system**: a
  macro which calls itself once, as `<assign|m|<macro|x|<m|<arg|x>>>>`, gave
  "macro nesting too deep" on macOS but "macro expansion too large" on
  Linux and Windows, where the stack let the evaluator go past the 20000
  applications of the budget of the runaway macros (7 December), and also
  on macOS as a block. A chain of applications nested in one another
  which reaches the budget now gives "macro nesting too deep" in place of
  its innermost application, as the guard of the stack does: the error is
  the same everywhere, and a macro which doubles still gives "macro
  expansion too large". The budget stops recursions where it did.

## 8 December 2026

- **Undo of the proposals of an agent, more cases followed**
  ([#957](https://github.com/mgubi/texmacs/issues/957)): in the propose
  mode, the host now knows each difference of a proposal by its identity
  (a note on it, which the copies kept by the history have), not by its
  content. A block of a resolved proposal edited in place (a word typed or
  deleted in it, a paste; not a selection made bold or italic) still
  stands for it: undoing that edit and then the resolution makes
  the proposal pending again (its markup stayed plain version markup). A
  difference corrected by hand is followed however often it is edited,
  and a Keep of a version made of a tag (which makes the paragraph again)
  no longer loses the other differences of a pending proposal.
  Known limits: after a redo, the outcome is still found from the
  proposal's block (a redo of the Keep of a corrected difference reads
  `resolved`), since telling a redone choice from a hand edit that gives
  the same document needs the history itself to keep the choice; and a
  pending difference cut and pasted or made italic by the person is a
  copy, no longer the proposal's: the undo of its resolution leaves the
  proposal accepted with the markup back as plain version markup, where
  it was pending again before.
- **No error lines on the terminal at a scan of the menus by macOS**
  ([#792](https://github.com/mgubi/texmacs/issues/792), Cocoa build,
  s7): when Spotlight computes the menus without opening them, the error
  of a menu still printed two lines of Scheme on the terminal
  (`TeXmacs] Guile error: ...` and `Error: ...`) before the one line which
  says that the error was caught. What Scheme writes to the error port
  while a menu is computed is now kept with the reports of the errors and
  printed with them, in order, when the menu is really opened (or at
  once, when the menu is computed without failing). A scan prints only
  the line "an error was caught while a menu was computed".
- **Colours of a comment across the parts of a long program file**
  ([#814](https://github.com/mgubi/texmacs/issues/814)): tree-sitter parses
  a file of more than 6000 lines by parts of about 2000 lines; a comment
  (or a string) opened in one part and closed in a later one left the lines
  in between coloured as code, until the file was opened again. A part is
  now joined to the next ones while one of its tokens was read by the lexer
  beyond the first character of the next part (tree-sitter keeps how far
  it looked after each token), also when the comment ends in a part
  without errors, and parts are cut only where no token was read beyond
  the cut. This covers the comments of C, C++, JavaScript, Rust, OCaml...;
  not yet the cases where tree-sitter recovers from the error of the
  opening by giving up what it read (an unclosed `#=` of Julia, backticks
  of JavaScript, often the triple quotes of Python), which stay wrong until
  the file is opened again (as before this change, though not always in
  the same cases). Files are cut at the same places as before, or a line
  further when a scanner reads through a comment after a definition
  (JavaScript); a key which adds an error, or changes the syntax of the end
  of a part, parses that part a second time (a fraction of a millisecond
  in C, a few in Python and JavaScript); while a comment does not end, the
  lines after it are one part, slower to edit (as a file without parts).
- **SVG pictures of gnuplot: markers in colour, dashes, hatching,
  superscripts**
  ([#878](https://github.com/mgubi/texmacs/issues/878)): in the Qt and
  Vue builds and in the browser, the point markers of a plot (a `<use>` of
  a marker painted in `currentColor`) have the colour of their curve, not
  black; in the Qt builds, the superscripts and subscripts of gnuplot's
  enhanced text (`e^{n}`, `<tspan dy=...>`) are raised and lowered, the
  pieces of such a text being placed one by one with the widths of the
  fonts QSvgRenderer draws them with; in the Vue builds and in the browser, which draw SVG with MuPDF,
  dashed lines (`stroke-dasharray`) are dashed and the hatching of a
  pattern fill (`fs pattern`, a `<pattern>` of lines) is drawn instead of
  a black area, on screen and in the exported PDF. The SVG file is
  rewritten for the renderer before it is drawn (`svg_rewrite.cpp`); what
  it does not handle (CSS, dashed circles and ellipses, arcs, matplotlib's
  hatches), or a file which would cost more to rewrite than its size
  warrants, is drawn as before. MuPDF has no clipping, so the hatch lines
  overhang the edge of a shape by half their width (gnuplot's border
  covers it).
  The icons with dotted lines (copy, cut, paste, the borders of tables
  and cells, the decorations...) are therefore dotted in the Vue builds
  and in the browser too, as in the Qt builds: 132 icons, each now closer
  to what `rsvg-convert` draws.

- **The text of a PDF: one glyph of a TeX font for several characters**
  ([#950](https://github.com/mgubi/texmacs/issues/950)): the exported PDF
  (both writers, tagged or not) now reads as what the document holds where
  TeX fonts draw one glyph for different characters. Bold math `a f` read
  as `𝒂𝒇` as soon as the document had a `b-f` somewhere, and now reads
  `af`, with `𝒇` for the `b-f`; a bold `b-alpha` read α; the sizes of a TeX
  font took the characters of the first size drawn (`𝒇𝒂𝒙𝒇𝒂` for
  `fa 𝒙fa`); the
  ligatures ff, fi and fl of the TeX fonts read as `ﬀ` in the readers of
  the character maps only (Preview, Ghostscript), and
  `Donaudampfschiff ahrt` with a space; and a big parenthesis built from
  pieces read as three parentheses in Acrobat and MuPDF. The fonts say what each glyph stands for, the
  first use of a glyph is what the character map of the font gives, and the
  other uses say theirs with an `/ActualText` (Acrobat, MuPDF and the screen
  readers read it, Preview only when it is one character of the BMP;
  Ghostscript reads the map, which keeps ﬃ and ﬄ, as it misreads three
  letters).
- **Navigation panel: the numbers of equations and theorems**
  ([#820](https://github.com/mgubi/texmacs/issues/820)): the equations,
  the numbered rows of `eqnarray`, `align`... and the theorems and other
  environments now show their numbers in the panel, in their lines and in
  the headers of the typeset previews ("Equation (3), eq-a", "Lemma 2").
  They are the numbers which the references to them show, which is what
  the standard styles display at the item: the typesetter records
  the number which each counter gives (`set-binding`) with the tag of the
  document which it numbers, and a new primitive, `get-typeset-number`,
  reads the number of a tag. A footnote, an item or a macro which numbers
  something inside an equation is a tag of its own and does not give it
  its number (a label after it may have that number, not the equation);
  starred items have none, a theorem* or a macro which the document makes
  numbered has its number, and the numbers follow the style and its
  packages (`number-long-article`: "1.2"). They are those of the last
  typesetting, and are read again when the lists are made, after a pause
  in the typing.
- **Text and missing letters of the Adobe fonts in a PDF** (the PDF text:
  desktop application, Qt and Cocoa builds; the letters drawn: all builds,
  [#1052](https://github.com/mgubi/texmacs/issues/1052),
  [#948](https://github.com/mgubi/texmacs/issues/948)):
  the text of the exported PDF (copy, search) now has the right letters
  in the Times, Palatino, Helvetica... fonts of TeXmacs also without
  tagging, and their ligatures read as `fi`, `ffi`... The letters which
  these fonts do not have are no longer drawn as blanks: the capital
  sharp s (`SS`) is drawn as two letters S, in every font, and `Ĳ`, `ĳ`
  with another font in Palatino, Avant Garde, Bookman and New Century
  Schoolbook; a dotless j is no longer drawn as a j. A TrueType font of
  the system which writes `¾` or `³` is no longer marked as a symbol font,
  whose encoding and `cmap` PDF/UA rejected.
- **Files changed on disk: part views and included files**
  ([#818](https://github.com/mgubi/texmacs/issues/818), phase 5): a part
  view of a document (a chapter of a master) is told as changed on disk
  when its own file, a file which it includes or the style of its master
  changes. The footer and File > Changed on disk then offer Reload, which
  makes the view again from the files, keeping the changes of the view in
  the recovered folder, and Keep mine. Compare is not offered for a part
  view. The included documents (`include`) are watched too: when one
  changes, it is read again and the document which includes it is
  typeset again, with a short message and nothing asked. These files are
  watched by the system (kqueue, inotify, ReadDirectoryChangesW) like the
  files of the documents, or polled where it cannot watch them.
- **Malformed tables and graphics, the rest** ([#817](https://github.com/mgubi/texmacs/issues/817)):
  in a table whose rows have different lengths, as a file can hold,
  Delete at the end of a shorter row aborted TeXmacs, and the commands of
  the Table menu crashed it; the editor now counts the columns of the
  narrowest row, as they are shown. A `tformat`, `datoms`, `dlines` or
  `dpages` whose last child is removed, or a `with`, `locus`, `mark` or
  `surround` without its body, is shown as its markup instead of
  aborting. Cells copied from a malformed table and pasted outside a
  table are shown as an error and can be removed with Backspace and
  Delete (they were invisible and stuck). A `gr-effect` whose effect
  names an argument that the tag does not have is shown as an error, and
  a light of a 3D object with points of fewer than three coordinates is
  ignored.
- **Drag and drop of HTML in the browser and in the Vue application**
  ([#927](https://github.com/mgubi/texmacs/issues/927)): a selection
  dragged from a web page or a word processor and dropped on a document is
  now read as a paste of its HTML, with its links, emphasis and lists, as
  in the Qt and Cocoa applications (#1033, #1034). In code, sessions and
  verbatim, its plain text is inserted, with its lines. In the browser,
  the page reads the HTML and the text of the drop. Dropped texts were
  not inserted at all there before: the editor did not take a drop unless
  the pointer had been left on it, because no pointer motion comes while
  something is dragged. In the Vue application on macOS, the pasteboard of
  the drag gives the HTML and the whole text: SDL gives only the plain
  text, cut into lines, so a dropped text of several lines had lost its
  line breaks. On Linux and Windows, SDL gives only the plain text, still
  cut into lines; they are now put together again (the empty lines are
  lost there). A dropped text whose lines are each the full name of a
  document opens them (one line did before), in every interface.
- **PDF with the Adobe fonts of TeXmacs** (desktop application, Qt and
  Cocoa builds, [#948](https://github.com/mgubi/texmacs/issues/948)):
  the Times, Palatino, Helvetica, Avant Garde, Bookman, Courier and New
  Century Schoolbook fonts of TeXmacs (`font|times`...) lost glyphs in
  the exported PDF (an `A` or an `Æ` next to an accented letter was not
  in the embedded font, and some viewers drew nothing), some widths
  were those of another glyph, and the accents of letters such as
  `č`, `ě` or `ñ` were drawn a little too far to the left. The fonts
  are now embedded with every glyph which the text draws, at its
  width, and with the accents in place; `tests/documents/check.sh`
  checks the fonts of every sample.
- **Big delimiters in the text of a PDF** ([#943](https://github.com/mgubi/texmacs/issues/943)):
  the larger sizes of a delimiter, a radical, a wide accent or a big
  operator of the TeX Gyre math fonts (Termes, Pagella, Bonum, Schola),
  drawn by glyph number, had no character in the text of a PDF made by
  PDFHummus without tagging (a copy gave nothing); they now stand for
  their character in both PDF writers. A delimiter which a math font
  builds from pieces is now copied as one character, in the readers which
  take the actual text of the PDF (Acrobat, MuPDF), `(` rather than its
  hooks and extenders (`⎛⎜⎜⎝`, or `⎝` alone) for an OpenType math font, or
  a column of `((((((` for the TeX Gyre fonts: the whole of it says which
  character it is, also when other delimiters share its pieces (`[` and
  `⌈`).
- **LaTeX import of articles and of the formulas of MathJax**: a macro
  whose name begins with `\path`, `\url`, `\verb` or `\href`
  (`\pathaction`) no longer swallows the rest of the document; theorems
  keep their title (`[Ba\l{}aban]`) and `\begin{proof}[Title]` its title;
  `\notag` removes a number, `multline` has one number, `\tag{x}` and
  `\tag*{x}` number an equation, and the labels refer to them;
  `\newtheorem{x}{X}[section]`, `\numberwithin` and `\@addtoreset`
  number within sections, `\ifnum...\else...\fi` becomes a condition;
  each `p{}` column gets its width; `longtable` is a table with one head
  and its caption; `\DeclareMathOperator` defines an upright operator,
  spaced as `\sin`; `\big`...`\Bigg` keep their size; and `\sideset`,
  `\varGamma`, `\unicode`, `\brace`, `\brack`, `\mkern`, `\rlap`,
  `\llap`, `\bmatrix{...\cr...}`, `Vmatrix`, `subarray`, `gathered`
  and others are no longer undefined (#869, #780).

## 7 December 2026

- **Runaway macros and very deep nesting: an error, not all the memory or
  a crash** ([#813](https://github.com/mgubi/texmacs/issues/813),
  [#803](https://github.com/mgubi/texmacs/issues/803)): a macro which
  calls itself twice, as `<assign|d|<macro|x|<d|<arg|x>><d|<arg|x>>>>`, took
  all the memory when it was typeset or exported; past 20000 recursive
  applications it now gives "macro expansion too large". Trees nested too
  deep for the typesetter (3000 nested brackets, 20000 nested `<with>` made
  by a program) show "[nesting too deep]" instead of crashing, and the
  import of LaTeX leaves brackets nested more than 1000 deep (or more than
  1000 big operators) unmatched: 20000 nested `\left(` took minutes,
  20000 `\sum` crashed.

- **A navigation panel for documents**
  ([#820](https://github.com/mgubi/texmacs/issues/820), first stage):
  View > Navigation panel opens a side panel, on the left, with the
  sections of the document (indented by level, with their numbers), its
  numbered equations (also the numbered rows of `eqnarray`, `align`...),
  its theorems and other environments (also those which the preamble
  defines with `new-theorem`), its figures and tables (with their
  numbers), and its labels, each with its number, what it labels and the
  number of references to it, and the references to labels which do not
  exist. Equations and environments are shown by their kind and their
  label, without a number (their numbers are not known without
  typesetting them again), and with a preview: in the Qt application,
  the formula and the start of the body typeset with the style and the
  macros of the document, for the 40 items around the cursor (a click on
  the header of an item goes to it); elsewhere, their first words. A
  click goes to the item and is recorded in the history of the cursor
  (Browse back and forward, `Alt+Left`/`Alt+Right`); the item of the
  cursor is in bold (marked in a preview) and follows it. The numbers of
  sections, figures and tables are those of the last typesetting: each
  has the number of the label which it makes for the table of contents
  or the list of figures (a new primitive, `tree-auto-ids`, gives the
  labels which a tag keeps), when its entry there shows it (an item whose
  entry the last typesetting left out of date has no number until
  Document > Update). The lists are made again when the typing pauses (a
  document of 1500 sections, equations and theorems takes 0.2 to 0.4 s);
  a list of text shows the 400 items around the cursor. The panel is made
  of the Scheme widgets of the side tools, the same in Qt, Cocoa, Vue and
  the browser, but for the typeset previews (Qt only).
- **Raster images as PDF without another program** (also in the browser):
  a PNG, JPEG, GIF, TIFF or PNM image becomes a PDF of one page of its
  size by MuPDF itself, in builds with MuPDF, after Ghostscript and Qt
  and before the external converters. The images linked by a document
  are so exported with LaTeX in the browser version, which has no
  `ps2pdf`: none was written before.

- **Conversion to an encoding which lacks a character** (browser): the
  `iconv` of the browser version (musl) wrote `*` for a character which
  the target encoding does not have (a Euro sign into Latin-1 gave
  `a*b`); it is now replaced as with glibc (U+FFFD, or `?` when the
  encoding has none).
- **Files changed on disk, Windows** ([#818](https://github.com/mgubi/texmacs/issues/818)):
  the file of a document which was closed stayed watched by the system,
  which kept telling its changes for nothing; it is no longer watched.

- **Chez Scheme in the browser build** (experiment, build only): the
  browser build compiles with Chez Scheme and its WebAssembly backend
  (`SCHEME=chez` of `misc/wasm/Makefile`); it runs under node, with the
  same PDF pages as S7, and is not yet packaged as a page
  ([`docs/chez/08-browser.md`](chez/08-browser.md)). The desktop Chez
  build now starts also when `TEXMACS_BOOT_PATH` is set (it skipped the
  last file of its start-up).

- **HTML export with static formulas: faster for documents with many
  macros** ([#779](https://github.com/mgubi/texmacs/issues/779)): each
  formula was typeset after writing again all the macros of the preamble,
  so that the export took the number of formulas times the size of the
  preamble (3000 macros and 3000 formulas: 12 s, now 3.5 s, as without
  the macros). The environment of the formulas is now made once and
  kept, and the expansion of the document no longer records the whole
  preamble with each formula. The pages are the same as before.
- **Malformed tables no longer crash TeXmacs**
  ([#817](https://github.com/mgubi/texmacs/issues/817)): a table whose
  children are not all rows with cells (`<table|X>`, a row followed by
  text, a table or a row with nothing in it, also as a subtable or a cell
  decoration), from a file or a paste, crashed the typesetter, which
  emptied the document, and Backspace or Delete inside or next to it
  crashed the editor. Such a table is now shown as an error (its source,
  in red), which can be edited as text; the Table menu leaves it alone.
  An empty `tformat`, `datoms`, `dlines` or `dpages` inside a cell or a
  surround no longer crashes either.

## 6 December 2026

- **Windows: files named with `;`, `~` or `$`** (desktop application,
  Windows, [#1030](https://github.com/mgubi/texmacs/issues/1030)): a
  file given by the system (opened from the Explorer or the command line,
  chosen in a dialog, reopened from the recent files) was split at a `;`,
  the separator of lists of paths on Windows, and a folder named `~` or
  `$Recycle.Bin` was taken for the home or a variable: `a;b.tm` did not
  open. Such names are now taken as they are, with their drive (`C:\`)
  or their server (`\\server\share`), as the other systems do since #905;
  a dropped picture `a;b.png` also gets its size. (A dropped picture in a
  folder `~` or `$x` is still not found when the document is typeset.)
- **Presentations: the slides which overflow the screen are marked, at
  every step** ([#819](https://github.com/mgubi/texmacs/issues/819)):
  after the footer's notice, the editor now marks a slide whose content
  is taller than the screen (page medium beamer): a dashed red line at
  the bottom of the screen, the part below it tinted, and the amount
  ("+3.2 cm") at the right; in presentation mode, a small red triangle
  at the bottom of the screen says that something is hidden (when the
  bottom of the slide is out of the window). A presentation shown in its
  expanded form (all the slides one below the other) is not marked. These marks
  are drawn by the editor only: they are never printed nor exported. The
  footer names the slide ("slide 7 overflows the screen by 3.2 cm").
  **Dynamic › Check overflows** shows and typesets every step of the
  presentation in turn, as presentation mode goes through them (so that
  a later step of a switch or of overlays is checked too), then puts the
  document back as it was (no change, no undo step, the cursor where it
  was), and lists the slides which overflow ("Slide 12 (step 3): +2.1
  cm") in **Dynamic › Overflowing slides**, where each entry shows that
  step.

- **Windows: the commands run in the background give their errors**
  (desktop application, Windows,
  [#665](https://github.com/mgubi/texmacs/issues/665), item 1): the
  commands run by `async-eval-system` and `async-eval-system-full` used
  `popen`: their errors went to the console of TeXmacs, not to the
  program which asked for them. They still run in `cmd.exe`, now as the
  sessions do (without its AutoRun commands), with their errors in a
  pipe of their own, and their output comes as the command writes it
  (with CR LF); those still running when TeXmacs quits are ended. A
  command stopped by TeXmacs (the request links, which the Windows
  packages do not use: they make their requests with libcurl or Qt) is
  now ended with all it started, instead of running on.
- **Files changed on disk: told without a keystroke, and what to do about
  it** ([#818](https://github.com/mgubi/texmacs/issues/818), desktop):
  the footer said that the file of the document had been changed by
  another program only at its next update. The files of all the open
  documents are now watched by the system (kqueue on macOS, inotify on
  Linux, `ReadDirectoryChangesW` on Windows: the folder of each file as
  well, so that a file replaced by a rename, as editors and git save, or
  removed, is seen), which wakes TeXmacs (Qt, Cocoa and Vue) without any
  timer; where the system cannot (the browser, or a folder it cannot
  watch), the files are looked at every 1.5 s (the current document) or
  3 s (the others). A change is told as soon as the file has stayed the
  same for two looks (a program writing it in several steps, a `git
  checkout`, has finished), also for a document which is not shown.
  **File › Changed on
  disk** then offers **Reload** (the cursor stays where it was; the
  changes of the document, if any, are first saved in the folder
  `system/recovered` of the TeXmacs home, and the message says where),
  **Keep mine** (the notice goes until the file changes again; Save
  still asks before overwriting it) and **Compare** (the differences
  with the file as it is now, which counts as the newer version, marked
  in the document and reviewed, as Version › Compare does). A
  file removed or renamed on disk is said too, and File › Changed on disk
  › Save writes it again. In a document shared by several windows, the
  changes of the other windows count as changes here: they are saved in
  the recovered folder before a Reload, and never reloaded away. With **Preferences › Other › Reload documents
  changed on disk** (off by default), a document without changes is
  reloaded at once, where it is (it is not brought forward). Nothing is
  asked in a dialog, and nothing runs in a TeXmacs without a window
  (`-headless`) nor while the test suites run.

- **Drops of HTML and of long texts on a picture**
  ([#927](https://github.com/mgubi/texmacs/issues/927),
  [#926](https://github.com/mgubi/texmacs/issues/926)): a selection
  dragged from a web page or a word processor was inserted as its plain
  text only, while a paste of the same selection keeps its links,
  emphasis and lists; the drops of the Qt and Cocoa applications now
  read its HTML as a paste does, except in code, sessions and verbatim,
  which take the plain text so that the lines are kept (as a paste does
  in code). Only drops which carry HTML change: in the Cocoa
  application, most word processors of macOS give RTF, which is still
  dropped as plain text (Qt may offer such an RTF as HTML), and the
  drops of the Vue interface and of the browser still give only the
  plain text, which is all that SDL passes on. A text of several lines
  (or a list) dropped on a picture became a one-line label holding
  paragraphs; it is now a long text (document-at), with the settings of
  the long texts.

## 5 December 2026

- **A mouse drag in a script without a window** (Vue,
  [#939](https://github.com/mgubi/texmacs/issues/939)): under
  `-headless`, a drag of the mouse (as in the `editing` suite) never
  selected anything, because the check for a pending drag read an
  event which SDL, not set up there, had not given. It now reads only
  an event which was really there.
- **Files with a star or a colon in the file chooser of TeXmacs**
  ([#922](https://github.com/mgubi/texmacs/issues/922)): the chooser
  which TeXmacs makes when the system has no dialog (Vue on Linux without
  the desktop portal and zenity, or with `TEXMACS_VUE_NO_FILE_DIALOG=1`)
  listed a file `a:b.tm` as `a` and `b.tm`, and a click on such a file,
  or on `a*b.tm`, gave a list of paths or a pattern, so that it did not
  open, or another file did; a folder `x:y` of the document made it start
  in the home folder. Its names are now taken as they are, also a file or
  a folder named `~`; in a name typed in it, `~` and `~/` still mean the
  home folder, but `$X` is no longer expanded, and a pattern such as
  `*.tm` no longer opens the one file which matches it. The same for the
  files attached to a question of an AI session, also dropped ones.
- **Names such as `a:b`, `~`, `$x` or `www.x` in the lists of folders**
  ([#922](https://github.com/mgubi/texmacs/issues/922)): every listing
  of a folder (the file chooser of TeXmacs, the menus of the styles and
  packages, the search of files in the folders of TeXmacs) read a name
  `a:b` as the two names `a` and `b`, `~` as the home folder, `$x` as a
  variable of the environment and `www.x` as a web address; such names
  are now plain names.
- **The size of the interface on Windows with a scaled display** (Vue,
  [#984](https://github.com/mgubi/texmacs/issues/984)): on a 4K monitor
  at 150% or 200%, the menus, the icons and the documents were drawn at
  100%, tiny. SDL counts the windows in pixels there and reports the
  scaling of the system only as the content scale of the display, which
  was not read. The interface now takes it, rounded to an integer as the
  Qt interface does (1.5 gives 2), and multiplied by the interface
  scaling of the preferences; the same on Linux with X11 (`Xft.dpi`).
- **A black window while it is resized** (Qt,
  [#985](https://github.com/mgubi/texmacs/issues/985)): with Qt 6 (the
  Windows packages, and macOS and Linux), each step of a resize dropped
  the whole picture of the document and drew it again, and the part of the
  window not drawn yet was left undefined, black on Windows. The picture
  is now kept while the size changes (only a change of the scale of the
  display redraws it all), and what is not drawn yet is grey, as the new
  parts of an enlarged window already were.
- **Mirrors and comments kept in sync**
  ([#915](https://github.com/mgubi/texmacs/issues/915)): the copies of a
  mirror (and the comments, which share their body the same way) are
  updated by a treatment run when the editor is idle, scheduled by the
  first change after the previous one. A treatment which failed on one
  copy (a change which no longer applied to it) left its changes behind,
  and no treatment was ever scheduled again: the mirrors silently stopped
  following each other until TeXmacs was restarted. The changes are now
  taken before they are treated, an error on one copy only makes that copy
  synchronized again, and a treatment which never ran no longer blocks the
  next ones. The same for a file included in a document and shown in its
  part view.
- **femtolisp: the HTML export of deep documents no longer hangs**
  (builds with `--with-scheme=femtolisp`,
  [#921](https://github.com/mgubi/texmacs/issues/921),
  [#1003](https://github.com/mgubi/texmacs/issues/1003)): `hashq-ref` and
  `hashq-set!` used the tables of femtolisp, which hash and compare their
  keys with `equal?`, so the memo of the HTML export, keyed by the nodes of
  the tree, compared deep subtrees whole at each insertion: a `<with>`
  nested 3000 deep took hours. These tables now compare lists, vectors and
  functions by identity, as in Guile and s7, and the export takes a third
  of a second. `symbol->string` of something which is not a symbol is an
  error, as in the other Schemes (it wrote the value), so that a malformed
  HTML tree is reported by the serializer.
- **The proposals of an agent edited by hand, then undone**
  ([#963](https://github.com/mgubi/texmacs/issues/963),
  [#957](https://github.com/mgubi/texmacs/issues/957)): in the propose
  mode, a difference of a pending proposal that the person corrected by
  hand (a typo fixed in the new version) was no longer taken as the
  proposal's own markup: undoing its Keep, or the Keep of another proposal
  that made the document again, left it `accepted` or `resolved` instead of
  pending again in its block. The corrected content now counts as the
  proposal's own. And a Keep of a difference undone, then that difference
  typed over by hand, no longer makes the proposal read `accepted`: the
  undone choice is set aside at the undo (and comes back with a redo).
- **The dotted operators of Fortran** ([#979](https://github.com/mgubi/texmacs/issues/979)):
  in the Fortran programs, the relational operators `.eq.`, `.ne.`,
  `.lt.`, `.le.`, `.gt.`, `.ge.` were not coloured, nor the logical
  constants `.true.` and `.false.`, and `.and.`, `.or.`, `.not.`, `.eqv.`,
  `.neqv.` only when written in lower case. They are now coloured as the
  operators and the constants, in any case (`.EQ.`, `.And.`), also without
  spaces around them (`1.eq.2`, whose `1.e` was taken for a number).
  The numbers are read as in Fortran: `1.5.and.x` is `1.5` `.and.` `x`,
  and the exponents `1.d0`, `3.14e+2` and the kind suffixes `1.0_dp` are
  coloured as a whole.
- **The label of a dropped web link** (desktop applications,
  [#928](https://github.com/mgubi/texmacs/issues/928)): a link dragged
  from a browser or another application is inserted with the first line
  of the text of the drag as its label. That line was cut at a line feed
  only, so a text with Windows line endings (CR LF) left a stray "‚" at
  the end of the label, and a tab showed as "¯". The line now also ends
  at a carriage return or another line break, tabs become spaces, the
  spaces around it go, and a blank first line leaves the address as the
  label (Qt and Cocoa).
- **Centred paragraphs in the HTML of the documentation styles**
  ([#934](https://github.com/mgubi/texmacs/issues/934)): with the
  stylesheets `tmdoc.css` and `mmxdoc.css` (the export of the styles
  tmdoc and mmxdoc), a centred or right-aligned paragraph, or one in a
  cell with an alignment, was shown justified (a single centred line at
  the left), as these stylesheets justified every `p` itself. The
  justification now comes from the page, as with the stylesheet that the
  export writes, and such paragraphs follow their alignment.
- **Files of the system with an accent, a colon or a star**
  ([#905](https://github.com/mgubi/texmacs/issues/905)): a document
  whose name has an accent, opened from the Finder, the Dock or `open`
  in the Vue version, opened as an empty document under a garbled name;
  it now opens. A dropped image named `a:b.png` (shown as `a/b.png` by
  the Finder) or `a*b.png` was inserted as its name, as text, and an
  image named so in a document showed another file (`a` for `a:b.png`):
  it is now inserted and shown as the image (Vue, Cocoa, Qt). The file
  dialogs of the system start in the folder of the document also when
  this folder has a colon or a star in its name (Cocoa, Qt), and the
  title bar of macOS shows the file of such a document (Vue).

## 4 December 2026

- **API keys of the AI sessions with a line break**
  ([#1007](https://github.com/mgubi/texmacs/issues/1007)): a key ending
  with a line break or with spaces (as a key pasted or read from a file
  often does) went as such into the requests, whose Authorization header
  it broke: ChatGPT then answered "you must provide a model parameter"
  (Cocoa) or "You didn't provide an API key" (Qt). The keys of all the
  engines are now taken without the spaces and line breaks around them,
  from the wallet, the preferences and the environment, and are stored so
  when they are typed in the preferences.
- **The buttons of the question dialog on GNOME with Wayland** (Vue,
  Linux, [#376](https://github.com/mgubi/texmacs/issues/376)): the dialog
  asking whether to save a document could not be clicked until it was
  resized, the pointer was a resize cursor over its buttons, and its title
  bar looked inactive. On GNOME, the borders and the title bar are drawn by
  libdecor in surfaces of their own, whose changes take effect only with
  the next frame of the window; the windows drawn by the GPU did not
  present a frame which drew what the last one drew, so the borders could
  stay as first drawn, their shadow over the whole dialog catching the
  pointer. A frame is now presented when SDL asks for one and when the
  window gains or loses the focus. Not yet tried on GNOME.
- **The errors of menus scanned by macOS stay off the terminal**
  ([#792](https://github.com/mgubi/texmacs/issues/792), Cocoa build):
  when Spotlight or Apple Intelligence computes the menus without opening
  them, an error of a menu (Debug > Miscellaneous > Provoke menu error)
  printed its whole report on the terminal, some 40 lines with the
  backtrace, before the one line which says that it was caught. That
  report is no longer printed at a scan (the one-line messages of Scheme,
  `Guile error: ...` and s7's `Error: ...`, still were, until the change
  of 8 December 2026); the reports are
  printed when the menu is really opened (that
  of the error and those of the errors which led to it, in order), with
  the error shown in the Error messages window as before.
- **Documents opened in the Finder while an agent runs `texmacs --mcp`**
  ([#891](https://github.com/mgubi/texmacs/issues/891), Cocoa build): the
  MCP server started by the Claude app is, for macOS, a running TeXmacs,
  so a document double-clicked in the Finder (or `open -a`) could go to
  it: it opened the document where nobody could see it, and no window
  came. The server now hands such documents over to a new TeXmacs with an
  interface, which shows them (with a line in its `mcp.log`).
- **The flags of the language menu in the Cocoa build**
  ([#1009](https://github.com/mgubi/texmacs/issues/1009)): the US flag
  of English showed only its blue corner in the Focus toolbar, and the
  flags of Chinese, Croatian, Korean, Portuguese and Taiwanese lost parts
  or were garbled. The SVG renderer of macOS, which draws the icons of the
  Cocoa build, mishandles `<use>` elements. The US flag is redrawn with
  plain shapes, in the same 16x10 band of the icon as the other flags,
  and in the other flags every `<use>` is replaced by a copy of what it
  refers to (the Qt and Vue builds draw those exactly as before).
- **Fewer random crashes with S7** (the builds with S7, among them the
  browser version): when the C++ code called a Scheme function with
  arguments, the list of the arguments was built while the collector of
  S7 could run, and a collection at that moment freed cells of the list
  which were still in use. The heap was then damaged, and TeXmacs could
  crash later at a random place, or a list could lose its end. The list is
  now built with the collector paused (`src/Scheme/S7/s7_tm.cpp`).
- **The three Schemes measured in the browser**: the
  [features page](https://mgubi.github.io/texmacs/features.html#scheme)
  compares S7, femtolisp and guile_cpp in WebAssembly (pure Scheme, PDF
  conversions, start and memory); the details are in
  [`docs/wasm/README.md`](wasm/README.md), with the benchmark
  (`docs/wasm/bench/micro.scm`).

## 3 December 2026

- **Sorting under guile_cpp no longer crashes** (desktop application,
  guile_cpp build, the branch `wip_guile_cpp`): `sort` with a predicate
  such as `<=` or `string<=?`, used by several menus, could read past the
  end of its buffer and crash, a predicate which allocated could see
  elements freed under it, and a circular list made `sort` take all the
  memory. The sorts are now a merge sort, as in Guile 1.8: stable, with
  Guile 1.8's results, safe with any predicate, and about twice faster.
- **GOOPS objects and modules print under guile_cpp** (desktop
  application, guile_cpp build): writing an instance or a class of
  `(oop goops)`, or a module, failed with "Unbound variable:
  object-address"; the primitive is there, as in Guile 1.8.

## 1 December 2026

- **Scheme errors under guile_cpp say where they happened** (desktop
  application, guile_cpp build, the branch `wip_guile_cpp`): an error in a
  menu item, a key, a delayed command or a `-x` script is printed as with
  Guile 1.8, with the file, line and column of the expression which failed
  (also inside `with`, `when` and `tm-define`), and with the procedures
  which led to it when backtraces are on (developer mode, Debug >
  Backtrace errors). It only gave the message before.
- **Guile's own messages on Windows are complete and go where they
  should** (desktop application, Windows, Guile build; #1006): the messages
  of Guile itself (errors, "Unrecognized switch"...) printed garbage in
  place of their arguments, sometimes with an extra empty line, and went
  to the standard output even when meant for the error stream. They now
  print their arguments, unchanged, to the intended stream. Also,
  `texmacs > log` from cmd.exe keeps the log: TeXmacs no longer sends to
  the console the streams which the command line redirected to a file or
  a pipe, and a text too long for the console of an old Windows is written
  as bytes instead of being lost.

## 30 November 2026

- **Long scripts use less memory in the Qt application** (desktop
  application, Qt interface; #978): focus and resize events waiting for
  the event loop kept the editors of closed views alive, about 1 MB each,
  until TeXmacs quit, since a script run with `-x` (batch conversions, the
  regression suites) never reaches the loop. The events now name their
  widget by a serial number and are dropped when it is gone: after the
  `links` and `typeset` suites one editor is left instead of 111, and the
  whole regression run peaks at about 1.5 GB instead of 1.9 GB.
- **A second segmentation fault is recovered too** (desktop applications,
  Linux and macOS, #996): TeXmacs recovers from a segmentation fault by an
  error message, but the signal stayed blocked afterwards, so the next
  fault of the session ended the process at once and no crash report was
  written. Every fault is now recovered. A fault outside the main thread,
  or while the error of a fault is being handled, ends TeXmacs with a
  message instead of hanging or recursing.
- **The test suites no longer pass when they stop early**
  (`tests/scheme/check.sh`, #995): a TeXmacs error which stopped a suite
  left the run exiting with 0, and the suite was reported as ok. Each run
  now prints a mark when the suite has returned, and a run without it is
  reported as failed, with the last errors of its log.
- **The messages of TeXmacs on Windows no longer stop at the first
  non-ASCII character** (desktop application, Windows, #1000): a message
  with a character such as a Greek letter or an emoji (e.g. the warning of
  the LaTeX export about a character it cannot convert) silenced every
  message after it, in a console as in a log file. Messages are now
  written in UTF-8 to a file or a pipe, and shown whole in a console. This
  had also hidden the end of the `latex` and `emoji` suites on Windows.

## 28 November 2026

- **A new Scheme backend, guile_cpp** (builds with
  `--with-scheme=guile_cpp`, macOS and Linux; the branch `wip_guile_cpp`):
  Guile 1.8 rewritten in C++ by PikachuHy, vendored in
  `src/Scheme/guile_cpp` and built with TeXmacs (C++17, without its ARM64
  JIT); it runs the Guile code of TeXmacs (`init-guile.scm`) without the
  old Guile. Its Scheme library (`ice-9`...) is installed in
  `TeXmacs/boot/guile_cpp`. The default stays s7.
- **Long scripts use much less memory in the Cocoa application** (desktop
  application, Cocoa interface; #993): a script run with `-x` (batch
  conversions, the regression suites, `-headless` runs) kept every view
  it closed in memory until TeXmacs quit: its editor, its boxes and its
  backing store, held by a resize event that waited for the event loop,
  and the buttons and views which the windows dropped while making their
  icon bars again. The `typeset` suite alone went over 2 GB; it now peaks
  at about 1.25 GB.
- **Wheel scrolling on macOS reaches the screen sooner in the Cocoa and Vue
  applications** (desktop applications, macOS; a user on the forum found
  it less responsive than in the Qt application, a follow-up of #971,
  #988). A frame drawn by the GPU is now an IOSurface set as the contents
  of a layer, as the Qt application does, instead of a Metal drawable
  presented at the next refresh. Every repaint (a scroll, typing, a
  selection) is shown with the event which caused it, and nothing waits
  for the screen. The Cocoa application no longer alternates between
  frames shown at once and frames shown one to three refreshes later. The
  Vue application no longer paces its frames, nor puts a repaint off while
  events are queued. `TEXMACS_NS_PRESENT=metal` and
  `TEXMACS_VUE_PRESENT=metal` go back to the old way, to compare. The
  Cocoa application now draws each window at the pixels of the screen it
  is on, and again when the window is moved to a screen of another scale.
  Before, the scale was chosen once at the start, from the screen which had
  the keyboard focus: started from a terminal on an external screen of 1x,
  its windows on a Retina screen were blurred.
- **Tagged PDF: no warnings on export, a check in the Tools menu**
  (desktop applications): since the PDF is tagged by default, every
  export of a document with pictures lacking an alternative text opened
  the window of the error messages ("94 images have no alternative
  text..."), which a user on the forum found annoying. The export is still
  tagged but warns of nothing (the notes on the fonts of pictures are
  debugging output now). *Tools → Accessibility → Check for a tagged PDF*
  says what the document lacks for an accessible PDF: the pictures without
  an alternative text, exactly those which the tagged PDF describes by a
  caption or a file name (the check prints the document as the export
  does, to a file of its own), those of the included files, those drawn by
  macros, a missing title and
  a language which a PDF cannot name, or that nothing is missing; *Next
  picture without alternative text* goes to each of them in turn, for
  *Focus → Alternative text...*, which now also works on the picture in
  focus when the cursor is next to it. A drawing is not reported (it
  cannot be given an alternative text).
- **Builds with femtolisp** (`--with-scheme=femtolisp`) work again: since
  the Chez backend (21 November) the compiler flags of the vendored
  femtolisp were set only in Chez builds, and `fl_core.c` did not find
  `llt.h`.

## 26 November 2026

- **The macOS Qt packages run on macOS 13 again** (desktop applications,
  Apple silicon): `texmacs-qt-macos-arm64.zip` and
  `texmacs-qt-chez-macos-arm64.zip` needed macOS 15, as they bundled the
  libraries of Homebrew, built for the macOS of the machine which made
  them; they are now built as the Cocoa and Vue packages, with libraries
  made for macOS 13, the official binaries of Qt 6.11 and, for the Chez one,
  Chez Scheme built for macOS 13, and declare macOS 13.0 as their minimum,
  checked against every bundled file (#972).
- **Sessions: the size of an image without Qt**: a PNG which a session
  sends without a size (the plots of Sage, gnuplot's PNG output) is
  inserted at its size in pixels in the Vue and Cocoa applications too; it
  was its size scaled to 300 dpi, three times too large for the 100-dpi
  plots of Sage (790 x 440 pixels became 2367 x 1317). The effects on
  pictures (blurs, shadows...) are computed on the picture at its size in
  pixels, as with Qt, in the Vue and Cocoa applications and in the
  browser: their radii are now relative to the real pixels (before, to the
  picture enlarged to 300 dpi, about four times with MuPDF), and the
  results made before are made again. The browser has no session which
  sends a PNG file (its Python sends its figures as SVG), so only the
  effects change there (#969).
- **A window whose close was refused closes again**: after "The document
  has not been saved. Really close it?" answered No (for instance on a
  master document whose inclusions were expanded), the close button, Cmd-W
  (the Close item of the Window menu of macOS) and the close box of the tab
  did nothing on that window any more, also after a save; they now ask
  again (Vue). A close request which comes after its window was closed by
  other means no longer quits TeXmacs when one window is left (all the
  interfaces) (#970).
- **Linux and Windows: the mouse wheel and the touchpad scroll as in the
  Qt interface** (desktop applications, Vue interface): a notch was eased
  over a tenth of a second and fast notches could be taken for a touchpad;
  now every event scrolls at once what Qt scrolls: three steps of a
  sixteenth of the view per notch (on Windows, the number of lines set in
  the system), a fraction of a notch for a wheel of high resolution or a
  touchpad, with no glide after it; Ctrl+wheel zooms and Shift or Ctrl
  with other keys pages, as in Qt (#971).
- **macOS: the mouse wheel scrolls as in the Qt interface** (desktop
  applications, Vue and Cocoa interfaces): a notch of a mouse wheel
  scrolled 10 points in the Cocoa interface and was eased over a tenth of
  a second in the Vue one, where notches turned fast were taken for a
  trackpad and scrolled eight times less (#373 on macOS); now both scroll
  as the Qt interface does, at once: three steps of a sixteenth of the
  view per notch, whatever the acceleration, and a trackpad its movement
  times a twentieth of that step (two and a half times the movement in a
  view 800 points high), the momentum of the system included. In the Cocoa
  interface the frame of a scroll drawn by the GPU is now shown with the
  move of the view, which removes a flicker while scrolling; an editor at
  its end passes the wheel to the scroll view around it (side tools,
  dialogs), the margins beside the page scroll it too (in Qt they do
  nothing), and the menus, lists and side tools scroll 60 points a notch,
  as the scroll areas of Qt
  (`TEXMACS_NS_SCROLL_SYNC=0` goes back to the next refresh,
  `TEXMACS_NS_WHEEL=native` to the scrolling of AppKit) (#971).

## 25 November 2026

- **Keyboard: a key typed just after a dead key**: a key typed less than
  100 ms after a dead key (or the end of an input method's composition)
  could be lost or read with the wrong accent, because the end of the
  composition was applied late; now the pending composition is ended
  before the next key is handled (#955, desktop applications).

## 24 November 2026

- **Agents, propose mode: undo and redo of a proposal's resolution**: an
  undo that brings back the markup of a proposal resolved with the Version
  tools or Tools > Agents makes it pending again (the agent hears it, Tools >
  Agents can resolve it); the undo of a block-level Keep no longer makes the
  other pending proposals read `resolved`; after a redo, the outcome is
  found from the block of the proposal only (`resolved` when it is gone).
  For programs, `tree-note` and `tree-set-note` attach a string to a node,
  which undo and redo bring back with it (part of #957).
- **Shared files: an agent's process that takes over the file**: when the
  person's TeXmacs, with proposals of an agent, closed or lost the file and
  the agent's process took it over, an error was printed at every tick
  ("shared file error: hash-table-ref"); now a new host starts with no
  proposals, and a pending proposal stays in the document as version
  markup, which Version > Retain resolves; the agent still hears the
  outcomes of its proposals and is told once which pending ones are no
  longer tracked, and the ids of proposals carry a tag of their host
  (`p1.3fa0c2d1`), so that an old id does not name a new proposal (#956).
- **Chez Scheme: `string-load` as with Guile and s7** (builds with Chez):
  `string-load` is the routine of the C++ glue, no longer a copy in
  Scheme, and a missing file is reported as with the other Schemes; a
  bytevector is no longer taken for a string by the glue. The unused parts
  of the C++/Scheme interface were removed (#947).
- **Beamer: a slideshow stays a slideshow**: a presentation in expanded
  form (a slideshow) was wrapped into one screen by the Screens button or
  by choosing the beamer style again, and choosing another style kept only
  its first slide; now it is left as it is, and another style keeps all
  its slides (#872, savannah #68928).
- **Dead keys in formulas** (macOS): a second or third dead tilde in a
  formula (Option-N) gives `<approx>` and `<triplesim>` at once, not at the
  next key (#870).

## 23 November 2026

- **Program code: the first and last characters of a string can be
  deleted again**: in C++, Julia, Python and the other languages with a
  syntax tree, Backspace after the last character of a string (or Delete
  before its first one, also an interpolation such as `$x` in Julia)
  selected the content of the string instead of deleting the character,
  and the next key press deleted it all. Only the quotes select the whole
  string now, as the brackets do, also with a prefix (`f"..."`, `rb'...'`,
  `u8"..."`), triple quotes and the raw strings of Rust and R; an empty
  string with a prefix (`f""`) loses its quotes and keeps its prefix, and
  the values of YAML without quotes are plain text (#873).
- **Agents: a proposal resolved with the Version tools is reported as
  accepted or rejected**: when the person keeps the new or the old version
  with Version > Differences (the Review bar, Retain) instead of the Accept
  and Reject of the agents, `list_proposals` said `resolved`. The host now
  records the version that the Version tools keep of the proposal's markup,
  also for several proposals at once (a selection, Retain all); when the
  markup disappears otherwise, it compares the blocks with their adjacent
  strings joined, and recognizes a rejected insertion and an accepted
  deletion; while the person's own comparison is in the document, it says
  `resolved` rather than guess (#867).
- **Chez Scheme: a smaller boot image, less memory at start-up** (builds
  with Chez): the routines of the C++ glue are defined from a table in C++
  when TeXmacs starts, as with Guile and s7, with one foreign call per number
  of arguments; one compiled binding per routine (1402) made 5 MB of the
  boot image. The boot image goes from 20.4 to 18.3 MB, and TeXmacs uses
  17 MB less memory after start-up (#944).
- **Chez Scheme: the strings cross between C++ and Scheme unchanged**
  (builds with Chez): each call of a C++ routine from Scheme, and of
  Scheme from C++, copied its strings into bytevectors and walked its
  arguments and results to convert them back; the strings now pass as they
  are, as with the other Schemes (#947).
- **The keyboard of the graphics no longer slows down the menus**: until
  the graphics keyboard was loaded, each building of a menu evaluated two
  unknown modes and caught the errors (`in-active-graphics?`, and
  `graphics-wheel`, a function given as a mode). The mode now exists, and
  the keys of the documentation of the developers no longer use a variable
  as a mode (#947).
- **Chez Scheme: no error traces when the User Manual is built** (builds
  with Chez): the shortcut `|` shown in the manual (keyboard of the large
  delimiters) could not be read as a command by Chez, and each pass of the
  manual printed an error; a command is now first looked up as it is
  (#947).
- **User Manual: the key of the small bar-separator** (Mathematics >
  Keyboard > Large delimiters): the manual showed the key `|`, which makes
  an absolute value; it now shows the key of the small separator.

## 22 November 2026

- **Tagged PDF, for accessibility (PDF/UA-1)** (desktop applications):
  by default (*Preferences → Convert → Pdf → Tagged Pdf, for
  accessibility* turns it off, as `TEXMACS_PDF_TAGGED=0`), Export as PDF
  writes the
  structure of the document for screen readers: headings, paragraphs,
  lists, tables, footnotes, links and formulas, the formulas described by
  their LaTeX, in the order of the document, with its language and title;
  the headers, footers and page numbers are marked as artifacts. Included
  documents are tagged too. A picture is described by its *alternative
  text* (*Focus → Alternative text...*), else by its caption. The fonts
  which a PDF picture (a plot) names without embedding them are embedded,
  from the TeX Gyre fonts which TeXmacs ships. A picture which is itself a
  tagged PDF brings its structure along, unless it has an alternative
  text of its own. veraPDF
  finds the PDF of the sample documents compliant with PDF/UA-1. The
  author of a PDF is no longer garbled when it has accents (#945).
- **TeXmacs works again with Guile 1.8** (builds with Guile): the table
  of the program languages (`program-languages`...) was not visible from
  the modules which use it, so the startup stopped with "Unbound variable:
  previous-section" (the text menus), the plugin `ai` failed to initialize
  and the test suites did not load. The editing of program code, and with
  it many editing keys, failed too (`call-with-exit` and the functions of
  the syntax trees were missing on Guile), and the Scheme tree-sitter had
  definitions after expressions, which Guile refuses. All the regression
  suites pass again with Guile.
- **Qt: the icon bars keep their height** (Qt builds, desktop
  applications, seen in the Linux AppImage): a tall button, such as a
  section title of several lines shown in the focus bar, made the bar grow
  for the rest of the session; the bar now follows the buttons it shows,
  and the section titles in the focus bar and the menus are on one line
  (#936).
- **Export as PDF writes the PDF itself** (Vue builds, desktop
  applications): the PDF was made by Ghostscript from PostScript, although
  the application has its own PDF writer (on MuPDF), which the browser
  version already used. The text of the PDF is now right where Ghostscript
  lost it (Chinese and Japanese, the OpenType math fonts, the slides in
  Fira), and so are the big operators and delimiters of the TeX math fonts
  (sum, integral, large parentheses and braces were U+FFFD) and the minus
  sign (a hyphen before), in every PDF writer. The ideographs are no longer
  copied as the radicals of the same shape, the Cyrillic TeX fonts no
  longer as accented Latin letters, the large delimiters and accents of
  the OpenType math fonts are in the text, and a `<video>` (an animated GIF) is
  embedded as a video, as in the Qt and Cocoa applications. A target which
  cannot be written (a missing folder) is reported, a failed export leaves
  the previous PDF in place, and an empty folder of the name of the target
  is not replaced. The preference "Produce
  Pdf using native export filter" (Preferences, Convert) off goes back to
  Ghostscript, as `TEXMACS_PDF_MUPDF=0` does (#941).
- **A macOS package with Chez Scheme** (desktop applications, Apple
  silicon, macOS 15 or later): `texmacs-qt-chez-macos-arm64.zip` among the
  [latest builds](https://mgubi.github.io/texmacs/), "TeXmacs Upsilon Qt
  Chez", the Qt 6 application with Chez Scheme instead of s7, experimental.
  It carries the compiled modules, the boot image and the heap images of
  Chez (in the folder `boot` of TeXmacs, where TeXmacs now looks for them
  first), and installs beside the other applications, with preferences of
  its own. The CI of macOS builds it and runs the regression suites and the
  startup checks on it.
- **Scripts under `-headless` edit and move the cursor as with a window**
  (desktop applications): a script run with `-headless` (batch editing,
  the MCP server) left the changes of the document pending, so the cursor
  moves after an edit (the arrow keys, `kbd-left`...) did nothing and the
  environment at the cursor was out of date; `(apply-changes)` now applies
  them, with the zoom of the window, and no longer writes `canvas() is
  null` lines among the output of the script (#937).
- **No crash under `-headless`** (Qt builds, desktop applications): TeXmacs
  run with `-headless` (scripts, the regression suites, the MCP server)
  crashed on a change of the theme of the interface, on Alt and a letter
  under macOS and on Fit to screen (the width of the window); these now
  work as without a window (#923).
- **HTML export: the paragraphs which hold blocks keep the spacing of a
  paragraph with a stylesheet**: such a paragraph is a `<div>` of the class
  `tmhtml-p` (21 November), whose margins were only in the CSS that the
  export writes. The stylesheets in `web/css` and `misc/web/css` now give it
  the spacing of a `<p>` in each place: `tmdoc.css`, `mmxdoc.css`,
  `tmweb2.css` (pages of the style `tmdoc-web2`) and `web-article.css`
  with its dark and colored variants; the CSS written by the export now
  gives way to a stylesheet linked after it, as for a `<p>`. The styles
  `tmdoc`, `mmxdoc` and `mmxmanual` and the CSS stylesheet of the
  preferences of the HTML export link to the copies on texmacs.org
  (`tmdoc.css`, `mmxdoc.css`, `web-article*.css`, and `tmweb2.css` for the
  pages of the site), which this does not change: until they are updated,
  such a paragraph has no margin there (with `web-article*.css`, it is now
  a little closer to its neighbours than a `<p>`) (#929).
- **Chez Scheme as the Scheme of TeXmacs** (desktop applications, builds
  with `./configure --with-scheme=chez`): beside s7, Guile and femtolisp,
  TeXmacs can run its Scheme code on Chez Scheme 10.4, which compiles it to
  machine code. `make` compiles the modules of `TeXmacs/progs` and packs
  those of the start-up into a boot image (`TeXmacs/boot`); the code of the
  other Schemes is unchanged. All the regression suites pass; a LaTeX
  export runs about 3.7 times faster than on s7 and TeXmacs starts in
  0.7 s instead of 0.9 s. Ported from the work of Joy Yang (nerd-qp/texmacs,
  branch `wip-chez`); see `src/docs/chez`.

## 21 November 2026

- **HTML export: lengths, alignment and paragraphs which hold blocks**: a
  length in pixels lost its unit in the CSS (and the largest of two lengths
  depended on their order), a paragraph aligned to the right was exported
  left-aligned, an error in one export left its state (counters, settings
  of the bibliography) to the next one, and a paragraph which contains a
  table or another block became a `<p>` around it, which browsers break
  apart, losing its margins. Such a paragraph is now a `<div>` of the class
  `tmhtml-p`, with the margins of a paragraph also in titles, compact lists
  and descriptions (#901, #902, #903, #904).
- **femtolisp: no crash of the collector on data nested deep or on a hash
  table which contains itself** (builds with `--with-scheme=femtolisp`):
  the collector copied vectors, closures, hash tables and the tails of
  improper lists by a recursion of C as deep as their nesting, so data
  nested some 100,000 levels deep through them crashed TeXmacs at the next
  collection (only the lists nested in their cars were bounded, #888). Any
  object past 1000 levels is now copied and its contents relocated later.
  A hash table among its own values (directly or through a list) also
  crashed it or was copied twice; it is now copied once. Collections are
  not slower (#908).
- **Files with a star or a colon in their name open from the Finder**
  (desktop applications): a file given by the system (the Finder, the Dock,
  `open`, the command line, the file dialogs of the system, a file dropped
  on a window) was read as a name typed by the user, so that `a*b.tm` was a
  pattern, which opened nothing when another file of its folder matched
  it, and `a:b.tm` (shown as `a/b.tm` in the Finder) a list of two paths,
  which opened the file `a` under a garbled name. The path is now taken as
  it is, in the Cocoa, Qt and Vue interfaces, also in the Open Recent menu
  (a name typed in the file chooser made by TeXmacs, which Vue shows when
  the system has no dialog, is read as before) (#905).
- **Plain text keeps the characters ˙, ¯ and ˘**: text pasted from other
  applications, opened from a `.txt` file or printed by a plug-in session
  turned a dot accent (˙) into a line break, a macron (¯) into a tab and a
  breve (˘) into a backspace, which erased the character before it; they
  now stay characters, and tabs after a symbol such as α are expanded to
  the right column. *Export as verbatim* and the copy as text no longer
  write a ˙ or ¯ of the document as a newline or a tab, so that the text
  comes back as it was, also in the Cork encoding. A text field of the Vue
  interface no longer turns a pasted ˙ into a space. The other plain texts
  (the commit messages of svn and git, the labels and messages of the
  widgets of Qt and Cocoa, raw HTML, the `TeXmacs.scheme` results and the
  `web-javascript` code of the browser version) keep their newlines and
  tabs instead of showing ˙ and ¯, while the text fields still show a ¯ or
  ˙ typed in them; for developers, `cork-text->utf8` and the source
  `"Cork-text"` of `string-convert` convert such text (#866, #439).
- **A text dragged onto a document is inserted as it is pasted**: its lines
  were inserted as one line with a ˙ in place of each line break and a ¯ in
  place of each tab (Cocoa, Vue, also in the browser), and under Qt its
  accented letters were garbled as well. It is now read as a pasted plain
  text: its lines become paragraphs, its tabs spaces, and a ˙, ¯ or ˘ in it
  stays a character. The title of a web link dropped under Qt keeps its
  accented letters too (#918).
- **Vue: the text fields of dialogs which change their content belong to
  their dialog** (Vue interface, desktop and browser): the content of a
  `refresh` or `refreshable` widget was made at its first layout, after the
  window of its dialog, so that a `texmacs-input` in it (the headers and
  footers of the page format dialog, for instance) belonged to no window,
  and Close window or Close buffer in the field did not close the dialog.
  The content is now made with the widget, as in Qt (#776).
- **HTML export: a nested document with a vertical space in a paragraph
  with one too**: the export stopped with an error (wrong-type-arg) when a
  paragraph of a nested document had a vertical space and so did the
  paragraph around it; the two margins are now merged, the larger one
  winning, as for the flat paragraph (#897, #898).
- **Trees nested too deep from Scheme are cut, not a crash**: a tree made in
  Scheme (by a plug-in, a script or a converter) and handed to the editor,
  or Scheme text read by the `scheme:` output of plug-ins, `.stm` files and
  `stm->texmacs`, crashed TeXmacs when it nested some 45,000 levels deep.
  It is now cut where the `.tm` reader cuts (about 2000 levels, after the
  stack left), with `nesting too deep` in its place, which the HTML export
  also shows; a comment at the very end of Scheme text no longer hangs the
  reader (#813, #900).

## 20 November 2026

- **HTML export: deep inline markup and documents in paragraphs in linear
  time**: inline markup around blocks, and paragraphs with documents in
  them, were exported in a time quadratic in their depth (2000 levels: 7 to
  20 s); they now take 0.2 s (#883, #896).
- **HTML export: tabs as the typesetter stretches them**: the tabs which
  cut a line are those the typesetter stretches (weak tabs `first` and
  `last`, weights), so that `wide-centered` and the like are centered; a
  weak tab alone in a `with` keeps its width, and a tab in a nested
  concatenation cuts the line (#883, #896).

- **Vue: the clipboard commands work in headless runs** (desktop, Vue
  interface): a script or a test run with `-headless` lost what it copied
  (copy then paste pasted nothing), since SDL has no clipboard without a
  window. Without a window the copies now stay inside TeXmacs, as in Qt and
  Cocoa, and the clipboard of the system is still never touched; a session
  with a window uses the clipboard of the system as before. The regression
  test runners keep the copies of their runs with a window inside TeXmacs too
  (`TEXMACS_VUE_CLIPBOARD=private`), so that they no longer replace what
  the user copied (#894).

- **Cocoa: headless runs no longer replace the clipboard** (desktop, Cocoa
  interface): a script or a test run with `-headless` put its copies on the
  clipboard of macOS, replacing what the user had copied, and read it back
  after a clear. Without a window the copies now stay inside TeXmacs, as in
  Qt; a session with a window uses the clipboard of macOS as before. The
  test runners give the runs with a window a clipboard of their own
  (`TEXMACS_NS_PASTEBOARD=private`) (#708).

- **Text fields of dialogs and side tools: each opening has its own
  editor** (the macro editor, the search field, the fields of the side
  tools): a field keeps its undo history while its dialog or tool is
  refreshed or made again, starts with an empty history when the dialog or
  tool is opened again, and the same tool in two windows has an editor in
  each, where they shared one. Which editor a field has no longer depends
  on when memory is reclaimed. Text typed in a field stays reachable by
  undo however often the field is made again, and a field that shows
  results no longer piles them up in its history. A dialog whose
  construction fails no longer leaves its fields behind, which the next
  dialog or tooltip could take over; a closed dialog closes the named
  buffers of its fields which nothing else shows, and the grammar dialog
  compressed into a toolbar keeps the buffer of its corrections (#776,
  #838, #887).

- **Cocoa: a buffer whose name has a star opens in a window** (desktop,
  Cocoa interface): a window showing an auxiliary buffer such as
  `tmfs://aux/x*y` stopped with "wildcards only implemented for files",
  since the title bar looked the name up as a pattern of files. Only a file
  on the disk, found by its name as it is, now gets the icon of the title;
  other names get no icon and are not looked up (#790).

## 19 November 2026

- **femtolisp: LanguageTool, the AI translation and very deep documents**
  (builds with `--with-scheme=femtolisp`): a function parameter named
  `return` was taken for femtolisp's special form `return`, so the
  callbacks named so were never called: the grammar check of LanguageTool,
  the translation of AI and the silent evaluation of plugins did nothing.
  A recursion too deep for the stack of C (through `map`, `for-each`...)
  is now the error `stack-overflow`, as in Guile, so the HTML export of a
  document which nests too deep is cut and written with "nesting too
  deep" in red (it was an error and no file); and the collector copies
  the lists nested deep without a recursion of C past 1000 levels (it
  overflowed the stack and crashed TeXmacs, from 45000 levels during an
  export, from 150000 levels otherwise).
- **Dark mode and Programmer mode** (document themes, Document > Theme): two
  new themes for a dark interface. *Dark mode* has a dark grey paper
  (`#2a2a2e`, close to the interface but distinct from it) with light grey
  text, and links, math, cursors, sessions, ornaments, source tags and the
  title and comment boxes of style files in colors chosen for it;
  *Programmer mode* is the same in the monospace font IBM Plex Mono (text,
  code and most math symbols), shipped in `TeXmacs/fonts/truetype/plex`. The
  code of the languages whose colors are fixed (tree-sitter, Python, Java,
  R, ...) and the text colors set by hand (`<with|color|blue|...>`) are
  lightened, with their hue, until they have a contrast of 4.5 with the
  paper, by the new environment variable
  `adapt-dark-colors` (set by these themes only: other documents, and the
  other themes, are unchanged). They are style packages saved with the
  document like the other themes; a PDF comes out dark, as with those.
  Beamer and poster keep their own lists of themes. A screenshot of a
  document in Dark mode is on the features page of the site
  (`features.html`, section *Dark documents*) and in
  `src/docs/upsilon-screenshots.md`.
- **Markdown, LaTeX, Html, BibTeX, Word and OpenDocument files open from
  the Finder** (desktop applications on macOS): the applications declared
  only the TeXmacs files, so that the Finder did not offer TeXmacs in Open
  With for the other documents, and the Dock refused them. They now declare
  the documents of the formats of the Import menu (`.md`, `.tex`, `.html`,
  `.bib`, `.docx`, `.odt`...), as an alternative application, never
  the default one; the files open in their format, as with File > Open.
- **Documents dropped on a document are opened** (desktop applications):
  a Markdown, LaTeX, Html, BibTeX, Word, OpenDocument or TeXmacs file
  dropped from the file manager on a window now
  opens (in a window of its own, unless the window is still the untouched
  one of the start), instead of its name being inserted; images, other
  files and drops with other things in them are inserted as before.
- **A file which TeXmacs cannot read gives a message, not an empty
  document**: a pdf, an image, or a file whose converter failed (as one
  whose program is missing) opened from File > Open, the Finder or the
  Recent menu gave an empty document under its name; TeXmacs now says that
  it could not load the file and opens nothing. Revert and the recovery
  of an autosave file no longer empty the document when the file cannot be
  converted (an empty file is still an empty document), and
  `texmacs -c` no longer writes an empty document (or the document of the
  previous `-c`) for such a file, or for a file which does not exist: it
  says that it could not load it and goes on with the next command.
- **LaTeX, and formulas for MathJax, in linear time**: the LaTeX of a
  formula took a time quadratic in its length when it had long runs
  without a space (`\textbf{x}\textbf{y}...`: 200 KB took nearly 2
  minutes under Guile, now 0.5 s), and in its depth for nested bold
  formulas or nested markup with brackets. The HTML export
  for MathJax of a formula with a macro which calls itself (1 MB of
  LaTeX, converted whole under s7) took nearly 4 minutes; it now takes
  1.4 s. When the macros of TeXmacs are expanded (for MathJax, or with
  the option of the LaTeX export), the macros made of other macros are
  expanded whole: symbols as `<longdownequal>` or `<legeangle>` gave
  `\longequal` and the like outside bold formulas (undefined for MathJax,
  defined in the preamble of a LaTeX document), and line
  notes and numbers, footnote marks and the compact, jump-in and indent
  environments left inner macros too (#885).

## 17 November 2026

- **What is typed in a macro editor can be undone again after the side
  tools are rebuilt**: a named editor in a widget (macro and shortcut
  editors, fields of the side tools) which was made again, as when the
  search tool opens, forgot its undo history, so that the text typed there
  was lost for good. The history is now kept when something was typed
  since the editor was last made; a new content which replaces a field
  where nothing was typed is still not an undo step (#875).
- **Very deep documents no longer crash TeXmacs**: a document nested too
  deep for the stack (tens of thousands of levels, or a value which refers
  to itself, as `<assign|vs|<value|vs>>`) gave a segmentation fault when it
  was typeset or read. The evaluator now shows an error "nesting too deep"
  in its place, and the reader of `.tm` files leaves out the parts which
  nest too deep (beyond about 2000 levels, far more than any real
  document; the limit follows the stack, also on Linux, where it is
  larger, and leaves room for Scheme). TeXmacs then says that parts of the
  file were not loaded, and Save and Save as ask before writing, so that
  they are not lost without warning (#813).
- **Malformed graphics no longer crash TeXmacs**: a 3D object, an effect,
  a `calligraphy` or `penscript`, a `long-arrow`, an empty `gr-group` or a
  `gr-transformation` with wrong children (from a file or a paste) crashed
  the typesetter, hung it or emptied the document; they now show an error
  box (part of #817).
- **Mirrors in a document with two views**: with View > New view (or a
  hidden view), a change to a mirror was not sent to the other mirrors,
  and each tree with an identifier was listed once per view; each is now
  listed once (#833).
- **Replace with a filter is faster** when the occurrences are in the text
  at the start of a paragraph (part of #618).
- **LaTeX import of deeply nested lists**: 20000 nested `itemize` used
  over 3 GB; the paragraphs are now made without copies (4000 levels:
  144 MB instead of 2 GB), and environments nested deeper than 128 are
  left out with a warning, as groups already are (#803).
- **LaTeX import: more commands of formulas**: `\operatorname*` gives an
  operator with limits, `\smash[t]` and `\smash[b]` smash only the top or
  the bottom, the colour of `\textcolor` is read in formulas, `\iint`,
  `\iiint`, `\oiint` and the like are big operators, and the two arguments
  of `\xleftarrow[below]{above}` (and the other extensible arrows) are no
  longer swapped, also in a round trip through LaTeX (part of #780).
- **HTML export: a file included from another directory** keeps its
  content: only the files of the directory of the document were expanded,
  so that the headings, equations and theorems of the others were missing
  and the later numbers shifted (#781).
- **HTML export of a document which nests too deep** (desktop, Guile): a
  macro which calls itself made a tree too deep for the conversion, which
  overflowed the stack of Scheme and wrote no file. The document is now
  converted again, cut at a depth the conversion takes, and the HTML is
  written with "nesting too deep" in red where it was cut: it is either
  whole or cut, never both, and a cut table stays a table (part of #813).
  On Windows, Guile now has a stack limit (11.4 MB of the 16 MB stack),
  so a recursion too deep is an error, which the export catches, not a
  crash (CI of #863, #879).
- **HTML export of deep nesting in linear time**: the weak tabs of a line,
  the vertical spaces of a paragraph and the body of a block were looked
  for through all the levels below each level of a nesting, so that 1000
  nested `<surround>` took minutes; they are now looked for 64 levels
  down. `exists?` ran its test twice on the element found, which made
  inline markup around a block exponential in its depth (#880). Nested
  documents are exported in a time linear in their depth too: 2000 levels
  took 40 s, now 0.1 s (#882).
- **HTML export: a weak tab `<htab|len|last>` alone in its line** is
  exported as a tab; it was always dropped (#881).
- **The option `-X`** is now in `texmacs -h`, in the manual page and in
  the user documentation and the page of the Cocoa interface: in headless
  mode it keeps TeXmacs running after the commands of `-x` and the files,
  for scripts with delayed actions or a server (#841).
- **Windows: no crash at exit** (desktop, Qt): a window deleted while
  TeXmacs was already exiting could make it end with a crash instead of
  its exit status (#776).
- **LaTeX export keeps the non-ASCII characters of code**: in verbatim,
  `alltt` and every code block, a Cyrillic, Greek or Chinese character
  (and any other one outside ASCII) was dropped from the exported file.
  It is now written in UTF-8, or as LaTeX writes it elsewhere with the
  `cork` encoding (`{\cyra}`); the addresses of `\url` and `\href` keep
  theirs in UTF-8 percent codes (#824).

## 10 November 2026

- **Presentations: the footer says when a slide is too tall** (#819, first
  step): when the content of a slide (page medium beamer) is taller than
  the screen, the editor showed a slightly longer page and the full-screen
  presentation hid the rest. The footer now says "the slide overflows the
  screen by 3.2 cm" while that slide is shown. The amount is measured when
  the page is made, for the step of the slide which is shown; a mark of the
  screen's limit on the page and a list of the slides which overflow are
  to follow.
- **The footer says when the file was changed on disk** (#818, first step):
  when another program (an editor, `git checkout`, a sync client) changes
  the file of the document, TeXmacs used to notice only when saving. The
  footer now says "changed on disk: File > Revert reloads it" (or that
  there are changes on both sides) as long as the date of the file is not
  that of the document, looking at it at most once a second. A file put in
  its place with an older date (a backup, `cp -p`) now counts too, also for
  the question "The file has changed on disk. Really save?". For a file
  shared by several TeXmacs windows, only the window that holds the file
  (the one that writes it) says it; its saves, and the saves the others ask
  it for, are not changes on disk, and its File > Revert updates the
  others as a save does. When the file is held by a TeXmacs without a
  window (an agent, a script), the others are not told.

## 9 November 2026

- **The programs started by a session plugin end with it** (desktop, Qt):
  when a plugin such as a shell session ended by itself or after an
  interrupt, the programs which its script had started in the background
  kept running, because the end was noticed before the stop and the group
  of the plugin was no longer known. Its process group is now kept until
  nothing is left of it, and is ended at once (#769).
- **Long lists are written in full**: `write`, `display` and
  `object->string` gave only the first 40 elements of a list or a vector
  and then `...`, as s7 does by default, so that the dump of a document
  with `(write (tree->stree t) port)` lost its paragraphs after the 40th
  without an error. They are now written in full, as in the Guile build of
  TeXmacs (#840).
- **Program code: an opening bracket left without its match is shown at
  once**: when an edit below made the closing bracket of a line disappear
  for the parser (an unclosed string before a `}`), the `{` kept its normal
  colour until its own line was edited; it now takes the colour of errors
  at once, and loses it when the edit is undone (#815).
- **The file dialogs of Linux open inside their folder** (desktop, Vue,
  Linux): the Open dialog (zenity, or the desktop portal) started in the
  folder above, with the folder of the document or the home selected,
  because SDL takes the last part of a location without a final slash for
  a file name; the location now ends with a slash (#665, item 3).
- **Vue: documents opened from the Finder open** (desktop, macOS): a
  double-click on a document, a document dropped on the icon of the Dock
  or `open -a` started the Vue version, or brought it to the front, but
  the document did not open. SDL hands these files over as a drop without
  a window, which was thrown away. They now open as in the Cocoa and Qt
  versions: in the window of the untouched document of the start, else in
  a new window (#768).
- **Sessions on Windows without Qt** (desktop, Vue, Windows): the session
  plugins started by a program (Maxima, Python, a shell...) started
  nothing in the Vue build of Windows, whose pipes were not written. They
  now run their program with pipes, as the command lines do; an interrupt
  does nothing there, as with Qt (#446).
- **An error which comes again no longer floods the terminal**:
  each repeat of the same error printed its whole report, with the
  backtrace, on the terminal, also when the console showed it once only;
  an error raised at every update gave pages of output. The report is now
  printed the first time, then one line at the 10th, 100th... time while
  it keeps coming within 10 seconds (where the backtrace tells the place
  of the error: not on Windows nor in the browser, which print every
  report as before). With Cocoa, an error in the size of a
  canvas moved to another window no longer keeps it from the focus
  notifications of that window, and a bad position no longer hides a later
  bad size in the warnings (#660).
- **The artwork of the themes in the browser** (browser): the shadows,
  frames, papers and textures of the styles (`tmfs://artwork/...`, used by
  the remote file browser and the chat rooms, and by the themes) were asked
  of www.texmacs.org, which does not let a page read them (CORS): only
  their small thumbnails were shown, with a warning at each load. The site
  now has a copy of them, next to the page (`artwork/`), which the browser
  version reads; the desktop is unchanged (#322).
- **Gnuplot without cairo** (desktop): without Ghostscript, the gnuplot
  sessions make PNG plots with the `pngcairo` terminal; a gnuplot built
  without cairo showed only the error "unknown or ambiguous terminal
  type". The session now asks gnuplot for its terminals and uses `png`
  (libgd) instead, else SVG, and its greeting says which (#709).
- **A link to a label of another document shows the label** (desktop,
  Cocoa): following a link such as `other.tm#thm:x` opened the document
  with the cursor at the label, but most of the time the window stayed at
  the start of the document. Before its first update, the canvas of the new
  document was resized and got the focus, which keep the view where it is,
  and this also cancelled the scroll to the cursor which was still to be
  made. A cursor moved to another place is now always brought into view at
  the next update (#816).
- **No crash on an incomplete character at the end of a line**: moving the
  cursor to the right over a line ending in `<#` or `<` without its `>`
  (from a file or a script) stopped TeXmacs with `bad path`; the
  unfinished character is now one character (#823).
- **LaTeX export: link addresses in formulas**: the address of a link, a
  `\url` or raw LaTeX inside a formula were split like math, so that a link
  pointed to `https : / / example.org`; they are now written as in the text
  (#821).
- **A tilde in a formula is typed once** (desktop): in math mode, the dead
  key of the tilde (Option-N on macOS) followed by another key, by Escape
  or by a click gave a second tilde, stacked on the first (the sign
  approx) or beside it. The editor now drops the accent which the system
  sends again at the end of the composition, whatever the interface
  (Cocoa, Vue, Qt) (#795).
- **Live documents: typed text is no longer doubled** (desktop): in a live
  document shown in a window, every other typed character was doubled and
  the next one lost, and the window went apart from the live document of
  the server. The two views of the document announced each change twice;
  it is now kept once (#796).
- **Side tools no longer keep their former contents**: each new content of
  a side tool kept the former widgets, and a text field without a name in
  it left a whole buffer behind (several MB each time). The former contents
  are now let go and their buffers closed, in every interface (Qt, Cocoa,
  Vue, also in the browser) (#776). And a side tool closed before its text
  field was typeset no longer crashes the Qt interface (#825).

## 8 November 2026

- **Source files: a space is as wide as the other characters.** In a source
  file (in Inconsolata, the font of source files, or another OpenType
  monospaced font), a space was as wide as the space glyph of the font, which
  is not a cell of the font: the lines were not as wide as the same text in a
  document, and the cursor, the soft line breaks, the tabs and the columns
  went elsewhere. A space is now a cell, as in a paragraph.
- **Very tall documents in the browser** (browser version): the positions
  are of 64 bits, as in the desktop applications. A document taller than
  about 1300 pages of A4 wrapped around: its last lines were drawn and
  placed elsewhere, and the arrow keys sent the cursor far away. The
  browser build also builds again: the lines of source code
  (`code_boxes.cpp`, `bridge_code.cpp`) were missing from its sources.
- **Cocoa: Spotlight no longer shows the errors of the menus** (desktop,
  Cocoa interface): on macOS 26, each opening of Spotlight computes the
  menus of TeXmacs, and the error of a menu (such as Debug >
  Miscellaneous > Provoke menu error) was shown in the Error messages
  window each time, though no menu was opened. It is now only logged, and
  shown when the user really opens that menu. And an error caught in a
  menu is again 2 messages (the "caught in a menu" line, then the
  exception with its report), not one message for each line of the
  backtrace (#792).

## 5 November 2026

- **HTML export: formulas as static pictures, typeset by TeXmacs** (desktop):
  a new choice in **Preferences → Converters → TeXmacs → Html** (static SVG,
  MathJax, MathML, images or HTML tables) replaces the separate toggles. With
  static SVG, each formula is drawn as TeXmacs typesets it, in the fonts,
  macros and colours of the document; the page needs no MathJax, no scripts
  and no web fonts. Long formulas wrap, links in formulas work, the search of
  the browser finds formulas by their LaTeX and a copy gives them as `$...$`,
  and a page read back into TeXmacs gives the formulas again (#770).
- **Shared files show that they are shared.** The footer of a window says so as long as
  the file is shared with something ("Shared: hosting, 2 windows", "Shared: joined", "Shared with
  agent 1234 (propose), 1 proposal"; nothing for a file hosted alone), and a file open in another
  TeXmacs that this one could not join says "Not shared". In the window that hosts a file with an
  agent the focus bar has a compact group: the agent (with "busy or not answering for N s" or
  "disconnected" when it is not fine; the host pings its agents every two seconds, `ping`/`pong`
  on the local link, and silence is shown only for a peer that has answered a ping), the mode (the
  same actions as Tools > Agents), the number of pending proposals with previous and next, and a
  `...` menu (accept or reject the proposal here, all, Check connection). It fits in 800 px.
  Nothing is computed for a file that is not shared; a host nobody has joined polls every 100 ms
  instead of 20. Test `tests/mcp`
  `gui-host`. See [shared-files.md](shared-files.md).
- **Agents on a shared file: modes, proposals, the host's filter** (desktop
  applications; step 4, stage A, of the MCP server design). When the person's
  TeXmacs hosts a file that an agent (`texmacs --mcp`) edits, the person decides what
  the agent's edits become, per file, from **Tools > Agents**: `propose` (the
  default: each edit is kept as a proposal in the document, old and new version side
  by side with the markup of Version > Compare, to accept or reject there or with the
  Version tools; the agent hears of the outcome), `direct`, or `read-only`. The host
  also applies the content rules of the MCP server to the agent's patches itself, so
  an agent that bypasses `texmacs --mcp` is filtered too; a refusal says the rule, its
  level and the content. New tools `list_proposals` and `withdraw_proposal`,
  `agent_mode` in `list_documents`, and the edit tools answer `proposed`. A saved
  file with pending proposals holds both versions. Also fixed: under s7 a shared
  document of more than 40 blocks was cut when it was sent to a participant. See
  [mcp-server.md](mcp-server.md) and [shared-files.md](shared-files.md); tests
  `tests/shared` (`agent`, `agentplain`, `malformed`, `agentmode`) and `tests/mcp` (`propose`). Hardening: a patch with a malformed path no longer kills the host (shape check, and `is_applicable` answers false in C++), inverses sent by participants are recomputed, a headless participant is treated as an agent until the person marks it, an agent's Save is refused outside the direct mode, and the mode chosen is kept when the file is handed over. Integer overflows in the applicability tests of modifications (C++) no longer kill the host, a participant checks what its host sends, and a fuzz scenario runs random patches through the patch functions. Messages nested more than 1500 levels are dropped before they are read, a patch with a cursor change from another process is refused, and the editor no longer crashes on cursor data that is a string. A patch that leaves a tag with a number of children it cannot have (an `ornament` with none) is refused, and the typesetter and the cursor correction no longer crash on such trees (found by a fuzz of patches applied to a real buffer). Tables with a string for a row, empty tables and curves whose points differ in dimension no longer crash the typesetter, and a patch that changes a compound into a string label is refused.

- **A file that could not be joined is read only** (desktop applications). When another
  TeXmacs holds a file and the server (or a window) cannot join it (it does not answer,
  refuses the welcome, or the document cannot be shared), the file is opened from the disk
  without sharing and stays so for the life of the buffer: an agent in it is read only
  (`agent_mode` `read-only`, a note in `open_document`, edits and `save_document` refused;
  it must close and reopen the document), and a Save in a window of the person that did not
  join is refused with a message, so that it never overwrites the file of the window that
  holds it. Every save, export and Save as checks the lock of the file, whatever the
  preference. Before, such a file was opened with `agent_mode` `direct` and its save
  replaced the person's file. See [shared-files.md](shared-files.md) and
  [mcp-server.md](mcp-server.md).
- **An agent can join a file saved by the person's TeXmacs, with messages.** A saved file
  has an empty initial environment in the welcome of its host, which the arity check
  refused, so every join failed and the agent got the file alone in `direct` mode. Now
  it joins; a message in the footer of the joining window and one in the host's window
  say that an agent joined (Tools > Agents).
- **Shared files are on by default** (desktop applications): a file open in
  several TeXmacs windows or processes of the user stays in sync. To turn it off:
  Edit > Preferences > Other > "Share files open in several TeXmacs windows"
  (it applies to the files loaded afterwards). Batch conversions
  (`texmacs -c`) never share.
- **Help > AI agents (MCP server)**: new help pages on installing and using
  `texmacs --mcp` (connecting Claude Code and Claude Desktop, the tools, working
  with the agent on an open file, the content rules, troubleshooting).

## 4 November 2026

- **Source files and texts open as a block of lines**: a source or text
  file is typeset as one block of monospaced rows, not as a paragraph per
  line, so that large files open and edit quickly (a key in a C file of
  200000 lines takes 14 ms instead of 50 ms, and Return 16 ms instead of
  150 ms; in paper mode a key 270 ms instead of 360 ms).
  Tree-sitter colours, the language servers, folds and markup in a line
  work as before. Tabs and control characters are kept and saved as they
  were; Format > Source code shows the invisible characters and can shrink
  formulas or images to the height of a line. Format > Source code > Lines
  of code switches a document between lines and paragraphs, and Preferences
  > Convert > Verbatim can open files with a paragraph per line. LaTeX
  exports the tabs of source files as spaces.
  Files saved as TeXmacs documents open in other versions as ordinary
  paragraphs (#710, #797).
- **Up and Down in very long documents** (more than about 1300 pages) no
  longer jump to a wrong line.
- **Typing in a long file which tree-sitter cannot cut into parts** (for
  example indented statements at the top level of a C file, none of which
  starts a line) no longer parses the whole file again at each key, and
  opening it parses it once instead of twice: a key in such a file of
  200000 lines took about 1 s, now 0.4 s.
- **A key in a long program file** no longer copies the colours of all its
  lines: about 11 ms less per key in a C file of 200000 lines (55 to 44 ms
  as paragraphs, 17 to 10 ms as a block of lines, #798).
- **`texmacs --mcp`** (desktop applications, first step, read only): TeXmacs
  as an MCP server over stdio for an agent such as Claude Code
  (`claude mcp add texmacs -- texmacs --mcp`). A headless TeXmacs which speaks
  JSON-RPC on its standard input and output (everything else goes to
  `system/mcp.log` of the home) and exits when the input ends. Tools:
  `list_documents`, `open_document`, `get_outline`, `read` (as `text`,
  `texmacs`, `stree`, `latex` or `markdown`, cut at a size, with handles and
  hashes of the blocks), `find` and `get_references`. With shared files on, a
  file the person has open is joined and the agent reads their latest edits.
  `TEXMACS_MCP_ROOTS` limits the folders it opens. Editing (second step): `replace`,
  `insert`, `delete`, `edit_text` (change a word keeping the markup), `undo_agent`,
  `save_document`, `close_document`, `create_document`; each call is one undo step,
  all or nothing, with `expect` (the hash read) giving a `conflict` instead of
  overwriting a change of the person; in a shared file the agent is a participant
  whose patches the person's TeXmacs applies as another author (the person's undo
  skips them) and may refuse, which the tool reports; answers carry a note when the
  document changed. `TEXMACS_MCP_READONLY=1` turns editing off. Also: an undo in a
  headless Qt process no longer crashes, and a participant applies the patches of
  another participant with the author of their sender. See
  [mcp-server.md](mcp-server.md) (it also says how to register the server in Claude
  Code and in the Claude desktop app); tests in `tests/mcp`. The content filter
  protecting the person from markup written by the agent has static rules besides
  the checks of the expanded content: the definitions of the document (`assign`,
  `macro`, `set`...) cannot be edited, content may not call a macro of the document
  or of its style that passes an argument on to a link, a file, a script or a macro
  name (except a table of standard macros: sections, lists, folds, title blocks), and
  errors of the evaluator refuse the content.

## 3 November 2026

- **Shared files** (desktop applications, off by default; on by default since 5 November 2026): with the
  preference `share-open-files` set to `on`, several TeXmacs processes of the
  same user which open the same `.tm` file stay in sync, with no server. The
  process which opens the file first hosts it and writes it; the others join it
  and get its document instead of reading the file, send their changes to the
  host, and ask it to save. An interactive TeXmacs hosts rather than a headless one
  (hosting moves to it from a headless one); when the host closes the
  file, or dies, the next participant takes over. Not on Windows. See
  [shared-files.md](shared-files.md). First part of the shared files of the
  [MCP server design](https://github.com/mgubi/texmacs/wiki/MCP-server-design);
  the style and the initial environment (packages, page setup, language,
  fonts) are shared with the text; there was no menu for the preference (a toggle in
  Edit > Preferences > Other was added on 5 November 2026), and there are no cursors of the other participants.

- **Cocoa: `-headless` works** (desktop): the Cocoa build ignored the option,
  so `TeXmacs -headless -x ...` showed its windows and its icon in the Dock
  and quit only on `(quit-TeXmacs)`; it now runs without a window, as the Qt
  and Vue builds do, and quits after the commands given with `-x` or `-c`
  (use `-X` to keep TeXmacs running, for instance for a script with
  delayed actions or a server, #841);
  a dialog or the print panel asked for by a headless script is answered as
  cancelled instead of waiting.
- **Closing a program file** gives back the memory of its colours and its
  syntax tree: they stayed in the cache of tree-sitter until newer files
  pushed them out, about 5 MB for each close and reopen of a one-line 438 KB
  JavaScript file, 11 MB for a file of 12000 lines (#765).

- **Names with a `*`**: opening a file name with a `*` (`dir/*.tm`) opens
  the one file that matches, or says how many match, instead of stopping
  TeXmacs, and files whose names contain a `*` can be opened and linked to
  (#790). A web link with a literal `*` must write it `%2A`.
- **`file:` links on Windows** open the same document as the plain path,
  not a second copy with a wrong name (#794).
- **Links with a wildcard or a `file:` address**: a link whose target has a
  `*` (`dir/*.scm`) no longer stops TeXmacs: it opens the file when one
  matches, offers the choice when several do, and says when none does
  (#771). A `file://` link with a line, such as `file:///a/b.scm?line=3`,
  opens the file at that line instead of an empty document (#772).

## 2 November 2026

- **A question before a very large source file** (desktop applications):
  opening a source-code or plain-text file of 5 MB or more from File >
  Open, the recent files, a link or the system first asks whether to open
  it, because it may take a long time and a lot of memory; No is the
  default and leaves everything as it was. Scripts and files named on the
  command line don't ask, except a file passed to a TeXmacs already running
  under Qt, and neither does a page opened in the browser version (#710).
- **Scripted runs no longer crash on exit on Windows** (Qt): `texmacs a.tm
  b.tm -q` and similar runs did their work, then ended with a segmentation
  fault, since the fix of the memory of closed buffers.
- **The dark surround of the pages** (Cocoa): in the dark appearance the
  background around the pages, grey in the light one, is the dark tone
  30,30,32 of the Vue interface (it stayed mid grey). It follows the
  preference "gui theme" (light, dark or default) and the appearance of
  the system while TeXmacs runs, in the windows already open too. The
  frame of the pages reads `tm_background` at each repaint instead of at
  typesetting (shared code; not checked on Qt or Vue).
- **Less memory in some runs** (Scheme heap): the heap of cells of s7 was
  quadrupled, from 8M to 32M cells (0.9 to 2.5 GB of memory), in about half
  of the runs of the test suites `kbd-menu` and `search`, when C++ was
  building a Scheme list just as the free cells ran out; a heap never
  shrinks. It now grows by an eighth then (s7 patch 0008, #719).
- **Documents opened from the Finder** (macOS, Cocoa and Qt): the first
  document opened from the Finder, the Dock or `open` during a session
  replaced the document of the current window, which stayed loaded without
  a window (Go > Hidden). It now takes the place of the buffer only while
  that is still the untitled, unmodified one of the startup; else it gets a
  new window (part of #739). The Vue build is not changed here.
- **The commit a build comes from** (desktop, #753): `TeXmacs -v` prints
  `Revision ebf1221c79 2026-11-01T00:41:00Z` (the abbreviated commit and its
  time in UTC) instead of `SVN version Custom ...`, and so do
  `(texmacs-version-release "revision")` and Help > About > Summary. On macOS
  the `Info.plist` has `CFBundleVersion` `ebf1221c79`, with
  `CFBundleShortVersionString` still `2.1.5` (displays of "short (bundle)"
  read `2.1.5 (ebf1221c79)`). The
  commit is read from git at each `make` (and each CMake build) and only the
  file `System/Boot/build_revision.cpp` depends on it; with no git or in a
  source tarball nothing changes (`Custom ...`).
- **The revision in Help > About > Summary in every language** (#791): the
  German, Spanish, French and Italian pages of the summary now have the
  Revision row too (Revision, Revisión, Révision, Revisione), after the
  version, as the English and Chinese ones since #753.
- **Cocoa: the menus which macOS computes by itself** (desktop, Cocoa
  interface): when macOS computes all the menus without opening them
  (Spotlight, Apple Intelligence), the error of a menu, such as the
  deliberate one of Debug > Miscellaneous > Provoke menu error, no longer
  fills the Error messages window; it is only logged, and shown there when
  the user really opens that menu. The window queries of the View menu
  (header, icon bars, side tools, status bar) answer "hidden" for any
  window without a header, not only for the embedded editors of the console
  (#720).

- **The question dialog on Wayland** (Vue, Linux): with software OpenGL on
  mutter, sway and weston, the first frame of a new window was presented in
  a buffer of its first size (200x200), spread over the real size of the
  window: black, with its contents flattened at its bottom, as in #376. A
  frame presented for another window size than the one before is now drawn
  and presented once more. Not confirmed on GNOME with a GPU, where #376 was
  reported: this may not be the whole of it.

## 1 November 2026

- **Ghostscript in the packages, Aspell in the Windows ones** (desktop): the
  macOS applications (Cocoa and Vue, both architectures; Qt, Apple silicon
  only), the Windows bundles and installers (Qt and Vue) and the AppImages
  bring Ghostscript 10.07.0, the program TeXmacs runs to show EPS and
  PostScript images and for PostScript output, with its fonts built in:
  nothing to install, and it changes nothing outside the package. TeXmacs
  runs the `gs` of its own folder before the one of the system (what the
  checks of the CI run is an EPS image in a document, not a plug-in). The
  Windows packages also bring the spell checker Aspell 0.60.8.2 (linked into
  TeXmacs) and dictionaries for English, French, German, Spanish, Italian,
  Portuguese (both), Dutch, Russian, Polish and Ukrainian, in `aspell-0.60`:
  spell checking works without installing anything. In the Qt build the
  other languages go to a Hunspell or an Aspell which the user has installed,
  as before; the Vue build of Windows cannot run programs through pipes, so
  it has only these eleven languages. The licenses (Ghostscript is under the
  AGPL 3) and where the source archives will be (the release
  `upsilon-sources`, made by the first build of `upsilon_ci`) are in
  `misc/licenses/README.md` of the TeXmacs folder. The Linux `tar.gz` files
  still use the `gs` of the system. On Windows: the conversions made with
  `gs` (an EPS image into the PDF, PDF into PostScript) did not wait for it
  and looked for their result before it was written, with any `gs` (every
  64-bit Windows build runs a command without waiting for it when the output
  is not asked); `gs` of the package keeps its temporary files in the folder
  of `TEMP` (`TMPDIR` is set for TeXmacs and the programs it starts, which
  read it before `TEMP`: Python...), or, when that name has letters outside
  ASCII, in its short name or in `%SystemRoot%\Temp`. Limits: `gs` of the package
  opens its files with the ANSI functions of Windows, so with a user name (the
  home of TeXmacs, or the folder of TeXmacs) with a letter the ANSI code page of
  the system cannot represent (Cyrillic on a Western system; u with a diaeresis is fine on one) TeXmacs runs the `gs` which is installed in Program Files, if there is
  one (the choice is tested in the CI with a stand-in program; a real `gs` with
  such names is not), else the one of the package, which cannot convert; a `gs`
  which writes a lot of messages still stalls TeXmacs for 30 s (#655); the
  `gs.exe` is not called `gswin64c.exe`, so the TeX tools which look for that
  name (`epstopdf`, `ps2pdf` of a TeX distribution) do not find it (#662).

- **Images with an effect in Vue**: an image or a pattern with an effect
  (a recoloring, say) was read after it had been freed, which gave wrong
  colors and sometimes a crash. Found by the tests of the page background.

- **Shell scripts** (desktop): a `.sh`, `.bash` or `.zsh` file opens as shell
  code, as a `.lua` file opens as Lua code: highlighting by tree-sitter,
  structured editing and the language server, and it is saved byte for byte
  (the `#!` line, the tabs, the last newline), where it was a plain text
  document before, with its tabs expanded (#734).
- **The macOS Qt package** (desktop): it declares macOS 15.0 as its minimum
  (any macOS 15), which the bundled Homebrew libraries need, instead of the
  version of the machine which built it (15.8.2). No Mac with macOS 13 or 14
  could run it, and none is now told it can; the build checks that no
  bundled file needs more than the declared minimum (#733).
- **Paste over a selection**: several paragraphs or a block no
  longer lose the selection. Next to a hidden, frozen or ignored tag the
  paragraphs go at the border of the tag, and over a selection of cells which
  cannot take paragraphs nothing changes and a message says so (#711).
- **Return at the start of a line**: Return and the insertion of
  paragraphs or blocks at the start of a line which begins with a hidden tag
  no longer abort TeXmacs, nor does a selection ending at the border of a
  table (#712).
- **Documents with only hidden content**: a document made only of
  hidden content (or empty, or `ignore` only) is typeset as an empty page and
  keeps its text, instead of being silently replaced by an empty document; a
  document with no paragraph gets an empty one. When a typesetting failure
  still resets a document, a dated copy is first saved in `system/recovered`
  of the home folder, the footer says so, Save asks before overwriting the
  file, and autosave skips the buffer (#704).
- **Page decorations and backgrounds**: header and footer (and the watermarks
  and background images they hold) are drawn below the text (#609). A
  background picture or pattern with transparency starts from the paper on
  screen and no longer shows a checkerboard (#616), and a "Base color" can be
  chosen in the pattern and background picture selectors: it is painted under
  the image, opaque, on screen and in print, and stored as a 5th argument of
  `pattern`.
- **Source view without the TeX fonts**: the brackets and bars of the tags are
  no longer letters (`<em|word>` instead of `hemjwordi`); a sound box takes
  the x-height of the current font, not that of cmr (#436).
- **Export and print failures** (desktop): a failed conversion to LaTeX or
  another format writes no file and is reported, also for Export as PDF,
  printing and Export as PostScript, and an image which could not be written
  is named in the message (#705). A `%` in the name of an image is written so
  that LaTeX reads it, on Windows an absolute image name is written as
  `D:/...`, and on Windows a folder can be removed by `system-rmdir` (#706).
- **Linux, Qt 5** (desktop): a platform asked for by `QT_QPA_PLATFORM` is kept
  (#732).
- **The old page breaker** (internal): with "New style page breaking" off, it
  no longer changes the lines kept by the typesetter in place (#664).

- **Structured merge of documents** (desktop): fewer spurious conflicts. A
  block removed or changed by one side next to a block changed by the other,
  and an edit next to a new paragraph of the other side, now merge cleanly.
  Fewer silent mistakes as well: paragraphs are only merged word by word if
  they share enough real words, changes of neighbouring words of a paragraph
  conflict, each side removing one of two neighbouring paragraphs conflicts,
  and in a long list of changed paragraphs a conflict stays with its
  paragraph (#676).

## 31 October 2026

- **Replace and paste** (desktop): several paragraphs next to a hidden tag are
  no longer lost, and that tag stays hidden; where paragraphs cannot go, the
  match is left with a message, and an insertion changes nothing and keeps the
  selection (#675).
- **Copy to LaTeX on Windows** (desktop): the name of an image keeps its drive
  (`D:/a/...`), and a name in `\includegraphics` stays on one line (#717).
- **Clipboard** (desktop): the clipboard commands no longer crash under
  `-headless` (#708).

- **LaTeX and HTML export** (desktop): no crash with an embedded image on
  Edit > Copy to > LaTeX or with a target which cannot be written; the images
  always go next to the exported file, also from scripts and under any name;
  a copy to the clipboard never overwrites a different file, reuses the file
  of the same image, says where it is, and names an image which exists; a
  linked image is found when exporting to another folder (#697).
- **macOS: the applications linked against the current SDK** (desktop,
  Cocoa and Vue): the disk images were linked against the SDK of macOS 13,
  their minimal version, so macOS gave them the behaviour of macOS 13 (for
  instance blank plots, #582); they now use the SDK of the build machine,
  and the minimum version stays macOS 13.0 (#662).
- **Gnuplot: PNG plots without Ghostscript** (desktop): the gnuplot
  sessions make PNG images, and say so at their start, when Ghostscript
  (`gs`), which TeXmacs needs to show EPS images, is not installed; before,
  each plot showed as a question mark. The documentation of the Gnuplot and
  Maxima plug-ins says that their plots need Ghostscript (#662).
- **Structured merge of documents** (desktop): the style packages and
  the settings of the document (initial environment) of the other side
  are no longer lost, in *Resolve conflict* and in the Git merge driver (a
  setting changed on both sides keeps Git's ours, and the message says
  which);
  in a folder which is not trusted, *Merge documents structurally* says
  that nothing was installed instead of reporting success; while
  resolving a conflict, Version › Retain offers *Keep my version* and
  *Keep their version* instead of Old and New version, which keep your
  version also during a rebase, where Git swaps ours and theirs (#676).
- **Cocoa: the scroller of the icon bars in two columns** (desktop, Cocoa
  interface): when the scroll bars are always shown (System Settings) and the
  columns at the left or the right of the document are taller than the
  window, the bar widens by the width of the scroller, which no longer
  covers the last column (#683).
- **Cocoa: a console which opens by itself leaves the focus to the document**
  (desktop, Cocoa interface): when a warning opens the "Error messages" window,
  the document stays the window in use, and what is typed or asked for next goes
  to it, as in the other interfaces. A click in the console gives it the focus,
  and a console opened from the Debug menu takes it at once (#679).
- **Cocoa: the colors black, white, red...** (desktop, Cocoa interface):
  these colors of the program were transparent. A text with an unknown color
  name was invisible, on the screen and in a PDF: it is black now, as in Qt;
  the unknown colors of graphics are black too, and the informative flags
  in brown (of a `no-break`, an `if-page-break`...) are shown, as in Qt
  (#656).
- **Definitions in very large files** (desktop and browser): Definitions and
  Go to definition no longer take gigabytes of memory on a file with
  thousands of definitions on one line, which could freeze the machine. The
  page Outline no longer keeps a copy of itself at each edit; it shows the
  first 5000 definitions and says so.
- **The menu Focus in source files** (desktop and browser): in a `.cpp`, a
  `.py`, a `.scm`, a `.json`... it now has the entries for program code
  (Definitions, Outline, Go to definition, Folds, the syntax and server
  entries), as in a code block. The definitions of a large file are found
  much faster (6666 functions: 40 ms instead of 2.7 s, also for the page
  Outline and Go to definition); the submenu Definitions shows the first 500
  of them, then More definitions, which opens the page Outline (#698).
- **The menu Focus in code blocks** (desktop and browser): its entries for
  program code (Definitions, Outline, Go to definition, Folds, the syntax
  and server entries) are back; they were lost at each start, and TeXmacs
  no longer prints the warning "conditional master routine
  focus-extra-menu" on the terminal, nor the one of `parser-feature` when
  the first file is a JSON file (#684).
- **Search and Replace next to hidden content** (desktop): a replacement
  next to a hidden (folded) tag stays in its place instead of going inside
  the tag (#590); going to a hit inside hidden content shows it in a step
  of undo, so that undo hides it again, and the search goes on after it,
  also in Replace one, which stays one step of undo (#591); a pattern made
  only of a wildcard no longer leaves "Match left" on a theorem or a table
  cell alone in its paragraph (#589).
- **Replace All next to blocks** (desktop): Replace All always ends, also
  on a document of empty paragraphs which a pattern of empty paragraphs
  matches, and a match next to a block (a theorem, a table) which the
  replacement keeps is replaced instead of left (#687).
- **A change of style in every view** (desktop): a package added by the
  document itself (natbib for a bibliography) reaches all the views of the
  buffer, not only the current one (#535).
- **A `raw-data` tag without arguments** (desktop): saving a document with
  it no longer crashes TeXmacs (#685).
- **Hyphenation of Bulgarian, Russian and Ukrainian** (desktop and
  browser): the decoding of the hyphenation patterns stops at the end of
  its string, instead of reading past it (#686).
- **A tag named `string`** (desktop): a tag or macro named `string` works
  like any other; it no longer gives random content or crashes when a
  document with it is loaded (#678).
- **LaTeX import: `\string` and deep nesting** (desktop): `\string` gives
  its next token as text, as in TeX (no more random byte from
  `\string{`), a math `\backslash` alone is kept, and groups nested more
  than 128 deep are skipped with a warning instead of crashing (#658).
- **Cocoa: TeXmacs goes on after an error in a scroll** (desktop, Cocoa
  interface): an error during an update forced by AppKit (a scroll or a
  resize of a document, a change of the appearance) is reported as before,
  but TeXmacs no longer stops updating its windows and running its
  commands afterwards. The checks of the Cocoa interface
  (`tests/cocoa/check.sh`) also cover the dialogs with negative sizes and
  such an error (#666).
- **Rotated text and big glyphs** (desktop and browser): rotations and
  the other transformations of `gr-transform` are drawn the right way round
  by the GPU renderer (Cocoa and Vue) and by the MuPDF renderer (the CPU
  path of Vue and of the browser), which turned them the other way and
  displaced them; a big wide brace (an overbrace of 26 terms at zoom 6) no
  longer stops TeXmacs with "out of memory" (the sizes of the glyphs were
  16-bit numbers); big glyphs with an outline are no longer dropped under a
  transformation or a pattern; and the textures of big glyphs over their
  bound release the least recently drawn ones instead of the whole cache
  of glyphs (#659).
- **Cocoa: very tall documents, the console, the View menu** (desktop,
  Cocoa interface): a document taller than 5,000,000 points (a few hundred
  pages at a high zoom) could not be scrolled to its end; the frame now
  goes up to 10,000,000 points, and a taller document gets a warning
  instead of being cut silently. The console opens at its last message
  even when no window of TeXmacs has the keyboard focus, and the View menu
  no longer fails ("Error in menu") when it is built while the console is
  the current editor (#661).
- **Cocoa: tooltips on the icon bars** (desktop, Cocoa interface): the
  buttons of the icon bars show their balloon text as a tooltip again; the
  hover highlight of a button removed the tracking areas of its tooltip
  (#637).
- **Windows: the output of commands in UTF-8** (desktop): the output of
  the programs TeXmacs runs (git, pandoc, Python, the LaTeX tools...) is
  read as UTF-8 when it is valid UTF-8, and in the OEM code page of the
  system otherwise; before, accented letters in it came out garbled, e.g.
  in the log of Git (#641).
- **Replace All faster without a filter** (desktop): searching without a
  filter, with an empty one, or in a source document no longer searches
  the paragraph again at each hit, about 1.5 to 1.8 times faster in long
  paragraphs (part of #618).

## 30 October 2026

- **HTML export with MathJax: accents and aligned formulas** (desktop):
  the ring accent is written `\mathring`, the inverted breve
  `\overparen`, the accents below a formula with `\underset` and the
  braces over or under it with `\overset`/`\underset`, all known to
  MathJax; an `aligned` (or `split`, `alignedat`...) inside an equation
  becomes `\begin{aligned}` instead of the unknown `equationsbase`, and
  `gathered`, `subarray` and `eqnarray*` inside a formula are kept
  (#607, #611).
- **Shell sessions: the interrupt message** (desktop): interrupting a
  command of a shell session shows the red "Interrupted TeXmacs shell"
  again, never the raw text `(with "color" "red" ...)`, which appeared
  when the interrupt came at a bad moment on a loaded machine (#646).
- **The Git merge driver finds TeXmacs on Windows and Linux** (desktop):
  the command which Git runs to merge `.tm` documents structurally now
  calls `texmacs.exe` of the Windows installer and bundle (with `/` in its
  path, for the `sh` of Git for Windows), the `texmacs.bin` of a `make
  install` (under `TEXMACS_BIN_PATH`) and the AppImage itself (not its
  temporary mount point); before, it fell back on a `texmacs` which was
  not on the `PATH` (Windows) or got a wrong `TEXMACS_PATH` (`make
  install`, AppImage) (#645).
- **Cocoa: errors reported in more places** (desktop, Cocoa interface):
  an error in the drawing or the layout of a window, in the notifications
  of the windows (also while a window closes), in a drop from another
  application, in the text of an input method or in a pop-up window is
  reported in the console instead of ending TeXmacs or being dropped
  without a word, and the sizes which AppKit would refuse are replaced by
  safe ones, with a warning on `debug-aqua`. New checks
  (`tests/cocoa/check.sh`, run on the Cocoa disk image) cover a French
  dialog title, closing the console and an idle console (#621).
- **Version control with spaces in the names** (desktop): the commands
  of Subversion quote their arguments, so that a file in a folder with
  spaces in its name, or a commit message with quotes, `$` or accents,
  reaches `svn` unchanged, also on Windows, where no shell splits the
  command line (#636). Git, which TeXmacs runs without a command line,
  is now checked in a repository with spaces in the names of its folder
  and files, and an accent in a file name (the names in the status list, renamed
  files, a commit message in Cork given to Git in UTF-8), and the checks
  also run on Windows, with the native Git (#625).
- **No false warning of a typesetting loop**: zooming or resizing a
  window for seconds without a key or a click (a pinch, a live resize, a
  zoom by a script) no longer warns that the document "was typeset again
  from scratch ... a loop?"; a real loop, which comes back to the same
  sizes, is still reported (#621). In the Cocoa interface, the item
  "Error in menu" is translated, and any kind of error in a menu is
  caught (#624); the scroll bar of the consoles and of the fields is an
  overlay one, which hides no text, and a console scrolled to its end
  stays there when its window is resized.
- **Cocoa: the consoles scroll** (desktop, Cocoa interface): the editors
  inside a window (the consoles, the search and replace fields, the other
  `texmacs-input`) have a scroll view of their own, as in the Qt
  interface: the wheel and the trackpad scroll them, with a scroll bar
  when the text is longer, and the console keeps showing its last
  messages. The console opens at two thirds of the screen instead of the
  whole screen, and stays resizable.
- **Cocoa: an error in a menu no longer aborts TeXmacs** (desktop, Cocoa
  interface): a menu whose computation fails (such as Debug >
  Miscellaneous > Provoke menu error, computed with all the menus when
  Spotlight opens) shows a disabled item "Error in menu" and the error
  goes to the console, as in the Qt interface (#624).
- **Wide braces drawn by the GPU**: the wide over- and underbraces of a
  long formula and the other glyphs of more than 512 pixels which have no
  outline (they are assembled from pieces by a virtual font) are drawn
  by the GPU renderer, as tiles of their bitmap; they were missing from
  the canvases of the Cocoa interface drawn by the GPU and of the Vue
  port (desktop applications and browser) (#623).
- **Cocoa: errors reported instead of silent**: an error in an action of
  the interface (a menu, a button, a delayed command, the closing of a
  window...) is reported in the terminal and the console of errors, and
  TeXmacs goes on, instead of aborting or of ignoring it without a word;
  a document typeset again and again without any input (a loop) gets a
  warning naming it; the conversions of texts for macOS which fail say so
  on the debug channel `debug-aqua` (#621).
- **Cocoa: still consoles and search fields** (desktop, Cocoa
  interface): the editors inside a window (the consoles, the search and
  replace fields, the other `texmacs-input`) were typeset again from
  scratch at each update, with their page trembling and about one core of
  the processor busy; they now keep the size of their place in the window
  and are typeset only when something changes (#620).
- **Hidden definitions in tables and floats**: what a hidden part
  (`hidden`, `hide-preamble`) assigns in a table cell whose lines are
  broken, or in a float, holds for what follows, as when it is not
  hidden: a macro defined in a hidden preamble inside the abstract of
  `tmarticle` was undefined in the text of the abstract (#503).

## 29 October 2026

- **Japanese and Korean text**: the kanji of a Japanese text (and the
  hanja of a Korean text) come from the Japanese (Korean) font of the
  system, as the kana (Hangul) next to them, instead of the Chinese
  fallback; with the fonts which the menus set for Japanese and Korean
  documents, the CJK characters are no longer shrunk to 70-80% of their
  size (#196).
- **Replace with wildcards, continued**: Replace All after a Replace no
  longer replaces again inside the replacement just made; Replace All
  works with more than 10,000 hits; in ordinary text, a hit which Search
  shows across formulas is replaced whole, by Replace and by Replace All
  alike (#596).
- **Cursor positions from scripts**: a `go-to` to a position which is not
  in the document (below a text, out of range, the document itself) puts
  the cursor at the closest valid place, and the next key no longer
  crashes TeXmacs (#599).
- **LaTeX import of plain text**: a source which is only text, without
  `\begin{document}`, no longer crashes TeXmacs, and a source of one
  paragraph keeps its commands (`\emph{b}` gave `b`) (#608).
- **Views**: the numbers of the views are never given again after a
  rename, and a window whose only view is deleted shows a view of another
  buffer instead of staying empty (#610).
- **Commands run in the background** (the requests of the AI sessions
  through the curl program, `async-eval-system`): their real exit status
  and their errors reach TeXmacs, so that a failed request is reported
  as such; an interrupted answer stops its command at once; the new
  `async-eval-system-full` gives the exit status, the output and the
  errors of a command (#437).

- **Views and windows**: deleting a view shown in a window, or the
  current view, no longer leaves TeXmacs with a pointer to a deleted view
  (crashes and hangs afterwards); the views of a renamed buffer get names
  of their own, and Window > Clone window after File > Save as no longer
  quits TeXmacs (#559, #560).
- **A cursor path below a text** no longer makes TeXmacs hang when it
  reports the error (#592).
- **LaTeX import**: sources which end too early (a `\` or a command
  without its argument at the end, a `$` at the end) are no longer read
  past their end (#561).
- **Plots of the sessions in the Cocoa build** (desktop, Cocoa): the
  plots of gnuplot, Maxima and Sage, and any PostScript (`.ps`, `.eps`)
  image, were blank, only their space reserved. macOS no longer draws
  PostScript, and the application took the empty image which macOS
  still gave for it; PostScript is now converted with Ghostscript, as
  in the other builds, which requires Ghostscript (`gs`, e.g. from
  Homebrew) (#582).
- **The file dialogs of the system on Linux** (Vue, desktop): Open, Save
  and the other file choosers show again the dialog of the desktop (its
  portal, or zenity) rather than the file chooser of TeXmacs. SDL gave
  zenity labels for the buttons which zenity 4 refuses ("Could not run
  zenity: exit code 255"), and the SDL of the Linux packages was built
  without D-Bus, hence without the desktop portal (#456).
- **Clicks and selections in long documents**: a click at the right of
  a line (after the square which ends a proof) or at the left of the
  lines no longer puts the cursor at the end or the start of the
  document, and a selection dragged there no longer becomes the whole
  document. It happened in documents of 512 paragraphs or more, and in
  any document with a footnote, a float or several columns, outside
  paper mode (#584, #585).
- **Previews of references and balloons while completing**: Tab through
  the completions of a reference (`preview-ref` package) shows the
  preview of the label proposed alone; the previews of the labels
  before, and the balloons of the keyboard (focus balloons, comments of
  versions), no longer stay on the screen (#583).

- **References after an edit**: a reference to a label which an edit
  removes shows "?" at once, and its old number no longer stays until
  Document > Update; an undo, a label added after its references, or
  equations numbered again by an insertion also update the references
  placed before them; the same for a label made only in a running header
  (#571).
- **Bindings changed by an edit with the classic cache**
  (`TEXMACS_TYPESET_READS=off`): what reads a binding (`get-binding`,
  a reference, the parts of a surround) is typeset again when an edit
  gives it another value (#576).
- **Replace with wildcards** (#520, #543): the text which a wildcard took
  is kept by the replacement, also when the match has another number of
  parts than the pattern, when its text lies in a tag argument, or in a
  formula; Replace All gives the same as Replace pressed for each match,
  in one undo step, and replaces each match once, left to right; Replace
  takes only matches which Search shows, a wildcard never goes across
  paragraphs, and a match is never extended over the base of a script;
  a match which cannot be replaced without losing text is left, with a
  message; after an error the document is left as it was; Replace goes
  on after the parts which the mode or language filter leaves out.

- **Dialogs at a fractional scaling** (desktop Vue builds, Wayland): with
  the display scaled by a fraction such as 150% or 167% (GNOME on
  Wayland), a dialog sized to its contents (the question of Ctrl+Q with
  unsaved documents) came out too small, its text cut on the right and
  its buttons on the bottom, legible only once resized (or too large at
  125%). The windows now have the sizes of the Qt port at those scalings,
  each by the scaling of the display it is on. Window sizes saved at such
  a scaling are read accordingly, so the windows may open once at
  another size (#376).
- **No crash after closing a dialog by a key on GNOME/Wayland** (desktop
  Vue builds): Esc in the question of Ctrl+Q, with the pointer on the
  title bar or the border of the question, could crash TeXmacs at the
  next motion of the mouse, in the window decorations of GNOME (a bug of
  libdecor up to 0.2.5, which TeXmacs now works around: a window leaves
  the screen a moment before its decorations are destroyed) (#376).
- **Faster Document > Update > All**: on a large document Update All
  no longer typesets everything three or four times. The automatic labels
  are numbered again by typesetting only what makes labels and table
  entries; the clean-up of the included files and of the pictures keeps
  the layout of what did not change (an included file changed on disk, or
  a picture whose file or size changed, is still typeset again). On the
  2000-page book of the report, an Update All takes about 2 seconds of
  CPU instead of 25 to 33 (#408, #425).
- **Opening documents with old references**: a document whose saved
  table of references holds labels which it no longer defines is
  typeset once when opened, not twice (half the time on the chapters of
  the same book); a reference to such a label still shows "?" (#408).
- **Typesetting from scratch** is about a quarter faster: only the
  paragraphs record what they read for the reuse of the layout, not
  every part of them; editing is also somewhat faster (#408).

## 28 October 2026

- **Windows closed from their own editor**: a window closed by a key or
  a click in the editor it shows (C-Return in the editor of a comment, an
  action of the document) no longer crashes TeXmacs, in the Vue builds
  (desktop and browser) and the Qt build; nor does, in single-window mode
  and in the browser, a window closed by a key of another window. In the
  Vue build the window is hidden at once and freed once its layout is
  done; its buffers are still closed at once (#574).
- **Windows closed by a program (Vue)**: a window which a program closes
  (a dialog closed by one of its buttons, a script, `alt-window-delete`)
  closes the buffers of the editors it shows, as the close button of the
  window does: the buffers of the console (`tmfs://aux/console-...`) and
  of the other embedded editors stayed open, and its quit command ran
  afterwards on a window which no longer existed (#566).
- **Font design in the Cocoa build** (desktop, Cocoa): Font design, in
  the menu of the font of the document (the "Roman" button of the focus
  bar), no longer quits TeXmacs at once. The page of the fonts follows
  the size of the window, and the Cocoa window did not answer when the
  editor asked for its size; the same happened to any document whose
  page type is "automatic" (#558).
- **Title bar of the documents** (Vue, macOS): the window of a saved
  document has the icon of its file next to the title, which can be
  dragged to the Finder, a mail or a Terminal, and a Cmd-click on the title
  shows the folders of the file, to open one in the Finder; unsaved changes
  are shown by the dot in the close button instead of a `*` after the
  name, as in the other applications of macOS. Untitled documents, help
  pages and remote files have no icon (#545).
- **File > Preview on macOS** (desktop, Vue): the preview opens again
  when TeXmacs is started from the Finder or the Dock. The Vue build makes
  the PDF with Ghostscript, and such an application only had the PATH of
  the system (no `/usr/local/bin`, `/opt/homebrew/bin` or
  `/Library/TeX/texbin`): no PDF was made and nothing was shown. TeXmacs
  now adds the PATH of a login shell, as the Qt and Cocoa builds already
  did, which also finds LaTeX and the programs of the plug-ins; the PATH
  is read more carefully (the messages of a login script are left out,
  and a login shell which hangs is stopped after 5 seconds). A preview
  which cannot be made is now reported in the footer, instead of showing
  nothing or an older preview (#546).
- **Presentation mode**: the informative flags are hidden only in the
  window which is in full screen, no longer in the other windows of the
  same document; entering and leaving it no longer marks the document
  modified, and saving during a presentation keeps the informative flags
  of the document instead of writing "none" (#549).
- **Save as**: after a Save as to a file of the same name in another
  folder, the window shows the new file (its path, and on macOS the icon
  of the title bar), no longer the old one (#564).

## 27 October 2026

- **Emoji in LaTeX**: the export writes the emoji as `\emoji{...}` of the
  LaTeX package `emoji`, by its name there (also those of older documents,
  in code points), and loads the package in the preamble when the
  document has emoji: they come in color with LuaLaTeX, and as their
  names (`:grinning-face:`) with pdfLaTeX and XeLaTeX, which the package
  does not support, so that the document still compiles with all three.
  An emoji newer than the package shows as its characters with LuaLaTeX
  and XeLaTeX and as its code points with pdfLaTeX; the import gives back
  the same emoji.
- **Names of the emoji**: the emoji have names in the universal encoding
  of TeXmacs, those of the LaTeX package `emoji` (the short names of
  Unicode): `<emoji-grinning-face>`, and one name for a whole sequence,
  `<emoji-family-man-woman-girl>`, `<emoji-flag-italy>`,
  `<emoji-keycap-1>`. An emoji typed, pasted or imported comes into the
  document by its name, as a Greek letter does; the documents which have
  emoji as code points (`<#1F600>`) look the same as before and are not
  converted when they are loaded; search finds an emoji in either form,
  and a family or a skin tone typed code point after code point is stored
  by the name of the whole. The footer shows the emoji before the cursor,
  a sequence whole, with its name, where it showed a square (Vue, the
  browser) or the last character of the sequence alone (Qt);
  `\emoji{grinning-face}` of LaTeX is imported as the emoji, also by the
  other names of the package (`\emoji{smile}`, `\emoji{+1}`). Note: stock
  TeXmacs and older Upsilon builds read `<emoji-...>` as an unknown symbol;
  in TMML an emoji in code points is now written as a `<tm-sym>` (as
  `<#3B1>` is), since it would come back by its name (#533).
- **Maple** (desktop): the helper of the plug-in builds with the compilers
  of Xcode 15 and later and of GCC 14, which rejected the types of its
  callbacks, and on macOS it finds the Maple library by itself, also when
  it is built from an Intel shell on Apple silicon. A failure of Maple to
  start (a licence, for instance) is shown in the session, and the helper
  stops when the session ends instead of using a processor in full;
  `Maple.framework/Versions/Current` is searched first (#517).
- **Printing**: a shortcut which prints, such as `M-e p` bound to
  `print-to-file`, no longer leaves the "M-e" it showed while waiting for
  the second key on the screen (#519).
- **Part views**: saving the view of the master writes the changes of its
  initial environment (Document → Font size, for instance) and keeps the
  master's own entries, which were dropped at every save. Each variable is
  merged from what the view loaded, what it has now and what the file has
  on disk, so that a change made on disk or by the open buffer of the file
  is no longer overwritten (#421).
- **Search**: a formula inside a tag argument of the pattern and a pattern
  with regions to select (`select-region`) are matched as text, by the
  rules of the other patterns, the same way by Search and Replace; a match
  which follows one ending inside a tag is found (#500, #501).
- **Fonts**: kana and the other CJK blocks go to the CJK fallback, and the
  Korean and Chinese fallbacks are no longer shrunk to the size of Latin
  letters. With `math-stix` or a TeX Gyre math font and the default text
  font, formulas are set in the real math font, with its big operators,
  radicals and wide accents (#196).
- **AI and LanguageTool**: the codes which stand for the markup sent to
  the engines are freed after each request, or with their chat session,
  instead of piling up for the whole session (#438).
- **Linux, Qt**: a stopped session plug-in no longer stays a zombie process
  until the next event (#525).
- **Linux AppImage**: Maxima starts when it is built on GCL; the paths of
  TeXmacs in the AppImage no longer contain "//", which GCL rejects (#511).
- **Search**: with the cursor inside a tag which matches the pattern (a
  fraction, for instance), that tag is found; the search from the cursor
  skipped it (#523).
- **Views**: a change of the initial environment (Document → Font size,
  a style variable) reaches all the views of the buffer, also the clones
  and the part views, instead of being lost when another view saves (#528).
- **AI**: a paragraph translated in the background is no longer put in as
  a document nested in the document (#526).
- **Crash**: closing a buffer after a translation or a LanguageTool check
  which could not start no longer crashes TeXmacs (#537).
- **Fonts**: with SimSun or FandolSong installed, as on every Windows, the
  characters of the CJK fallback keep their width of one em (#196).
- **Windows, fonts**: the Japanese, Chinese and Korean fonts of Windows
  (MS Gothic, Yu Gothic, Meiryo, MingLiU, Gulim...) are known from the
  first start, without a scan of the disk, and the Japanese font is
  found also without the supplemental fonts (#538).

## 26 October 2026

- **Maple** (desktop): the session no longer hangs at its start on macOS.
  The launcher handed the path of TeXmacs to `make` without quotes, and
  the path of the application has spaces; without a license file in the
  Maple tree, it also dated a file with a `touch` option which macOS
  lacks. It now keeps the helpers which are in the home, and any failure
  (no `maple` command, a build which fails, with what the compiler says)
  is shown in the session. Maple 2015 and later are found in
  `/Library/Frameworks` (#517).
- **Qt**: only the part of the document in the window is repainted after
  typesetting. Opening a long document with saved references, or a new
  paragraph at its start, used to repaint every page that moved, and so
  converted every PDF image with Ghostscript: a document with 63 figures
  opens in 4 s instead of 10, and Enter at its start repaints in under a
  millisecond instead of 1.5 s (#458, #457).
- Search and Replace find the same matches in the text: a match may start
  and end inside a word, and a wildcard takes the shortest text, possibly
  none; a string of the pattern still has to match a whole argument of a
  tag when replacing. Patterns of several paragraphs are found when the
  first part reaches the end of its paragraph, from the leftmost start; an
  empty paragraph in a pattern stands for a paragraph break (#497).
- **Browser**: Clone window opens a second tab on the document; the number
  of each of its tabs, "(1)", "(2)", stays in sight when the name is too
  long for the column, and the folded column shows it after the initials
  ("N11", "N12").
- A macro defined in a hidden part (`hide-preamble`) inside the abstract of
  an article was shown in error in the paragraphs of the abstract which
  follow it, and worked only after the abstract. The same in any table
  cell whose lines are broken (`cell-hyphen` `t`): what a hidden part
  assigns there now holds for the paragraphs after it
  ([#503](https://github.com/mgubi/texmacs/pull/503)).
- **Licenses**: the packages bring the licenses of the software built into
  TeXmacs or shipped with it (s7, femtolisp, tree-sitter, Clay, SDL3,
  ThorVG, MuPDF and its libraries, GnuTLS, FreeType, Hunspell...), in
  `TeXmacs/misc/licenses` with a README naming each component, where it
  is used and where its sources are; the Linux and Windows bundles add
  those of the libraries of the system they bring (`misc/licenses/system`).
  The browser version serves them in `licenses/`, its help page names the
  license of each component, and TikZJax and Asymptote-web come with their
  licenses and the places of their sources. The ports of tree-sitter,
  of its scanners and of the indentation of nvim-treesitter name their
  authors and licenses; the fonts of Libertine and TeX Gyre got their
  license files, and the notices of the fonts and the icons no longer
  claim one license for all. Help → TeXmacs Upsilon thanks the authors of
  these works, the emoji of Twemoji included. An unused grid layout of the
  Vue interface, which came without a license, is gone.
- **Vue on Linux**: a trackpad scrolls as in the Qt port, a wheel notch for
  each unit of the device (ten pixels of the fingers, fifteen on Xorg with
  libinput), under X11 and Wayland alike, and stops with the fingers; it
  scrolled the movement of the fingers, some 17 times less in a window
  1000 pixels high (a graphics still follows the fingers). And under X11
  (also XWayland) the mouse wheel no longer stays slow after the trackpad
  was used: SDL gives the times of the smooth scrolling in milliseconds of
  the X server, where it gives the others in nanoseconds, so that no stream
  of events ever ended
  ([#459](https://github.com/mgubi/texmacs/issues/459)).

## 25 October 2026

- **Clone window**: File → Clone window and View → Clone window open a
  second window on the document, to see two parts of it side by side: it
  starts at the cursor and the zoom of the first one, beside it when the
  screen has room (else a little lower), and what is typed in one window
  shows in the other. The windows of the document are numbered in their
  titles, "a.tm (1)", "a.tm (2)", and Go → Windows has an entry for each of
  them ([#464](https://github.com/mgubi/texmacs/issues/464)).
- **Cocoa**: a window given the size of another one (a cloned window) was
  taller by the height of the title bar.

## 24 October 2026

- **Server log**: the line written at each login check gives the date of
  the user's last failed login, or "none"; it showed the word `iso8601`
  instead of the date. Desktop applications only.
- **macOS**: Edit → Preferences opened nothing when Inkscape is installed
  in `/Applications`: the preferences put its folder in the path with a
  function which the Scheme of Upsilon does not have, and stopped there.
  The same in the "manual path" of the sessions
  ([#465](https://github.com/mgubi/texmacs/issues/465)).
- **Cocoa**: a dialog whose translated title has an accent, like the
  preferences in French ("Préférences de l'utilisateur"), was not shown, and
  the application no longer answered afterwards (closing a window, ⌘Q).
  The texts given to macOS are now converted from the encoding of
  TeXmacs whenever they are not UTF-8, so labels, menus and messages in
  other languages can no longer be empty or stop the application
  ([#468](https://github.com/mgubi/texmacs/issues/468)).
- Two windows on one document: closing one of them leaves the document
  in the other, instead of emptying it, and asks about unsaved changes
  only when the last window of the document is closed. *File → Load* of
  a document which is already open brings its window forward instead of
  doing nothing
  ([#496](https://github.com/mgubi/texmacs/pull/496)).
- Search: with the matching of Replace, a part of the pattern between a
  tag (or a leading wildcard) and a wildcard no longer has to cover a
  whole string (`_x *bb* _y` finds `_x abba _y`)
  ([#493](https://github.com/mgubi/texmacs/pull/493)).

## 23 October 2026

- **Emoji in color**: TeXmacs now comes with an emoji font in color,
  Twemoji Mozilla, and draws the emoji with it on every platform and in
  the browser, in the text, in formulas and at any size, also in the
  exported PDF (as vectors). They were written out as their codes, like
  `<#1F600>`. The sequences are one picture each: the families, the
  flags, the skin tones, the keycaps, and a symbol followed by U+FE0F,
  like the red heart. The emoji fonts of the systems (Apple Color Emoji,
  Noto Color Emoji) are not used yet.
- **Emoji of the system**: the preference "Emoji" (Edit > Preferences >
  General) takes the emoji of the system instead of the shipped Twemoji,
  from the next start: Apple Color Emoji on a Mac, Noto Color Emoji on
  Linux, Segoe UI Emoji on Windows (not tried yet there). They are drawn in color on the
  screen and in the PDF (as pictures), the families, the flags, the skin
  tones and the keycaps as one picture each, and they copy out of a PDF
  as their characters. Desktop applications only.
- **Editing emoji**: a sequence (a family, a flag, a skin tone, a keycap)
  is one character for the editor: the cursor keys step over it at once,
  and Delete and Backspace remove it whole; the cursor stopped invisibly
  between its characters, and a deletion took off one person of a family
  at a time.
- **PDF**: the emoji copy out of an exported PDF as their characters, a
  sequence whole (a family, a flag), in Preview as in the readers which
  take the text from the ActualText: they came out as U+FFFD, or as
  nothing. With the MuPDF writer (the browser, or the preference "native
  pdf renderer"), the mathematical letters of the OpenType fonts copy
  right too, which Preview dropped.
- **Vue**: the balloons of a language server under the mouse no longer
  vanish as soon as they show on Linux under Wayland: a balloon was a
  window of its own, which the compositor placed where it liked and gave
  the keyboard to, so that the editor, losing the focus, closed it. The
  balloons are now tooltips attached to the window of the editor, which
  never take the keyboard nor the pointer
  ([#399](https://github.com/mgubi/texmacs/issues/399)).
- **AI sessions**: the field of the API key in the preferences of an AI
  session says "saved" next to it once the key typed is saved (with
  Return, or when leaving the field), or "removed" when it was emptied:
  nothing showed it, and Return seemed to do nothing
  ([#455](https://github.com/mgubi/texmacs/issues/455)).
- The messages of the error console (Debug > Error messages, which opens
  by itself on a warning) and of the debugging console are shown in a
  read-only editor: they can be selected and copied as in a document,
  and nothing typed, pasted, dropped, undone or done from a menu changes
  them. A new message is added at the end without losing the selection;
  a console opens at its latest messages and follows the new ones while
  its cursor is at the end, also when it is not the window in use. The
  console which opens by itself no longer takes the keyboard from the
  document being typed in, and closing it leaves no buffer behind.
- **Vue**: closing a window closes the buffers of the editors inside it
  (texmacs-input, as in the macro editors), also inside popups, balloons
  and scrolled areas: they stayed among the buffers.
- Searching for a formula is much faster in long documents: a pattern was
  tried again from every position of every formula, so that each keystroke
  in the search field took seconds in a book of 2000 pages (2.5 s in its
  longest chapter) and grew with the square of the length of a formula; it
  now takes about a tenth of a second there, a few milliseconds per formula
  ([#451](https://github.com/mgubi/texmacs/pull/451)).
- The layouts of tables and of the streams of a page are freed after use:
  they were never freed, and the memory grew at each typesetting of a
  document with tables
  ([#442](https://github.com/mgubi/texmacs/pull/442)).
- Markup typesets the same whether written out or produced by a macro or
  a `with`: the invisible places for the cursor at their edges no longer
  have a height nor move what is next to them. Scripts sat elsewhere (the
  E of the TeXmacs logo of beamer slides 3 pt higher, subscripts after a
  macro up to 2 pt off), a script could attach to such a place, empty
  macro lines took the height of the font cmr (loaded only for that), a
  line, a cell or a fraction ending with a macro counted the space after
  its last item, and an accent over a glyph glued to them lost its place.
  The cursor at the end of a macro or a `with` stays next to its content,
  and the slant of an italic letter at its end stays inside it (in
  `<em|f>)` the cursor was drawn inside the f); a bar over italic content
  (overline) is placed as the wide accents place it. Most documents move
  by less than half a point
  ([#448](https://github.com/mgubi/texmacs/pull/448)).

- Searching for a formula with wildcards or empty parts gives the
  right hits: a pattern with an empty part no longer hangs TeXmacs (its
  memory grew without bound); a wildcard at the end after a tag, or
  several hits in one tag or string, give one hit to the end, with no
  empty or inverted ones; a hit inside a string no longer hides a match
  which starts later in it; case-insensitive search also applies inside
  the tags of a pattern; a pattern which starts with a string that
  overlaps itself (aa_x in aaa_x) is found, and before a wildcard the
  match starts at the first occurrence, as for the same text in one
  string; and a wildcard in the middle which fails late is fast on long
  formulas
  ([#471](https://github.com/mgubi/texmacs/pull/471),
  [#472](https://github.com/mgubi/texmacs/pull/472),
  [#474](https://github.com/mgubi/texmacs/pull/474),
  [#475](https://github.com/mgubi/texmacs/pull/475),
  [#476](https://github.com/mgubi/texmacs/pull/476),
  [#478](https://github.com/mgubi/texmacs/pull/478)).
- **Jupyter**: without Python, no kernels are looked for: on Windows,
  each start of a plugin showed a warning and opened the window of the
  error messages
  ([#467](https://github.com/mgubi/texmacs/pull/467)).
- Search: a pattern with a long string is found fast, and no longer
  crashes; a string in the middle of a pattern must match a whole string
  of the text; patterns which start with a string followed by wildcards
  are found; the hits after a match inside a string are no longer missed
  ([#483](https://github.com/mgubi/texmacs/pull/483),
  [#484](https://github.com/mgubi/texmacs/pull/484),
  [#485](https://github.com/mgubi/texmacs/pull/485),
  [#486](https://github.com/mgubi/texmacs/pull/486)).
- Search: a formula with very many children (12000 and more) no longer
  crashes the search
  ([#491](https://github.com/mgubi/texmacs/pull/491)).

## 22 October 2026

- A subscript or superscript whose content comes from a macro argument
  is placed as the same script written out: after the italic correction
  of its content it kept part of the widening (up to 0.6pt with
  TeX Gyre Termes math)
  ([#426](https://github.com/mgubi/texmacs/pull/426)).
- **Windows**: the plugins which run one command per input (`:cmdline`)
  did nothing: their command is now run by the command interpreter
  (`cmd /c`), with its output read in the background, and stopping or
  interrupting it ends it and all it started
  ([#443](https://github.com/mgubi/texmacs/pull/443)).
- A table whose width in `par` is given by a value (as
  `<value|figure-width>` in the big figures) takes the width of the
  paragraph where it is placed, not that of the page: a figure in a
  frame or in a table cell was as wide as the page and off-centre, and
  two figures side by side overlapped
  ([#429](https://github.com/mgubi/texmacs/pull/429)).
- Stopping a plugin whose program ignores the termination signal no
  longer blocks the interface for 2 s: the program is killed and reaped
  later, in the background (Linux and macOS, all interfaces)
  ([#419](https://github.com/mgubi/texmacs/pull/419)).
- **Vue**: the window of the error messages (Debug > Error messages)
  behaves as an editor window: it opens at the size of a new editor
  window whatever the messages are, and they fill it, follow its size and
  scroll: they were three lines tall in a grey window as wide as their
  longest line. The same holds for any window or tab whose page is an
  editor.

## 21 October 2026

- A large delimiter of a negative size (`<left|[|-5>`, a bracket made
  smaller than its content) no longer crashes TeXmacs in the fonts which
  assemble their delimiters, such as Fira in a beamer presentation
  (`beamer` with `fira-font`): it has the size of the font
  ([#411](https://github.com/mgubi/texmacs/pull/411)).
- Part views: Document → Part also offers Show one part, Show several
  parts and Show all parts for the view itself, and in the modes one and
  several the list of its parts, as in an ordinary document
  ([#434](https://github.com/mgubi/texmacs/pull/434)).
- **Windows**: saving a part view (Document > Part) wrote the included
  files as `D/dir/a.tm` (the full path without the colon of the drive) in
  place of `a.tm`, and an included file open in its own buffer was not kept
  in step with its copy in the part view; both work as on the other
  systems.
- Mirrored texts, comments and the part views of a master are
  synchronized again after an edit which their incremental update could
  not apply: the synchronization was never scheduled with S7 (a test of
  the code of 2015 which Guile answered and S7 refused,
  [#431](https://github.com/mgubi/texmacs/pull/431); comments are
  mirrors, and every comment of a document showed a "wrong-number-of-args"
  error; a check, [#428](https://github.com/mgubi/texmacs/pull/428)).
- Document parts (Document → Part): the parts are told apart by their
  number, so that parts with the same title are different entries, and the
  menu shows the file of a part which starts with an included file
  (`Same (pa.tm)`); saving a part view keeps the parts and the inclusions
  of the master, which got inline copies instead; a change of style in a
  part view goes to the master when the view is saved (also to the master
  open in another window, which is left unsaved when it has changes of its
  own); a hidden part which starts with an included file no longer holds a
  second copy of it ([#77](https://github.com/mgubi/texmacs/issues/77)).
- Document parts: saving a part view no longer marks as saved the same
  file open in another window with unsaved changes of its own (they were
  lost on closing): the file is saved from that window when its changes
  are outside the text, else the save is refused with a message.
- Generated passwords take their randomness from GnuTLS at the level of
  keys, else from the system (`/dev/urandom`, `rand_s` on Windows), never
  from the random numbers of Scheme seeded by the time
  ([#66](https://github.com/mgubi/texmacs/issues/66)).
- Opening a large document is much faster: TeXmacs looked through the whole
  document for an encrypted part, which took seconds for a chapter of a few
  MB (and overflowed the stack of Guile with some thousands of paragraphs);
  it now looks only where an encrypted document keeps it
  ([#418](https://github.com/mgubi/texmacs/issues/418)).
- A reference to a label which was removed shows `?` after the update
  which removes it, instead of the old number until a second update
  ([#417](https://github.com/mgubi/texmacs/issues/417)).
- Update All no longer gets slower at each use in a master document: the
  lists of observers of its included files no longer keep the empty
  places of the observers which left
  ([#408](https://github.com/mgubi/texmacs/issues/408)).
- The fixes of the branch `wip_fixes` (fixes of the official TeXmacs)
  merged there on the evening of 20 October, in the items which follow.
- Keyboard shortcuts: removing a shortcut (also one of your own, in Tools →
  Keyboard) removes it whatever the way its keys are written (`S-C-`,
  `var`), which removed nothing before; redefining or removing the key of a
  command keeps the other keys of that command in the menus; the shortcuts
  made under a condition (`:require`) can be removed again.
- **Desktop**: a TeXmacs server makes its periodic backups (preferences
  Server backup, Rsync destination directory, Backup interval), which it
  never did, and a change of these preferences takes effect without a
  restart of the server; the users who may write in the database of a
  server may also set its fields and entries.
- Projects: after Document → Project → Attach master, the open views of a
  file find the references of the master at once (they needed a new view),
  and a renamed document is trusted or not according to its new name.
- Hyphenation: the patterns which end with the end of a word are used
  (`along-side`, `acety-lene`, `aero-stat` in English, which had no break),
  so the line breaks of some documents change slightly.
- Encodings: a file with a character which cannot be converted (a wrong
  byte, or a character the target encoding has not) is converted with a
  replacement character in its place; the whole file was left undecoded.
- Help: Tools → Update → Help reads again the folders of the documentation,
  so that a help page added or removed while TeXmacs runs is found by the
  search and the links (only a restart did it).
- Document parts: Save in a part view (Document → Part) writes the
  included files changed in it, which were dropped; a file open elsewhere
  with other unsaved changes is refused, and the footer names the files
  written.
- Security: the checker of the scripts of documents (`secure?`) refuses
  the expressions which could reach functions which are not secure (calls
  through variables, `set!`, renamed special forms...).
- Multi-file documents and links: `<shared>` works, an included file is read
  again after it is saved, a cycle of inclusions is reported instead of
  hanging, and several fixes of the parts and of the links.
- TeX fonts: the kerning at the end of a word is used for the positions of
  the cursor too, the ligatures of the Greek TeX fonts (final sigma before a
  punctuation) keep the punctuation, and some PK fonts load.
- HTML export: the files included with `<include>` are exported with their
  formulas, sections and numbers.
- PDF export: a hyperlink which starts a paragraph of an included file can
  be clicked.
- **Desktop (Qt, Cocoa)**: in the PDF export (the native renderer of the
  Qt and Cocoa builds; Vue exports with MuPDF, which these fixes do not
  concern), the bookmarks
  have no backslashes, the symbols of the TeX math fonts are in the text
  layer (copy and search), the web addresses are escaped, and a `<video>`
  is embedded as a video (with ImageMagick and ffmpeg), not as its current
  picture.
- Comments: a pasted copy of a comment is a comment of its own, not a clone
  which edits the other.
- Tables: a tall cell which spans several rows no longer sticks out above
  the table; decorations of cells no longer corrupt the memory (crashes at
  exit), and the structured moves keep the joined cells.
- Undo: undoing one step after a removal and an insertion at the same place
  takes back that step only.
- Macros: an `<arg>` error names the argument (garbage before), and the
  structured cursor moves (path-next, path-previous) follow the
  accessibility of the tags.
- An index entry in a section title no longer turns the page numbers of the
  table of contents and of the index into `?`.
- **Desktop (Qt)**: raster images (GIF, BMP, WebP...) are exported to PDF
  by Qt again, without ImageMagick; a picture whose file changed is loaded
  again; with Qt 5, the style sheet of a theme is scaled for screens of
  high resolution.
- AI sessions: LaTeX commands which begin with `\n` (`\nu`, `\ni`,
  `\nonumber`...) are kept in the answers, each session of an engine has
  its own history, the newlines of the input are kept, and a prompt with a
  control character is no longer refused.
- **Desktop**: the wallet (GnuPG 2.1 and later) can be opened, and a wrong
  passphrase is refused also after the right one.
- Colors and graphics: the reversed colors of the dark mode near grey are
  right, and frame and curve operations which stopped with "not yet
  implemented" work.
- Pictures: the size of an SVG no longer depends on the converter, and the
  PostScript printing of pictures with effects works.
- Long documents shown without pages (source files): typing is about a
  third faster in a file of 50000 lines.

## 20 October 2026

- **Desktop**: the balloons of a language server under the mouse stay
  while the mouse rests on the word, and go when it rests elsewhere: they
  were closed at the next small move of the hand (the cursor was said to
  have changed after each layout), and in Vue and Qt they took the pointer,
  so that a balloon over the next lines stayed there, and the words under
  it had none. The balloons of TeXmacs let the pointer through to the
  document ([#399](https://github.com/mgubi/texmacs/issues/399)).
- A book made of included files loads and updates faster: an included
  file keeps its layout from one typesetting to the next when its document
  is the same (each pass typeset again every chapter), and the attributes
  of the hyperlinks are no longer link vertices (each hyperlink was removed
  from one list of all of them, a quadratic time to close a document or to
  typeset again a part with many links). The load of a book of about 2000
  pages in 17 files went from about 52 s to 22 s, an insertion at the start
  of a chapter opened through the master from 15 s to 2 s
  ([#408](https://github.com/mgubi/texmacs/issues/408)).
- **Desktop**: the language servers of Julia: TeXmacs uses `jetls serve`
  (JETLS.jl), `fatou lsp`, or the package LanguageServer.jl run by `julia`,
  the first which is installed; it looked for a program
  `julia-language-server`, which is not a usual one
  ([#409](https://github.com/mgubi/texmacs/issues/409)).
- **Desktop**: the mathematical symbols of the TeX fonts (binary operators
  and relations such as ∘ and ·, Greek letters) were drawn as squares, in
  the document, in the PDF and in the menus, on a system with TrueType
  copies of these fonts, such as the fonts of LyX which matplotlib
  installs on Linux (`fonts-lyx`): TeXmacs took those copies, whose
  characters are at other places, rather than its own Type 1 fonts. A TeX
  font (one with a TFM of its name: `cmsy10`, `msam10`...) comes again from
  its Type 1 file; the other families keep their OpenType or TrueType file
  ([#407](https://github.com/mgubi/texmacs/issues/407)).
- **Builds, Linux**: the Vue interface compiles with GCC (it needed clang):
  the fields of the Clay layouts are given in the order of their
  declaration, as C++20 requires, and the font writer of the PDF export is
  split so that GCC 13 no longer stops with an internal error. A Vue build
  of GCC also no longer aborts when it quits ("free(): invalid pointer").
- **Windows**: the documents in the TeXmacs folder of the user were not
  trusted (their scripts asked first): the folder, whose path begins with
  a drive such as `C:`, was read as two paths.
- **Browser**: the page says how long the browser keeps your files. At the
  first save of a file it asks the browser to keep them
  (`navigator.storage.persist()`: Firefox asks the user, Chrome decides
  by itself, Safari grants it mostly to Home Screen web apps); the top of
  File → Files in this browser says "Kept until you clear the data of this
  site" or "The browser may delete these files", with the date of the last
  backup and a Back up button; and a short reminder at the bottom of the
  page, at most once a day, when there are documents and no backup for
  seven days. The help page and the limitations in the About text say
  the same, with what Safari does
  ([#406](https://github.com/mgubi/texmacs/issues/406)).
- **Vue, Cocoa**: the main and mode icon bars can be put at the right of the
  document (Preferences → General → Main and mode icon bars: At the right
  of the document; `?bars=right` in the browser), in two columns mirrored
  from those at the left: the main bar along the edge of the window, and
  the menus of the buttons opening to their left
  ([#404](https://github.com/mgubi/texmacs/issues/404)).
- **Site**: a page for [TeXmacs Fixes](https://mgubi.github.io/texmacs/fixes.html),
  the conservative version: the stock TeXmacs (Guile 1.8, Qt 6) with the
  bug fixes of `wip_fixes` and nothing else, for macOS (Apple silicon and
  Intel), Linux (an AppImage) and Windows (an installer and a zip), built
  by the CI of `wip_fixes` (`fixes_ci`) into the pre-release `fixes-latest`.
  It installs beside the stock TeXmacs and TeXmacs Upsilon, and shares the
  home of the stock TeXmacs.
- **Vue**: the input fields of the dialogs copy and paste the accented
  letters and the symbols as they are, in UTF-8: an alpha copied became
  the text `<alpha>` (before, nothing), and an accented letter pasted from
  another application became garbage.
- The fixes of the branch `wip_fixes` (fixes of the official TeXmacs)
  merged on 20 October, in the items which follow.
- Undo: Tools → Miscellaneous → Clear undo history clears the history of
  the current document only, and a saved document stays saved: it cleared
  the history of every open document and marked them all as modified.
  Undoing back to the saved state makes a document unmodified again after
  several changes inside one command. An undo after a menu action, in a
  document where another author (or a script) changed something before,
  takes back the menu action, not the step before it or the whole history.
- Undo and redo keep the numbers of the automatic labels: a section
  removed and put back by an undo, or inserted, undone and redone, keeps
  its number, where it took a new one each time.
- A cancelled change (after an error in a key press or in a menu action)
  no longer puts a document which was closed back in the place of another
  document, which then showed the closed one.
- Document parts: undo and redo put the cursor where it can be seen, not
  in a part which is hidden or in the preamble which is not shown, where
  typing went unseen.
- **Desktop**: on the command line, `-q` quits after the files and the
  commands of `-x`, `-c`, `-W` and `-U`, which it dropped when they came
  after it, and the headless mode (`-headless`) loads the files and runs
  `-test-suite` before it quits; the files and the commands of `-x` are
  run in the order of the command line (`texmacs file.tm -x cmd` runs `cmd`
  in `file.tm`). `-build-manual`, `-reference-suite` and `-test-suite`
  without their argument no longer keep TeXmacs running for ever.
- Security: `<use-module|...>` in a document only takes the names of
  Scheme modules (`(utils misc doxygen)`) and of plugins; anything else is
  ignored with a message: a document could close the expression and add
  its own code, which ran when the document was typeset. The documents in
  `system/tmp` and `system/cache` of the home folder (downloads, documents
  taken out of PDF files) are no longer trusted: their scripts ask before
  they run.
- Pictures given by a web address are downloaded again by Tools → Update →
  Pictures, and once in each session (with an effect, such as in the art
  boxes, they were made once and never fetched again); offline, the copy of
  before is kept.
- **Desktop**: a download from the web gives up when the server does not
  answer for the time of the preference `http request timeout` (10 s): a
  picture or a file from a server which never answered held TeXmacs for
  ever. A download which fails, or a page of error, no longer replaces the
  copy of before.
- LaTeX export: struck-through text is `\sout` of `ulem` and highlighted
  text `\tmmarked` (they were `\strikethrough` and `\marked`, which LaTeX
  does not know, so that `pdflatex` stopped), with lines which break with
  the text, also around formulas, inside groups and in titles; columns load
  `multicol`, and the colours given by value (`#ff8800`) are defined under
  a name, as `xcolor` wants them. The preference "Store tracking
  information in LaTeX files" works: when it is off, the export with source
  tracking no longer adds the TeXmacs source at the end of the file.
- Bibliographies with BibTeX: many fixes of the BibTeX engine of TeXmacs
  and of the bibliography databases. Pages are one page or one range (`12--34`,
  `e1002-e1010`, `xii-xv`, also with an en dash), other pages are kept as
  written; `crossref` and `xref` are kept as keys; the months `jan` to
  `dec` are defined as in BibTeX; an undefined `@string` gives nothing,
  with a warning; a field whose LaTeX gives nothing (`\relax`) is empty;
  the external `bibtex` runs in a folder of its own and its errors are
  shown. In Document → Bibliography, the preview shows the first ten
  entries (with those they cross-reference) and Modify keeps the name of
  the file in the document. The databases keep their history across
  synchronisations and reloads, apply the offset and limit of a query to
  its results, and keep new local entries.
- `<symbol|945>` gives an alpha: a code above 255 is a Unicode code point,
  it lost its upper bits.
- A Scheme expression evaluated with M-x, such as `(insert "<alpha>")`,
  inserts an alpha again: the names of the symbols were dropped. The
  raw HTML of the HTML export is in UTF-8, as the rest of the page.
- Version control: Version → First difference and Last difference find a
  difference at the very start or end of the document; the block grain
  compares whole paragraphs.
- A table macro in source mode (a `tformat` without a table) no longer
  crashes or hangs TeXmacs on Shift+Up (savannah #62850).
- Graphics: ungrouping or removing a group just after making it works
  (it removed the object and stopped with an error).
- The side tools of a window (search and replace, the format tools) no
  longer close another window when their document is closed.
- Source → Quasiquote inserts the quasiquote tag; closing a document
  closes all of its views (every other one stayed, pointing to the
  closed document).
- A file of preferences with a single preference is read: that preference
  was lost at the next start.
- **Desktop (Qt)**: the TeXmacs server closes the socket of a client once,
  not a second time when it may already be the socket of another client.
  **Desktop (Windows)**: the programs run by TeXmacs close each of their
  pipes once.
- A document saved under a name without a suffix is saved as a TeXmacs
  file, with `.tm` added: it was saved as plain text. A source file keeps
  the name it is given (a `Makefile`). **Desktop (Vue)**: the dialog of the
  system for saving a document the first time proposes `untitled.tm` in the
  folder; it proposed the name of the folder, on Linux the name of the user
  ([#400](https://github.com/mgubi/texmacs/issues/400)).
- **Desktop (macOS, Cocoa and Vue)**: the dialog to save a document adds
  `.tm` to a name typed without a suffix before it asks about replacing a
  file: it asked about the file of that name without the suffix (saving as
  `test` warned about a file `test`), and then replaced an existing
  `test.tm` without a question. **Cocoa**: the dialogs to open and save
  files show those of the type (TeXmacs documents, images...), with a menu
  for all the files, as in Qt; they showed every file. **Vue**: the filter
  of the type in the dialogs of the system has the suffixes of the type
  (it took every file). Where a dialog still gives a name without a suffix,
  TeXmacs asks before replacing the `.tm` it saves to
  ([#400](https://github.com/mgubi/texmacs/issues/400)).
- Tests: the dialogs of the system to open and save files, on macOS with
  the three interfaces (`tests/gui/save-dialog`, `open-dialog`;
  `docs/gui-scripting.md`).
- In a source file which a language server follows, the mouse resting on
  an error shows its message (and then what the server says of the word):
  the balloon showed only the latter, which for an unknown name is
  nothing, and each one gave warnings, "The required path does not exist",
  which Qt showed in a window
  ([#399](https://github.com/mgubi/texmacs/issues/399)). The same with
  Shift+F12 at the cursor. The lines of the balloon are no longer
  justified.
- **Remote tools**: in Remote > Client preferences, three switches, all on
  by default: the heartbeat which watches a connection, the window opened
  when a connection is lost (now once for connections lost together, not
  one per server), and the cursors of the others in live documents. A live
  document closed is no longer followed every 300 ms, and the cursors of the
  others are drawn again only when its views change; the server no longer
  sends cursors to a TeXmacs which does not know of them, nor keeps those of
  a client which left. The sentences of the connections are translatable,
  and Return in the field of Remote > Rename renames, as "Ok" does.
- In a live document, a move of the cursor of another user repaints the
  places where it was and where it goes, not the whole window, which every
  move of every user did.
- **Desktop (Qt)**: Insert → Session → Preferences opens the preferences of
  the AI sessions, where the API key is given: it stopped on an error, and
  a session asked a question without a key hung, since it opened them to
  ask for the key ([#398](https://github.com/mgubi/texmacs/issues/398)).
  A row of a dialog with two buttons, such as Edit and Default of the
  instructions, threw its columns out of step.
- **Vue**: an icon of one's own in SVG (`(icon "pen.svg")` in a
  `menu-bind`) is drawn at the size of the icons of the bars when its file
  declares no size (only a `viewBox`) or one too large for a bar, as Qt
  does: it was drawn at the size of its `viewBox`, 1000 points, and took
  the whole bar (#394).
- **Desktop (Vue)**: the wheel over a graphics moves the graphics as with
  Qt: it moved it 256 times too little, and the other way.
- A list of thanks to the people who reported problems or sent code: in
  Help > TeXmacs Upsilon features (section Thanks), on the site
  ([thanks](https://mgubi.github.io/texmacs/thanks.html)) and on GitHub,
  all from one file, `TeXmacs/doc/about/welcome/upsilon-thanks.md`.
- **Desktop (Vue)**: on Linux and Windows the interface is written in Fira
  Sans, a sans serif as the system font of the Qt port, instead of Computer
  Modern, the look of the old X11 interface (#391); macOS keeps Lucida
  Grande.
- **Vue**: the input fields of the dialogs take the keys of the fields of
  Qt: on Linux and Windows control-c, control-x, control-v, control-a,
  control-z and control-shift-z (or control-y) copy, cut, paste, select all,
  undo and redo, as do shift-insert, control-insert and shift-delete; on a
  Mac the same with command. Control-v did nothing, so a path could not be
  pasted in the file chooser, and control-c cancelled the field (#391).
  The menu of the right button has Undo and Redo too.
- **Desktop (Vue)**: on Linux and Windows a notch of the mouse wheel
  scrolls as far as in the Qt port, three lines of a sixteenth of the
  window, and the wheels with fine steps (which Wayland gives in eighths of
  a notch) are no longer taken for a trackpad, which scrolled them eight
  times slower (#391).
- **Desktop (Vue)**: the dialogs are dialogs for the window manager: on
  X11 they have the type of a dialog, and on Linux and Windows the document
  window as their parent, so that the tiling window managers (i3, sway,
  Hyprland, bspwm) float them instead of tiling them (#391).
- **Desktop (Vue)**: on X11 the text copied from TeXmacs can be pasted in
  every application: it is also offered in the formats of X11 (`UTF8_STRING`,
  `STRING`), which `xclip`, `xterm` and the older toolkits ask for.
- **Desktop**: TeXmacs Upsilon builds again with Qt 5 (the Qt of Ubuntu
  22.04 and of the distributions of its age), which failed at the link
  (#389); with Qt 5 the requests to web services (the AI sessions, Zotero
  on the web) are not available. The CI now builds it with Qt 5 and GCC.
- **Desktop**: TeXmacs Upsilon has the flat icon (the one of Vue and of the
  browser version) on every system and with every interface, instead of the
  chip of the stock TeXmacs, so that the two are told apart at a glance: the
  macOS applications, the AppImages, and on Windows `texmacs.exe`, the
  installers, the Start menu and the uninstaller.
- **Desktop (Qt)**: a question asked in the footer is no longer answered
  (empty) when you go to another application: you answer it when you come
  back.
- **Desktop (Cocoa)**: the tree views of the dialogs show the text of each
  item, as in Qt, instead of the name of its tag (`item`), and the data of
  an item are no longer shown as rows under it.
- The tests of the interface can drive TeXmacs on Vue, Qt and Cocoa alike,
  through one driver in Scheme: they click the texts and icons they name
  by the bars and menus they are in (`Format > Font > Bold`, `footer >
  equation*`, `mainbar > icon:tm_save`), in English whatever the language
  of the interface, and check what came out (`src/docs/gui-scripting.md`).
  Seven tests run on all three (`tests/gui`).

## 19 October 2026

- TeXmacs Upsilon installs beside the stock TeXmacs without touching it.
  **Desktop**: on macOS the applications are "TeXmacs Upsilon" (Cocoa),
  "TeXmacs Upsilon Vue" and "TeXmacs Upsilon Qt", each with preferences of
  its own, and they open `.tm` files only when the stock TeXmacs is not
  there or when they are chosen (all three were `TeXmacs.app`, with the
  identity of the stock one). With Qt, a TeXmacs Upsilon and a stock
  TeXmacs running together no longer pass their files to each other.
  On Linux there are AppImages of the Qt and the Vue builds, one file each
  for most distributions, with menu entries and icons of their own. On
  Windows there are installers of the Qt and the Vue builds, with folders,
  Start menu entries and uninstallers of their own, which no longer write
  `TEXMACS_PATH` into the environment; TeXmacs Upsilon uses the files it
  is installed with even when the stock TeXmacs has set `TEXMACS_PATH`.
- **Browser**: on a touch screen, a finger put down on the handle of a
  scroll bar drags it: it moved the view the other way.
- **Desktop**: with the Vue interface on Linux, the windows are drawn by
  the graphics card also on a system without the packages of development
  of OpenGL: the library which draws the vector graphics (ThorVG) looked
  for a name of OpenGL which only those packages have, and TeXmacs then
  drew without the graphics card, which was slow and broken (the main
  window stayed empty, the dialogs were malformed and slow to resize,
  [#376](https://github.com/mgubi/texmacs/issues/376)). A dialog also gets
  its size before it is drawn.
- **Browser**: on a tablet (an iPad), a keyboard button at the bottom right
  of the page opens the keyboard of the system, and closes it: no keyboard
  came without an external one
  ([#377](https://github.com/mgubi/texmacs/issues/377)).
  `?keyboard` in the address shows the button anywhere, `?keyboard=0` hides
  it.
- **Desktop**: TeXmacs Upsilon has a home of its own, `~/.TeXmacs_Upsilon`
  (on Windows `%APPDATA%\TeXmacs_Upsilon`), for its preferences, caches and
  the files of the user, instead of the `~/.TeXmacs` of the official
  TeXmacs. Neither changes the settings of the other, and TeXmacs Upsilon
  no longer loads what was made for another version, such as plugins and
  Scheme code in `~/.TeXmacs`; nor does it look for plugins in
  `/usr/share/TeXmacs` and `/etc/TeXmacs` any more. Nothing is copied: to
  use your own files of `~/.TeXmacs` with it, copy them into the same places
  of `~/.TeXmacs_Upsilon`. The handwriting examples follow
  `TEXMACS_HOME_PATH` too.
- The interactive status bar (View → Interactive status bar, in Vue and
  Cocoa) has a **Document** menu on its left: the style, paper, fonts and
  language of the document, wherever the cursor is. Each tag around the
  cursor on its right is a menu: Select, then its Focus menu, whose
  commands change that tag where it is, without moving the cursor (from
  inside a strong, the theorem around it becomes a lemma). They act on that
  tag also when one of its kind is inside it: a displayed formula with an
  inline formula in it becomes inline from its own menu.
- **Browser**: after a turn of the wheel of a mouse the page no longer goes
  on moving for two seconds (the wheel was taken for a trackpad, after which
  the page glided); the page glides only after a finger, the browsers and
  the systems glide after a trackpad themselves
  ([#375](https://github.com/mgubi/texmacs/issues/375)).
- **Desktop**: with the Vue interface on Linux, a wheel turned fast scrolls
  as far as one turned slowly (the notches which came fast were taken for a
  trackpad, and scrolled 10 points instead of 80;
  [#373](https://github.com/mgubi/texmacs/issues/373)); where no file
  dialog of the system can be shown (neither zenity nor the desktop
  portal), TeXmacs shows a file chooser of its own, made of its widgets in
  Scheme, as the one of the X11 version: a folder, its folders and its
  files, a name, the files of the format or all of them
  ([#374](https://github.com/mgubi/texmacs/issues/374));
  `TEXMACS_VUE_NO_FILE_DIALOG=1` asks for it everywhere. Its window can be
  resized, **Up** goes to the folder above, a line shows the format of the
  chosen file, and the pointer over a file shows its format, its
  size and its date. The wheel scrolls the list under the pointer.
- With the Vue interface, Escape closes a dialog, as its close
  box does.
- **Browser**: touch screens (an iPad, a phone). A tap on an item of a menu
  chooses it: nothing happened, the items of the menus only worked with a
  mouse or a trackpad. A finger dragged over a document scrolls it, and goes
  on gliding when it is lifted while it moves: it selected text, and a
  document could not be scrolled without a mouse or a trackpad. A finger which
  rests a moment before it moves selects, as a mouse does.
- Bibliographies in a style of the Citation Style Language (APA, IEEE,
  Chicago...) keep the capitals of the titles which the `.bib` file protects
  with braces (`Introduction to {Fourier} Analysis` gave "Introduction to
  fourier analysis"), and the titles in another language (a `language` field)
  stay as written, also when the database tool is on.
- **Desktop**: with the Vue interface, TeXmacs could crash when another
  program read the clipboard just before a new copy (the data of the former
  copy had been freed).
- **Desktop**: the Windows builds with Qt pass all the test suites and are
  among the downloads again; the macOS disk images are smaller (compressed
  with lzma).
- Program code: a long region of code is parsed by parts, and a long document
  without pages is typeset by chunks of lines, so that typing in a long file
  stays fast; the footer names the tab of a source file.
- The main page of the site, <https://mgubi.github.io/texmacs/>, is now
  TeXmacs Upsilon and its builds (it was TeXmacs in the browser, which is at
  [texmacs.html](https://mgubi.github.io/texmacs/texmacs.html); the links
  with options, such as `?open=`, still open it), with a picture of OpenType
  mathematics. The features page shows the Cocoa interface too, and has the
  Scheme interpreters and the typesetting with their measures against the
  standard TeXmacs.
- Two new pages on the site: the
  [features in pictures](https://mgubi.github.io/texmacs/features.html)
  (also [on GitHub](upsilon-screenshots.md)) and this list of changes.

## 18 October 2026

- This version of TeXmacs is now called TeXmacs Upsilon (it was Max's
  TeXmacs, and TeXmacs Vue in the browser), and its branch `upsilon_texmacs`.
  **Browser**: the menu of the page is **Upsilon**, and its title and its
  messages say TeXmacs Upsilon; Vue remains the name of the interface.
- Help → Upsilon features, a new page, says what this version of TeXmacs adds
  to the official one.
- A page of the site, [downloads.html](https://mgubi.github.io/texmacs/downloads.html),
  lists the builds of TeXmacs Upsilon for macOS (Cocoa, Vue and Qt), Linux and
  Windows (Qt and Vue), which anyone can download.
- **Desktop**: the packages are smaller (the Vue disk image of macOS from 235
  to about 180 MB): MuPDF is built without the fonts of its own, which
  TeXmacs does not use, as in the browser. The Qt builds no longer use MuPDF
  at all, which made them crash.
- The table at the cursor shows the lines between its rows and its columns,
  as in the Qt version (**Show table cells** in the preferences, now on by
  default with Vue and Cocoa too).
- A large zoom in a long document (a full manual, far from its start) no
  longer breaks the view: the page went off the screen, and scrolling left
  smeared copies of the text. The zoom now stops before the coordinates of
  the window overflow (in the full manuals, at about 800% far down; a short
  document still goes to 2500%).
- Program code is colored by its syntax tree, in 22 languages (C, C++,
  Python, Scheme, Java, JavaScript, TypeScript, R, Julia, Shell, Go, Rust,
  Lua, Lean, Haskell, OCaml, HTML, CSS, TOML, YAML, JSON and LaTeX), also
  inside the scripts and styles of HTML; a bracket without its partner is
  shown in red.
- In program code, brackets and quotes stay balanced as they are typed and
  deleted, Return closes a block with its keyword (`end`, `fi`...) or an
  environment of LaTeX, and the end tag of HTML comes with its start tag.
- The menu Focus of program code goes from definition to definition,
  selects, deletes, swaps and comments whole parts of the code, removes or
  adds brackets, and folds blocks; the lines are indented by the structure of
  the code. Folds nest, and change only the view: the hidden lines are
  printed.
- In program code, the syntax errors are underlined after a pause in the
  typing, and `F8` goes from one to the next; `F12` goes to the definition of
  the name at the cursor, and the outline of the code shows on a page; tab
  completes a name with the names defined in the code.
- Language servers: the code blocks of a document are each a document of the
  server of their language, or, for a language, all of them as one file (a
  name defined in a block is known in the next ones), with colors and hints
  in the blocks.
- The lines of program code are cut into the tokens of their syntax tree,
  and typing in a long source file costs much less (a file of 100000 lines of
  C: three times less).
- In a source file which is indented by tabs, tab in the search looks for a
  tab, and the columns between the tab stops (Edit → Preferences) change in
  the files which are open.
- Chatbots: files can be attached to the questions (**Attach** in the focus
  bar of a session or of an executable fold, or a file dropped on the page
  while the cursor is in a question). The files of a conversation are
  checked and limited, and neither an answer nor a document can make TeXmacs
  read or send a file of the system; the Context of Ollama and Albert is
  set; with Qt 6, the timeouts and the errors of the requests are reported.
- **Browser**: the windows are drawn with WebGPU in Chrome and the other
  browsers of Chromium (Edge...), as fast as with WebGL2 and faster when
  zooming; the other browsers draw with WebGL2 as before. `?gpu=webgpu`,
  `?gpu=webgl` and `?gpu=0` (MuPDF) in the address of the page choose; the
  menu **Upsilon** says which one draws.
- femtolisp, the third Scheme interpreter (an option of the build): flat
  closures, inlined `let`, and three bugs of the original fixed.

## Until 17 October 2026: the browser version

Until 17 October this list was kept for TeXmacs in the browser
(Help → TeXmacs in the browser, which still has it). Most of these changes
concern the desktop applications too: the converters, the citations, the
fonts, the chatbots, the editing.

### 17 October 2026

- At a large zoom the letters no longer disappear.
- A page made as wide as the window (View → Fit to screen width) is in its middle, not against its left side.

### 15 October 2026

- The text on the screen is darker, as heavy as in TeXmacs on the desktop, and drawn as fast as before.
- Edit → Preferences, tab General, chooses how the letters are drawn on the screen (Glyphs on the screen), how bold they are and how they are fitted to the pixels; a change shows at once.
- Word and OpenDocument files keep their formatting by hand in both directions: the size, font, color and highlighting of the text, capitals, lower case and words beginning with capitals, the kinds of underlines and of lines through, the spacing of the letters, and the indentations, spaces, line spacing, background and border of the paragraphs. A font which TeXmacs does not have is shown in the closest family and written back with its name, and the titles of the sections take the look of the headings of the file.
- A picture with the text around it in a Word or OpenDocument file is shown on its side, in a paragraph of its own, and floats again in the file which is written. Cropped pictures of OpenDocument files stay cropped, and the line between the columns of a section is kept.
- A label in the text of a Word or OpenDocument file comes back at its place after a save, the captions of the figures of LibreOffice are recognized, the underline of links no longer changes when Word saves the file, and a formula alone in a cell stays in the cell.
- Boxes of text and shapes (rectangles, ellipses...) of Word and OpenDocument files are shown as framed boxes with their fill, on their side, their text can be edited, and they are written back as boxes and shapes.
- After a review of the Word and OpenDocument converters, text is no longer lost in formulas with tracked changes, after a field which does not end, in ruby text or in repeated table rows; the numbering of lists, the references to pages and the formatting switched off inside a paragraph come out right; and the files which are written have no section breaks in cells or notes, keep the dashes and quotes of TeXmacs and define the styles they use. Addresses of links and descriptions of pictures written with `&amp;lt;` or `&amp;amp;` are read correctly. A file saved in the other format keeps the look of its named styles, the bibliography of Zotero in a Word file stays a field, pictures linked to the web stay links, a comment in a note stays in the note, and a formula on its own line inside a paragraph is shown on its own line.
- A footnote in a formula is no longer lost in Word and OpenDocument files: its mark follows the formula, and the point after the mark stays with the formula when the file is read. A paragraph in a style `Caption` which is not under a figure keeps its look, plain paragraphs no longer take the look of another style, and a style of the document on the text of a link is kept in Word.
- A Markdown file keeps the tabs at the start of its lines (in code, formulas, tables and the YAML header), a formula of a single symbol is read back as a formula, and files with many formulas open faster. After a review, typographic quotes stay as they are, a file which begins with a byte order mark or holds an entity such as `&#1e3;` is read, `<pre>` and `<script>` blocks run to their closing tag, and the Markdown which is written reads back the same in more cases (nested lists, emphasis next to code, links). All the named entities of HTML5 are read.
- A Word or OpenDocument file which was changed in TeXmacs is saved back with the changed headers, footers and styles, and with fields inside fields; the title of a file keeps the look of its style; a document of the style `office` exports to LaTeX.

### 14 October 2026

- A Markdown file keeps more of itself when it is saved: its tabs, the definitions of links to which nothing refers (and the comments `[//]: # (text)`), footnotes defined in quotations or lists, marked several times or not defined, and a YAML header with any keys. Its export to LaTeX compiles.
- Word and OpenDocument files of any length are read and written (ten thousand paragraphs stopped the converters), and a damaged or forged file gives a message instead of ending TeXmacs.
- A table of a Markdown file keeps the links and footnotes whose definitions only it uses, a heading between two rules is no longer taken for a YAML header, and a header edited in TeXmacs is read back as a header. Many footnotes are written much faster.
- A small forged Word or OpenDocument file can no longer keep TeXmacs busy for hours.
- Word and OpenDocument files keep their page (size, orientation, margins) and the look of their usual paragraphs (size of the font, a font without serifs, alignment, indentation, spacing) in both directions, the ways of numbering of their lists, and their headings without numbers. The text of boxes and shapes is imported, hidden text is left out, and the chapters of a book are exported with their numbers.
- A Word or OpenDocument file opens in the new style `office`, which keeps its named styles, headers and footers, fields, comments, tracked changes and columns, and writes the file back with its own styles, pages and settings. Cropped pictures, pictures of Windows (through LibreOffice), arrays of equations and all the screens of a presentation are converted too.

### 13 October 2026

- A Markdown file is opened as a document of the new style `markdown`, with text without serifs and headings without numbers, and is saved as it was read: its YAML header, its formulas, tables and Html keep their text, and so do the levels of its headings, its lists, its code, images and footnotes, as long as you do not edit them. See Help → Reference guide → Compatibility with other formats.
- A TeXmacs server now answers the browsers at a port of its own, the one after its usual port (6562 for 6561), and leaves its usual port to the other versions of TeXmacs. Nothing changes in the login: the port to give is still the one of the server, and the page goes to the next one. A server started by an older TeXmacs Upsilon has to be updated together with the page.
- To a server on another computer, a login over TLS goes through secure WebSockets (`wss`), whatever the page; to a server on the same computer it stays in clear, without any certificate. Such a server serves the browsers of other computers when its preference `server websocket` is `on`.
- Editing a long document is faster. A new section, a numbered equation or the join of two paragraphs used to typeset everything after it again, since the numbers changed: now only what shows one of these numbers is. The page breaks are searched faster, and not at all when no line changed its height; the pages which did not change, with their headers and footers, are no longer put together again at every key. In the user manual opened as a book, some 380 pages, a letter takes about 50 ms in this page instead of 730, the join of two paragraphs 50 instead of 2100 and a new section 200 instead of 3200 (the typesetting alone, on a recent laptop; the pages are the same as before).
- The entries of a table of contents and of an index keep pointing to their places when sections or index entries are added before them: they no longer wait for Document → Update → All to be right again.
- A long document sometimes lost what comes at its end when it was made by a program: the user manual, opened as a book from the Help menu, was now and then shown as one endless page instead of its pages. The memory of such a document could be reused while it was still being built.

### 9 October 2026

- Font design, in the menu of the fonts (the font button of the focus bar), opens a page to choose the fonts of the document by looking at them. Its top lists the parts of a document with the font of each: the text, the mathematics, the sans serif and the typewriter text, and the blackboard bold, calligraphic and fraktur letters of the formulas. The name of a part is a button which shows the fonts for it, each with a few words, a sample of that part and a button to choose it. The choice is listed at the top of the page with a sample, and Use for the document gives it to the document. The samples are pictures: the page fetches no font but those of the choice. Such fonts show as Custom on the font button; Save as on the page, or Save these fonts in the menu, keeps them under a name, which the menu then offers for every document (Saved fonts).
- A slow network no longer leaves signs out of the first screen. The fonts of the first screen which are not among the files of the start (those of the welcome page and, on a Mac, the one of the command sign and of the other keys of the shortcuts in the menus) are fetched with those files, under the progress bar: TeXmacs used to fetch each when it first drew with it, holding the page meanwhile, and a request which failed left that font out until the next visit (a question mark for the command sign). A request which fails is now made again. A font which still does not come is asked for in the background, the page going on without it, until it comes: the documents and the menus are then drawn again with it.
- A login from the browser to a server of another version of TeXmacs, such as `cloud.texmacs.org`, fails: a page has only WebSockets, which those servers do not answer. The message now says so. Until they do, a bridge on your own machine passes the connection on: run `node misc/wasm/remote/ws-bridge.mjs` (from the sources of TeXmacs Upsilon; `cloud.texmacs.org` is its default), and log in with the server `localhost` and the port 6562 (the bridge listens at the next one, as a server does).
- The menus drop in without stopping halfway. On a display of 120 Hz the page drew a frame every 8 ms, more than the graphics card follows with a large window: the browser then held the frames back for a tenth of a second at a time, in the middle of the movement at an interface scaling of 2. The page now draws 60 frames a second at most.
- The interface follows the zoom of the browser. Its size was that of a whole number of pixels of the screen per point: on a display of density 2, a zoom of 115% or 120% made it smaller, and one of 125% larger than asked.

### 8 October 2026

- More fonts come with TeXmacs, those of the ConTeXt distribution which were missing: DejaVu (serif, sans serif, typewriter and condensed, with its mathematical font), Gentium Plus, the Polish families Antykwa Torunska, Antykwa Poltawskiego, Iwona and Kurier, the light, semi bold and condensed faces of IBM Plex, and the typewriter of variable width of Latin Modern. As the other fonts, each is fetched when a document first uses it.
- The menu of the fonts (the font button of the focus bar, and the font in the footer) sorts them by design: Serif, Sans serif, Typewriter and Decorative. A submenu lists first the fonts which come with their mathematics, such as Palatino, DejaVu or Fira, then those which change the text only, such as Gentium Plus or Iwona. Text with mathematics was a long list in the menu itself, and the text fonts were apart.
- The documents of Word (`.docx`) and of LibreOffice (`.odt`) are opened and written by TeXmacs itself, in the browser too: add such a file to the files of the browser and open it, or use File → Export → Word and File → Export → OpenDocument and save the result on the computer. Formulas, tables, images, footnotes, the numbers and the references are kept in both directions; see Help → Reference guide → Compatibility with other formats. Markdown files (`.md`) are read and written in the same way.
- The shadows of the chat rooms and of the remote directories are grey again: in the browser they were stripes of green and of noise. The browser uses the small copies of the pictures of the shadows which come with TeXmacs, in grey with transparency, a format which was read as if it were in colours. And the pieces of a shadow for which a box has no room are left out: they were drawn whole, across the box and the page.
- The remote tools say what happens with the server. The footer says `connecting to...`, then `connected to ... as ...`; the top of the Remote menu and the cloud icon say `Connected to host as user (40 ms)`, the time being that of the last answer of the server, which is asked for a sign of life every ten seconds. A server which does not answer for 25 seconds is said so, and when it answers again; meanwhile its cloud has an amber badge, in place of the green one of a connection which works. The cloud is struck through after a connection was lost. A connection which ends otherwise than by Remote → Logout is said to be lost, in a dialog and in the menu (`Connection lost: user@host`), until you log in again; a login to a server which is not there, or which never answers, fails with a message after ten seconds. It all went unsaid before: the menus stayed as they were and the requests waited for ever.
- In a live document you see where the others are: the cursor of each other user is a bar of a colour of its own, with the name of the user above it, which follows what that user does; Remote → Live document lists who else is in the document.
- The input fields whose width is left to the interface (the passphrases of GnuPG and of the wallet, the names of the remote files) have the usual width of a field, and take the room of their dialog: they were 30 points wide, three or four letters. The widths in `em` of the dialogs follow the font of the interface.
- The thumbs of the scroll bars are never shorter than 30 points: in a long document they shrank to a few pixels, which the mouse could hardly pick.
- The tabs of the windows have a cross to close them and nothing else: their menu, with Move to a new browser tab, is gone.
- Save a backup (it was called Download a backup) and Restore a backup... are buttons of File → Files in this browser... too, next to **Close**.
- File → Files in this browser... has a third place, **Your TeXmacs folder**, between **Your files** and **Files of TeXmacs**: it shows `.TeXmacs`, with the preferences and the styles, packages, fonts and Scheme code you added, which can be opened, renamed, deleted, saved as copies and added to as your other files. It is there in the dialogs to open and to save too.
- The remote tools (Tools → Remote tool, then the Remote menu) were checked against a TeXmacs server, from the browser and from the desktop version, alone and together in a chat room and in a live document. The corrections: the name asked by Remote → Rename has the width of its dialog (it showed a few letters), and its button Ok takes the name as typed (it renamed nothing unless Return was pressed in the field); the preferences of the server say whether the server has `rsync` (they showed an error); the history of a remote file keeps a version saved again within five seconds; the tabs of remote directories and of the lists of chat rooms, shared resources and live documents have a title, not their address; and the browser, which cannot be a server, no longer offers Remote → Start server.
- Save a backup and Restore a backup..., in the menu **Upsilon**: all your files and your preferences in one zip archive, to keep them safe or to move them to another browser (see **Your files**).
- Edit → Preferences → General → Interface scaling is obeyed, as in the Qt version, and at once, without a new start of TeXmacs: the whole interface, with the documents and the windows themselves, is larger or smaller by that factor. It had no effect. In the browser it scales what TeXmacs draws, not the tabs and the menu of the page, which follow the zoom of the browser; the address `?scale=1.5` sets it for one visit.

### 7 October 2026

- A new look, in the colours of before: rounder menus whose items follow their corners, rounded tabs in the column of tabs, and short animations when the menus, lists and dialogs appear.
- A new icon set, Lucide, with thin lines and pastel colours inside which tell the kind of an action (documents in blue, editing in amber, searching in violet, inserting in green, the look of the text in rose): choose it in Edit → Preferences → General → Icon set (the default is still the neo-classical set). The buttons of the icons are square, and the two columns of icons at the left match.
- The browser asks before closing or reloading the page while documents have unsaved changes.
- Each tab of the column has a menu (its `...`, or a right click): Move to a new browser tab moves its document to a new tab of the browser.
- The other tabs of the browser in which TeXmacs Upsilon is open keep the documents they save (only the preferences are kept by one tab), and each tab sees the documents the others saved.
- The page is built from the branch `upsilon_texmacs`, which gathers the other lines of work of the repository: it has their newest state (the OpenType mathematics, the citations from Zotero, the icon sets) and the whole developer documentation (Help → Developer documentation). Its sources are on [GitHub](https://github.com/mgubi/texmacs/tree/upsilon_texmacs).
- More fonts for text and mathematics come with the page: Garamond, Old Standard, IBM Plex, Noto Sans, Lete Sans, GFS Neohellenic and Computer Modern Sans (in the font menus of the footer and of Document → Font), with Inconsolata as the typewriter font of Palatino, Times, Bookman, Schoolbook and Euler. As the other fonts, each file is fetched the first time a document uses it, and kept by the browser for the next visits.
- The typewriter font of sessions (and of the prompt of AI sessions) is the one of the font of the document, as in the rest of the text, and the spaces of a monospaced font take one cell.

### 6 October 2026

- The tabs of the windows, the menu **Upsilon** and its dialogs follow the dark theme, as the rest of the interface (the theme of the preferences, or the appearance of the system).
- This page tells which commit made the build, the components of the program with their versions and the checksums of their sources, the sizes of the program and of the files, and the plug-ins with the programs they run, where they come from and how large they are (*This build*, above).
- The plots of the examples of R and Python and the figure of the page layout (Help → Developer documentation) are shown: they were PostScript, which the browser cannot draw, and are now PDF.
- The help of the Python and R plug-ins is there (Help → Plug-ins), with how they run in the browser: it was left out of the files of the page.
- PDF pictures are shown again (they were a question mark since the windows are drawn by the GPU).
- The menu **Upsilon** says how the page draws: with the GPU (WebGL2 and ThorVG, whose version is given with the other libraries) or with MuPDF, and why.
- The tabs of the windows are in a column at the left of the page, which leaves the whole height to the document; the column folds to small tabs with the initials of the windows, which grow into whole tabs (the name and a cross to close the window) under the mouse.
- The tabs of the windows can be dragged to another place; when they do not fit in the column, chevrons above and below them scroll them; **New window** comes after the last tab. Its right edge changes its width, and folds the column when it is dragged far enough to the left.
- The document no longer flickers or jumps while the page or the column is resized.

### 5 October 2026

- Your files are kept as soon as they change (within a second), and no longer every five seconds; a large folder of files no longer slows this down.
- Two tabs no longer overwrite each other's files: a second tab of TeXmacs Upsilon is read-only, says so, and can take TeXmacs over with **Use TeXmacs here**.
- A reference of Zotero cited from the search window is copied at once into the database (or into the BibTeX file of the bibliography), and the document remembers its item: the bibliography no longer depends on finding the citation key on `zotero.org`, which does not search the keys.
- The panel *Updating current buffer, please wait* of Document → Update → All goes away once the update is done (it stayed until a key or a click), and its rounded corners no longer show a square frame. A bibliography inserted without file takes the references of Zotero which the document cites, in a file exported from Zotero, at Document → Update → All.
- While Zotero answers come from `zotero.org`, the footer says what is asked (a search, the references of a bibliography...) and for how long, then how long it took or why it failed; the search window of a citation shows *Searching zotero.org...* under its results.
- The window which turns on the wallet takes the passphrase at `↩` as well as with **Ok**, and says so when the passphrase is wrong (before, `↩` did nothing and a wrong passphrase was not reported).
- Citations from Zotero, read from your library on `zotero.org` with an API key (made on `zotero.org/settings/keys`, given in Document → Bibliography → Zotero settings..., and kept in the wallet when it is on): the search window of a citation (Focus → Search references) lists the references of Zotero, the keys are completed from it, and the bibliography takes its references. The Zotero application itself cannot be reached from a web page. The answers of `zotero.org` come in the background, without stopping the page. Without a key, TeXmacs asks for it when it is needed, after opening the wallet if it is closed (as for the keys of the chatbots). See the page *Citations from Zotero* of the manual, in the chapter on links and bibliographies.
- The wallet works in the browser, encrypted by the browser and opened with a passphrase or a passkey (Touch ID...): the tab **Security** of the preferences. The key of the Albert service of artificial intelligence goes there when it is on.
- Sessions of chatbots: ChatGPT, Claude (new), Gemini, Mistral and Ollama, asked by the browser. Their keys are given in Insert → Session → Preferences, and kept in the wallet when it is on; **Update the list of models** asks each one which models the key gives. A session begins with the name of its model, and the answers are shown as they come, set as far as their LaTeX is complete (an environment or a formula which is not closed yet waits for its end); executable folds of chatbots work too. A question is sent with the conversation above it in the session as its context. The TikZ pictures of an answer become folds of the TikZ plug-in, its SVG pictures images, and the answer as it came is kept in a fold after it. See the help of the AI plug-in in Help → Plug-ins.
- The SVG pictures (those of TikZ among them) are in the PDF which is printed, as drawings: they were the sign of an unknown image.
- The pictures of an answer of a chatbot are made as soon as they are complete, while the rest of the answer comes.
- The chatbots are told how to write LaTeX which TeXmacs takes well; these instructions can be changed for each one (Instructions, Edit, in its preferences). The lists with options of `enumitem` (`\begin{itemize}[nosep]`) of an answer are no longer lost.
- Desktop version without Qt (Vue): the requests to the web (the chatbots) are made with the library libcurl rather than the program curl, when it is there (as on macOS and Linux): an interrupted answer really stops (the chatbot stops writing it), and the keys are no longer on a command line.
- Tools → AI engine, **Correct** and **Translate**: without a key, the key is asked for; an error of the chatbot is said on the status bar, and the selection is replaced only by an answer (it was cut first, and an error took its place).
- Desktop version of the chatbots: their answers are shown as they come, as in the browser, and a question which is interrupted stops its request; their TikZ pictures are drawn by the TikZ plug-in of the desktop (they made a whole page). A question interrupted before the chatbot began to answer no longer gives an error.
- The menu of the font in the footer (when it is interactive) is the one of the focus bar: the fonts of text and mathematics, those of text only by kind, and the selector for the others; it sets the font at the cursor (in a formula, its font). It was the old menu of the fonts.
- Answers of the chatbots: an error of OpenRouter says what the provider of the model answered (a free model which is *temporarily rate-limited upstream*, for instance), where it said *Provider returned error*; an answer in plain text (the words with an image) is in the font of the text; the TikZ pictures may compute coordinates (`$(a)!0.5!(b)$`, library `calc`) without loading it.
- Each session of a chatbot has its own model, kept in the document: two sessions of Gemini may ask two models. The menu of the focus bar changes the model of its session, and each answer says which model gave it (in the fold of the answer as it came).
- When the wallet is asked to be turned on twice at once (a key asked for, a key given), there is one dialogue, whose answer goes to both: a second one stayed open.
- LaTeX import: no multiplication is put before a text in a formula (`$a\text{ if }b$` gave $a \text{ if } b$), and `\parbox[t][3cm][c]{2cm}{...}` is read with all its options.
- Code copied out of TeXmacs (a code block, the answer of a chatbot as it came) keeps its `...`, which became an ellipsis (`\foreach \x in {0,...,5}` of TikZ then failed).
- An error of TeXmacs (a menu of a plug-in which cannot be built...) is shown in the window of the error messages and in the status bar, as on the desktop: it stopped the page, which had to be reloaded.
- LaTeX import (and answers of the chatbots): a space which begins the argument of `\text`, `\textbf`, `\emph`... is kept (`f\text{ continuous}` showed *fcontinuous*), and the lists with options (`\begin{itemize}[nosep]`, a `description` with options) keep their items.
- The text of a `\parbox` imported from LaTeX is text, also in a formula (it was read as mathematics). In an answer of a chatbot, a `\parbox` alone in a displayed formula is shown as a paragraph.
- The chatbots are together in Insert → Session → AI, each a submenu of its models: the session starts with the one chosen (and the executable folds of Insert → Fold → Executable are grouped the same).
- The model of a session of a chatbot is shown in its focus bar, in a menu which changes it for the next questions (by provider for OpenRouter), with **Other model**, **Update the list of models** and its preferences. (It was there twice after a key was given or the wallet opened.)
- The answers of OpenRouter which come after its messages of waiting (`: OPENROUTER PROCESSING`) are read; they were an unexpected answer.
- OpenRouter sessions: the models of many providers with a single key (`anthropic/claude-sonnet-4.5`, `deepseek/deepseek-chat`..., or `openrouter/auto` which chooses), its image models among them. **Update the list of models** lists them all (a list of models was cut at the first backquote of the descriptions of the models).
- The TikZ pictures of an answer whose code has `...` (as `\foreach \x in {0,1,...,5}`) are drawn: the dots became an ellipsis, which TikZ refuses. The conversation sent again keeps them too.
- The chatbots are in Insert → Session → AI before they have a key. A session without a key asks for it: it opens the preferences of the chatbot, or first the wallet if it is closed (it may hold the key). A key given while the wallet is closed opens it, to be kept there.
- Images in PNG or JPEG in the answers of the chatbots: the models which draw (`gemini-2.5-flash-image` of Gemini, `gpt-image-1` of ChatGPT...) make a painting or an artistic rendition of what is asked, shown as an image of the answer; their instructions say so.
- The answer of a chatbot can be stopped (the stop button of the session, **Interrupt execution**, or Focus → Interrupt execution): its service is told to stop writing it, and the question can be changed and asked again.
- The name of a file can be typed again in the panel of File → Save as (the characters did not come in).
- TikZ: the surfaces of `pgfplots` (`\addplot3[surf]`) are drawn; their drawing went too deep for MuPDF.
- TikZ: the diagrams of `tikz-cd` whose drawing was lost (its SVG was not well formed) are drawn. In an answer of a chatbot, a diagram alone in a displayed formula is a picture, and a picture which was cut by the limit of the length of the answer is shown as its code, with the rest of the answer; Claude may write longer answers.
- TikZ: the libraries of `pgfplots` which TikZJax lacked (`fill between`, group plots, polar axes...). The pictures of the answers of the chatbots keep the settings of their preamble, and their minipages are set as their contents; an answer which comes no longer gives errors for a command whose arguments have not come yet.
- The **Busy** sign of a session or a fold which waits for its answer is animated.
- After an update of the page, the caches of TeXmacs in your browser are cleared: the styles, files and documentation of the previous version were sometimes still used.
- The input fields of the dialogs whose width is given as a multiple of the default one are no longer as wide as the window (the buttons of the dialogs of the wallet were out of sight).
- Faster Scheme: the macros of a piece of code are expanded once, not each time the code runs (the export to LaTeX is about 15% faster).
- The windows are drawn by the graphics card (WebGL2): scrolling, zooming and every frame cost the processor two to four times less, with the same text as before. Add `?gpu=0` to the address of the page to draw as before, in a browser where something looks wrong.
- Dates: date gives the date (it gave nothing), its formats such as `MMMM d, yyyy` or `dd/MM/yy` work, and numbers keep their zeros (`2026-10-05`). The names of the months and days are in English.
- Long HTML documents are imported (about two thousand paragraphs stopped the import without a message), and the equation arrays of LaTeX (`eqnarray`, `align`...) are imported as in a desktop version which has run before (the first time, their content did not become a block).
- Questions about the document: Tools → Ask about the selection puts a session of the chatbot of Tools → AI engine after the paragraph of the selection, with the selection in its input, for the question which is typed after it; Tools → Ask about the document puts one at the cursor which sends the document with each question. The menu of the model in the focus bar of a session turns this on or off (**Send the document as context**): the document is sent as LaTeX, without the sessions of chatbots, and Claude keeps it in its cache, so that the next questions about it cost less.
- Chatbots which reason: their reasoning is shown while it comes and kept folded before the answer; **Reasoning** in the focus bar of the session (or in its preferences) asks for more or less of it.
- Each answer of a chatbot is followed by its tokens (and its cost with OpenRouter); the menu of the model gives the sum for the session. **Insert answer** in the focus bar puts an answer after the session, as paragraphs of the document.
- A question which an engine refuses for a while (too many requests, an engine overloaded) is asked again after a few seconds, three times at most.
- The long lists of models (OpenRouter) are in alphabetical ranges: a few entries at the top, then the providers, then their models. Insert → Session → AI lists the chatbots alone: a session starts with the model of the preferences, and another one is chosen in its focus bar.
- Executable folds of chatbots (Insert → Fold → Executable → AI): each asks its question alone (with the document, if it is chosen in its focus bar), with its own model, and keeps its answer, which is the answer alone; unfolding it again does not ask again (`Return` in its question, or **Ask again**, does). Its focus bar says **Question changed** when its question was changed since its answer.
- The cost of an answer of ChatGPT, Claude, Gemini or Mistral is estimated from the prices of its model (**about \$...**); the menu of the model also gives the tokens and the cost of all the answers of the document (those of the folds among them).
- Python sessions and executable folds (Insert → Session → Python): Python 3.14 runs in the page (Pyodide, loaded from the network by the first input), with the packages which an input imports (`numpy`, `sympy`, `matplotlib`, `pandas`, `scipy`...). The results of SymPy are formulas, the figures of matplotlib pictures. Stop ends Python while it computes; it starts again with the next input. See Help → Plug-ins → Python.
- Spell checking (Edit → Spell, and the words underlined while typing with **Continuous spell checking** in the preferences): Hunspell is in the page, and the dictionary of a language is fetched the first time it is needed (from the dictionaries of [github.com/wooorm/dictionaries](https://github.com/wooorm/dictionaries), for about thirty languages), then kept in the browser with the words which you insert. The misspelled words are highlighted, not hidden by a box.
- R sessions and executable folds (Insert → Session → R): R runs in the page (webR, loaded from the network by the first input), its plots are shown after the inputs which make them, and `install.packages` installs the packages built for webR. Stop ends R while it computes; it starts again with the next input. See Help → Plug-ins → R.
- A third faster start on the next visits (about 1 s instead of 1.5 s once the page is loaded): the files of TeXmacs had the time of each visit, so that it merged its font database again at every start and lost the caches of its fonts and of its directories.

### 4 October 2026

- Fixes in the Scheme interpreter: a crash which could happen the second time some functions ran (for instance when editing graphics), an error in a document no longer escapes from the typesetting, long runs of one character in a document are saved and cached correctly, and plug-ins keep all their settings when TeXmacs starts from its plug-in cache.
- In a JavaScript session, `TeXmacs.show` shows TeXmacs content at once, while asynchronous code runs; executable folds show their output as it comes, as sessions do, with every plug-in.
- More examples in the help of the Asymptote, TikZ and JavaScript plug-ins, and a link to it at the start of their sessions.
- A simpler panel while the page loads: a bar and one line which says what happens. It fades out once TeXmacs is ready.
- A click puts the help balloon of a button away, and no balloon comes while a menu is open, where it would hide the menu.
- The arrows of the submenus, and of the other menus and lists, are solid triangles.
- The keys which compose: the dead keys of many keyboards (the `^` or the diaeresis of a Swiss or a French keyboard), the accents of a Mac, and the input methods of Chinese, Japanese or Korean; the text being composed is shown in the document, and the panel of the system (the accents of a held key, the candidates of an input method) appears at the cursor.
- A copy keeps its structure when it is pasted into another tab of TeXmacs, or into the page reloaded (it was pasted as text).
- The shortcuts with Option, Control or Command work in browsers which hide these keys from the page, as LibreWolf (Option+arrows moved by characters instead of words).
- The Asymptote plug-in in the browser: sessions and executable folds (Insert → Session → Asymptote) make Asymptote pictures with Asymptote itself, compiled to WebAssembly; their labels are set by TeXmacs from their LaTeX and can be edited, and in a fold the code follows. See Help → Plug-ins → Asymptote.
- JavaScript sessions and executable folds (Insert → Session → JavaScript): the JavaScript of the page itself, with TeXmacs at hand (`TeXmacs.scheme`), and a file `my-init-javascript.js` run at each start (Developer → Open my-init-javascript.js). See Help → Plug-ins → JavaScript.
- Copy in Safari: `⌘C` and `⌘X` copy for the other programs too (the system kept its old clipboard), with the HTML of the copy; a copy from a menu offers the dialog **Copy for other programs**.
- Executable folds evaluate again in every case (depending on the order TeXmacs started in, `↩` could turn a fold into an empty output).
- A crash of the page on some keys (in the editing of a formula) fixed in the interpreter of Scheme.
- The help pages keep the backslashes of their examples of code.

### 3 October 2026

- The TikZ plug-in in the browser: sessions and executable folds (Insert → Session → TikZ) make TikZ pictures with TikZJax, a TeX which runs in the page; the text of a picture is set by TeXmacs and can be edited, and in a fold the source follows. See Help → Plug-ins → TikZ.
- Plug-ins in the browser, which run beside the page (as Web Workers); the list of the plug-ins is made again after an update of the page, and a plug-in which fails no longer hides the others.

### 2 October 2026

- Tighter tool bars.
- The full manuals (Help → Full manuals) no longer crash the page.

### 1 October 2026

- Edit → Paste from browser...: a dialog which gets what was copied in another page or program, in the formats of Edit → Paste from.
- Fast typing no longer lags behind the keys.
- The Remote menu connects with secure WebSockets (`wss`) when the page is served over `https`.
- The loading panel shows TeXmacs, its version, and what it loads.
- The keys of the shortcuts are shown with the symbols of a Mac, in the font of the menus.

### 30 September 2026

- This page, Help → TeXmacs in the browser.
- The fonts are loaded one by one, the first time a document uses them, instead of all of them in the background (28 MB less).
- An interactive status bar: the character before the cursor, a swatch of the colour, and a right click on a tag opens its Focus menu.
- The panel of the files: a PDF or an image opens in a tab of the browser; its buttons say that the files stay in this browser.
- On a Mac, Control+click is a right click.

### 29 September 2026

- Downloads and requests to the web are made by the browser: documents can be opened from the web.
- The links to other sites open in the browser.
- The logo of TeXmacs Upsilon, which is also the icon of the page.
- A document at an address with a port opens instead of crashing.

### 28 September 2026

- The address of the page opens a document (`?open=...`) and passes options to TeXmacs.
- Presentation mode, in full screen.
- The shortcuts with Shift and the command key on a Mac.
- The page uses no processor while nothing happens.
- The bars and the side tools of the View menu apply to all the tabs.

### 27 September 2026

- TeXmacs Upsilon is published on GitHub Pages, built by the continuous integration of the repository.
- The clipboard of the system, with the shortcuts of the platform of the browser.
- Printing: the PDF of the document in a tab of the browser.
- Scrolling with a trackpad follows the fingers.
- The Remote menu, through a TeXmacs server which accepts WebSocket clients.
- The storage of the page: its size, its removal, and the files of TeXmacs itself.
- The **Upsilon** menu: the progress of the loading, the software of the page, more information and the limits.
- The fonts of the PDF files are embedded correctly (a fix to MuPDF).
- A plug-in which cannot start its program no longer freezes the page.

### 26 September 2026

- The first version of TeXmacs in the browser: TeXmacs compiled to WebAssembly with the Vue interface, a tab per document, the frame of the page, the files of the page (with the files and folders dropped on it), and the files of TeXmacs loaded in the background.

(c) 2026 Massimiliano Gubinelli

Permission is granted to copy, distribute and/or modify this document under the terms of the GNU Free Documentation License, Version 1.1 or any later version published by the Free Software Foundation; with no Invariant Sections, with no Front-Cover Texts, and with no Back-Cover Texts. A copy of the license is included in the section entitled "GNU Free Documentation License".
