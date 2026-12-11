# Blocks of lines of code (`code-lines`)

A source file of hundreds of thousands of lines (#710: a 19.8 MB `parser.c`
passed 3 GB while it was typeset) is typeset as a **block of lines**: its
document of lines is typeset by a bridge and a box of their own, chosen by the
environment variable `code-lines`. A plain line is a row of a monospaced font
on a grid of cells, with no line items and no paragraph of its own in papyrus
mode. The features of programs (tree-sitter, the language servers, see
[code-features.md](code-features.md)) work in it as in any document of lines:
the tree is the same, only its typesetting differs. Tracking issue: #797.

## The tree and the variable

    (document "line 0" "line 1" ...)      with code-lines = true

- **No tag.** The lines are an ordinary document; the environment variable
  `code-lines` (`true`, default `false`, `env_default.cpp`) says that it is
  typeset as lines of code. A source or text file has it in its initial
  environment; a block in another document is
  `<with|code-lines|true|<document|...>>`. Everything which works on a
  document of lines (editing, undo, search, the cursor, the converters, the
  language servers, tree-sitter, `go-to-line`) works unchanged, and an older
  TeXmacs, which ignores the variable, shows and edits the lines as
  paragraphs. (A first version had a tag `code-lines` around the document:
  every place which lists the primitives, the cursor, the focus and the
  converters needed a case for it, and the lines of a buffer were no longer
  its body; see #798.)
- **Loading.** `source_document_to_tree` (source files, saved as they were
  loaded) and `verbatim_document_to_tree` (texts) set the variable unless
  the preference `code lines` is `off`; `TEXMACS_CODE_LINES=0` or `1`
  overrides it (tests). `code_lines_wanted` in
  `Data/Convert/Verbatim/verbatim.cpp`; also a file of one line or none.
  Preferences › Convert › Verbatim (Source code) has the preference. Format ›
  Source code › Lines of code switches a document (`toggle-code-lines`, in
  `generic/format-menu.scm`, also offered for texts: `code-lines-text?`); a
  source file or a text is not modified by it, since it does not save it.
- **Saving.** The lines are saved as before; `tree_to_source` gives the file
  back byte for byte (tabs and the other control characters are `<#9>`,
  `<#x>`). A text (`verbatim_document_to_tree`) is imported as before, its
  tabs as spaces: it is not a program, and a tab `<#9>` would be an error
  in its other typesetting (a line with markup, its paragraphs). LaTeX
  writes the tabs of verbatim content as spaces up to the next stop of 8
  (`tmtex-expand-tabs`).
- **The choice of the bridge** (`Typeset/Bridge/bridge_document.cpp`). The
  bridge of a document reads `code-lines` when it is typeset (the variable is
  then one of its inputs, so that a change of it typesets the document
  again) and either makes the bridges of its paragraphs, one per line, or
  hands the document to `bridge_code`, which makes none; the notifications
  and the typesetting then go to the one in use. Its paragraph bridges are
  made at the first typesetting only, not when the bridge is made, so that a
  long file never has them. `code-lines` is the mode of that document only:
  the documents inside its lines or its paragraphs are typeset as
  paragraphs (it is false there, `rich_paragraph` and the paragraph mode of
  `bridge_document`). A document with a line which holds paragraphs (a
  document, a `with` of a document: `has_paragraphs_line`) is typeset as
  paragraphs, since a line of code is one row and its paragraphs would not
  wrap; a line of a source file is a string, the test is quick.

## Typesetting (`Typeset/Bridge/bridge_code.cpp`)

- **Records of the lines.** A line has a record when it needs one: wrapped
  into several rows (`code_breaks`, at the width of the page; a tab goes to
  its stop, see below), with markup or layers, or always in paper mode. The
  notifications (`notify_insert`, `remove`, `split`, `join`, `assign`) keep
  the records at the places of their lines (`lines_inserted`,
  `lines_removed`, `line_changed`); the tree of the editor is changed in
  place, `st` is not rebuilt. A short plain line has no record and is looked
  at again only when it changes (`plain`). `TEXMACS_TYPESET_CACHES=check`
  makes them all again and counts the differences (suite `code-lines-check`).
- **Papyrus.** The block is one box (`code_box`, `Typeset/Boxes/Basic/
  code_boxes.cpp`), which draws the visible lines from the live document, and
  a sparse list of *special* lines: wrapped lines (their texts and the starts
  of their rows), lines typeset by the concater (their boxes), folded lines.
  The depth of a line is `k * pitch` plus what the special lines before it
  add (`tall_cum`), so a click, a cursor or a redraw finds its line by a
  binary search. The box has no children for the generic code; `subbox (k)`
  makes the box of a line when it is asked for.
- **Paper.** A line is a paragraph of its rows (`code_row_box`). The rows are
  made as those of templates of paragraphs of 1 to 5 rows, so that the page
  breaker gets the penalties of an ordinary document
  (`stacker_rep::new_paragraph`), and are made again only for the lines which
  changed (`psig`). The first and the last line are typeset with the line
  items around the block.
- **Lines typeset by the concater** (`rich_line`): a line with markup (strong,
  em, colours, math, images...), or with layers (below). Its items are put on
  the grid of the cells (`rich_paragraph`): a string a cell per character (a
  wider font is split into its characters), another box the cells it needs.
  With `code-tall-objects` = `shrink`, an object taller than a row is scaled
  to it (`code_fit_box`, which scales the clicks, the cursor and the
  selections too).

## The features of programs

- **Colours.** A language with states at the starts of the lines
  (`language_rep::has_line_states`, `colour_line`: prog and C++, for the
  comments of several lines) is coloured by a lexer of the block
  (`code_lexer`), from the first line whose state is not known; the colours
  of the lines drawn last are kept. Another language is asked each time a
  line is drawn, on the line of the document: tree-sitter's wrapper reads the
  highlight observers of the line, which `treesit-schedule-updates` changes
  after a parse (an `update-path` of the line, which drops what the block
  kept for it).
- **Layers** (`code_line_layers_of`: the colours and the inlay hints of a
  server, on almost all the lines of a file). They are drawn by the box, as
  the colours of the syntax, only for the lines which are drawn: a line
  with layers is a plain line, typeset by nothing. The colours of the
  layers are put over those of the syntax (`code_overlay_layers`, as
  `typeset_layered_string` does in a paragraph); a hint takes the room of
  its characters (a cell each) before its character, in the positions of
  the line (`code_line_hints`, `code_xpos`: the cursor, the clicks, the
  selections and the soft line breaks see it; the position of the
  character is before the hint, the character after it, as editors put the
  cursor next to a parameter hint: a row which starts at a hint starts
  with it, a space before a hint ends before it) and is drawn in grey, on
  the row of its character. The colours are not kept: a change of the
  layers, the language, the colours or the comments before the line is
  seen at the next drawing. The hints take room, so they are in the
  record of the line with its soft line breaks (`line_rec`): a change of
  the hints is seen when the line is typeset again, which the server
  asks for in the current buffer (`update-path` in lsp-decorate.scm); in
  another buffer, a line which the new hints make wider than the page
  wraps when it is next edited.
  `typeset-code-rich-made` counts the lines typeset by the concater (with
  markup).
- **Folds** (`code_line_fold_state`). A hidden line takes no room and is not
  drawn: in papyrus, the lines after it are a line higher; in paper, its page
  items are hidden, as `bridge_rep::fold_line` does. The line before hidden
  lines ends with `...`. Not when printing (`typeset_folds`). The block looks
  for folds only when the core says some line may be folded
  (`code_folds_possible`).
- **Tabs** (`<#9>`): they go to the next stop of `prog-tab-width` (the
  preference "editor:code tab width"); another control character is a cell
  wide. The positions of the characters (`code_xpos`) are those of the font,
  with the tabs at their stops: the cursor, the clicks, the selections and
  the soft line breaks use them. Tabs are always shown as an arrow;
  `code-invisibles` = `true` (Format › Source code › Show invisible
  characters) also shows the spaces, the ends of the lines and the control
  characters.

## Measurements

A C file of 200000 lines (40000 functions of 5 lines, with tabs and
comments), the cursor at the line 150000, s7 build, macOS (M4), headless,
4 November 2026; a key is `update-forced` and `apply-changes` after it:

| | with the block | without |
|---|---|---|
| load and typeset (papyrus) | 2.4 s | 9.5 s |
| a key, papyrus | 14 ms | 50 ms |
| Return, papyrus | 16 ms | 152 ms |
| to paper mode | 1.1 s | 5.6 s |
| a key, paper | 270 ms | 360 ms |
| Return, paper | 530 ms | 900 ms |

In paper mode, most of what is left is the page breaker: it reuses its
search for a key, but its passes over all the items (signature, matching
with the previous search, tables) run again when the number of lines
changes.

Tree-sitter's parts: a long region is parsed by parts of about 2000 lines,
cut at the nodes of the top level which start a line
(`Plugins/TreeSitter/syntax_region.cpp`), or at the nodes inside a node of
the top level which only holds them (`part_container`: the `declarations`
of Haskell, whose files were never cut before, #1083). A file without such nodes (e.g.
200000 statements indented at the top level of a C file, which are errors)
is one part, which an edit parses again incrementally (about 0.4 s for
200000 lines), and which `group_update` tried to cut again at each key,
parsing it whole (1 s more): a fix of tree-sitter of its own, outside this
work, the same with and without the block: #811. A file which had been typeset as paragraphs
once (a line of paragraphs inserted and removed, Lines of code switched)
was 3 times slower per key in a block (45 ms), tree-sitter's colours of all
the lines being copied at each key: #811 too (11 ms).

A part is joined to the next ones when the lexer read one of its tokens
beyond the first character of the next part (`read_past`: an unclosed
comment or string, which may end in a later part, #814; tree-sitter keeps
how far it looked after each token, and with each node the furthest of its
tokens), and a part is cut only where no token before the cut was read
beyond its first character. (The external scanner of JavaScript reads
through a comment line after a function to the next line: the cut is then
after the comment, a line further than before, in files made of such
blocks.) The last token before a cut reads the newline, and the newlines of
Python read the indentation of the next line: they stop there. At the end of
a part, the check parses the part again incrementally with the next lines
after it, up to the first one which is not blank, as in the whole text, and
looks for a token read beyond the first character of that line which is not
a space. It runs only when the edit added errors to the part, changed the
syntax of its last line which is not blank or of the lines after it, or made
a token which is not blank, in the lines whose syntax changed, read to the
end of the part. Such keys cost a second parse of the part: in real files,
1.2 to 1.7 ms instead of 1.1 to 1.3 in C++, 36 to 39 ms instead of 31 to 33
in Python, about 27% more in JavaScript (the scanners of Python and
JavaScript are in Scheme), and in a part where tree-sitter parses again up
to its end at each key (a Lua file with an error of 4000 lines) 2.2 to 2.6
times the time of before. The parts joined are twice as many at each step. A
comment which does not end makes the lines after it one part: in a C file of
100000 lines, typing `/*` near the start took about 0.5 s, and a key after
it about 60 ms (55 to 67), while the comment was open (tree-sitter lexes the
comment again to the end of the file at each edit after it); before, the
colours were wrong.

Not seen: what tree-sitter gives up when it recovers from an error. The
lookahead of the tokens of an attempt which the parser abandons is lost, so
an opening which is an error in its part (an unclosed `#=` of Julia,
backticks of JavaScript, triple quotes of Python, often, even `x = """`
before some statements) may leave the part not joined, and the closing typed
later in another part is not related to it. Whether the old join after an
error at the end of a part makes up for it depends on where the parts are
cut, so that the base and this change are wrong in different cases of this
kind (random typing in JavaScript and TypeScript: each of them wrong in some
runs where the other is right). Seeing those needs the parse of the whole
text (in the idle time, or a whole tree kept besides the parts).

## Known differences

- **The paragraph after a block** (in a document, papyrus mode) is 262 units
  (about a pixel at 10pt) higher than after the same lines as paragraphs.
  The stacker places a line at the pitch below the one before only when
  the two are short (`shove_delta`, "enough place"); the block is one tall
  line, whose baseline is the one of its first line, so the next paragraph
  is put below its bottom at the separation instead. It would take a stack
  box around the block, a level more in all its box paths; a source file
  has nothing after its lines.
- **A block is not aligned** by the paragraph mode (`par-mode` center or
  right): its lines start at the left margin, as in an editor of code.
  The rows are as wide as the page (the rows of the lines of paper mode
  are made from those of line 1, which an offset depending on the width
  of each row would break). In paper mode, the rows of the paragraphs
  made with the items of the bridges around the block (its first and last
  lines) end where their text ends, in the modes left and justify
  (`code_row_to_text`), so that a text before the block ("Proof.") is
  followed by its first row when the row leaves room for it (a wrapped
  first line is wrapped at the width of the page, and then starts on the
  next line), and the cursor after it is after its text; in the modes
  center and right that cursor is at the right margin.
- **A block nested in markup, papyrus mode** (`<with|code-lines|true|...>`,
  a surround, a proof; not a source file, which has nothing around its
  lines): the block is one box as wide as the page in the line of its
  paragraph, which finds its children by their x, and the markers of the
  bridges around it (the places before and after it) stay at the two ends
  of that line, as in a line of text:
  - the cursor after the block is drawn on the baseline of its last line,
    but at the right margin; what else comes after it (the right part of a
    surround, a QED) is there too, past the margin;
  - Up and Down from the paragraphs around go before or after the block
    rather than into its first or last line;
  - a click at or left of the left end of a line goes before the block.
  - Right from the end of the last line may go past some of the places
    after the block (their markers are at the right margin, and the
    editor looks for the next place by steps to the right which grow).
  Moving these places into the box of the block (a composite with the
  markers at the ends of its first and last lines, tried in November 2026)
  needs the rules by which a line of text tells apart the places at the
  same x (deltas, the outermost marker first), and its approximations left
  the cursor stuck in or skipping places of nested blocks: the line of the
  paragraph keeps them.
- **Text before a block** (the left part of a surround, "Proof."), papyrus
  mode: it is in the line of the paragraph with the block, which it moves
  right (past the margin for a full row), and Up and Down from the
  paragraphs around go to it rather than into the block (the line finds
  its children by their x).
- **A selection across a block with text in its line** (the left or the
  right part of a surround, papyrus mode) is drawn as one rectangle around
  its parts (the line of the paragraph joins them), past the right margin
  when a QED is selected.
- **Up after a block whose last lines are folded** goes into the hidden
  lines, as with paragraphs (in paper mode, the cursor after such a block
  is on the baseline of the next paragraph, also as with paragraphs: the
  hidden lines are clipped to a point).
- **A line does not change the environment** of the lines after it (an
  `assign` in a line). The environment at a place is that of the markup on
  the way to it in its own line (`bridge_code_rep::my_exec_until` walks the
  line with `env->exec_until`, without the fast environments). With the
  fast environments (the default), the environment at a place is made
  from the changes of the tags along the path (`typeset_exec_until`,
  `restricted_exec`), which also runs the assignments of the lines before
  it: an `assign` in an earlier line is seen there, while the typesetting
  and the other path do not see it.
- **`get-env "code-lines"`** at a place inside a line or a paragraph of a
  document typeset with code-lines gives `true` with the fast
  environments, while what is there is typeset with `false` (the DRD knows
  nothing of this rule); `false` without them. Nothing reads it there (the
  menus read the initial environment, `get-init`).
- **A document which changes mode** (a line of paragraphs inserted or
  removed, the variable switched) answers for its former mode whether the
  next pass is complete: the mode is decided when the document is
  typeset, in its environment (`wanted_mode`), which is not the one in
  which the question is asked. Nothing was seen to depend on it (labels
  and references come out the same).

## Tests

`code-lines` (in the regression suites, also as `code-lines-check`): the
places of the lines and the cursor as in a document of lines, edits,
wrapping, the rows made again in paper mode, the records, the colour states,
markup, tabs and invisible characters, shrunk objects, export and import,
the lines of a source file, folds, layers, tree-sitter in a block. The
sample `tests/documents/samples/code-lines.tm`.
