# Tagged PDF (PDF/UA-1)

Universities and administrations ask for accessible PDF documents: PDF/UA-1
(ISO 14289-1), a tagged PDF whose structure a screen reader follows, with
alternate descriptions for the formulas and the pictures, the language of
the text, and nothing drawn that is neither content nor marked as an
artifact. The request:
[forum.texmacs.cn/t/2191](http://forum.texmacs.cn/t/accessibility-support-for-pdfs/2191),
issue #945. A user had resorted to exporting to Typst
([texmacs-typst-exporter](https://github.com/ingolfschaefer/texmacs-typst-exporter)),
which gives up the typesetting of TeXmacs.

Both PDF writers write a tagged PDF, by default: *Preferences → Convert →
Pdf → Tagged Pdf, for accessibility*, the preference `texmacs->pdf:tagged`
(on), turns it off, and `TEXMACS_PDF_TAGGED=0` or `1` decides over the
preference -- the writer on MuPDF
(`src/Plugins/MuPDF/mupdf_pdf_renderer.cpp`, Vue since #942) and
PDFHummus (`src/Plugins/Pdf/pdf_hummus_renderer.cpp`, Qt and Cocoa). What
they share (the elements, the blocks of marked content, the order of the
children, the annotations, the XMP metadata) is `pdf_tags`
(`src/Graphics/Renderer/pdf_tags.cpp`); each writes the operators and the
objects its own way.

## How it works

**Where the drawing comes from.** Each box knows the place of its node in
the document (its inverse path, `ip`). When a renderer has a tagger,
`box_rep::redraw` sets `ren->tag_ip` to the box's `ip` around its
`pre_display`, `display`, links and `post_display` (a locus writes its
link in `post_display`); its children set their own. The renderer never
sees the document itself.

**From a place to the elements** (`src/Edit/Editor/edit_tagger.cpp`).
`print_doc` makes a tagger for the body when the PDF is to be tagged. For
an `ip` it gives the chain of elements on the way from the body to that
place: the tags of the table `pdf-tag-roles` (`tm-print.scm`, which a
style or a user may extend), and the paragraphs, which are the children of
a document (a P, or a Div when they hold paragraphs themselves).

* The text a macro writes (the number of a section, "Theorem 1.", the
  bullet of an item) has the place of the macro, after the marks of a
  decoration (`DECORATION...`), and belongs to its element.
* A box of no place in the body (the headers, footers, page numbers, the
  rule of the footnotes) has no element: an artifact.
* Headings: `H:n` in the table is a rank (`H:A` an appendix: a chapter
  in a document which has chapters, a section elsewhere). A heading is
  one level deeper than the headings above it, those of a smaller rank
  met before it in the pages and not closed by one of its rank since: no
  level is skipped (PDF/UA), and the headings of a rank under the same one
  have the same level.
* Lists: a child of the document of a list which begins with an `item`
  is an LI, with an Lbl (the `item`) and an LBody; one which does not (a
  second paragraph, an equation, a nested list, a pause) is in the LBody
  of the item before it.
* Tables: `tabular` (or a `table` which no tabular holds) is the Table
  (the document of a table in the form of a block is not a paragraph),
  `row` a TR, `cell` a TD, with `ColSpan` and `RowSpan` read from the
  `cwith` of the formats around the table, clamped to the table (no row
  spans in a table broken across pages, `table-hyphen`, as the typesetter
  does; as many columns as the shortest row). A row
  has all its cells,
  those which draw nothing included, and not those which a span covers
  (`row_cells`), so that the rows have the same number of columns.
* A formula (`math`, `equation*`, `eqnarray*`, `align*`...) or a picture
  is a whole: nothing inside it is an element of its own. The Alt of a
  formula is its LaTeX, without its environment and labels
  (`pdf-tag-alt`). The Alt of a picture is the variable `image-alt` around
  it, `<with|image-alt|A plot of the solution|<image|...>>`, which *Focus →
  Alternative text...* sets on an image (`set-current-image-alt`); without
  it, the caption of its figure, or else the name of its file (the
  export does not warn of it: see *Checking a document* below).
* A Sect (a bibliography, a table of contents, an index, a glossary, a
  list of figures) has the title its macro writes as a heading, of the
  rank of an appendix; the title of a slide (`tit`) is a heading.
* Included documents: the content of an `include` is typeset as a
  decoration of the include, one box of no place inside. A tagged PDF is
  therefore typeset from the body with each include replaced by the body
  of the `include` macro of the environment (std-automatic's, a style's)
  applied to its file, whose `include*` is given the document of the file
  as a second child: `<include*|f|doc>` typesets `doc` in place, as a
  child with places of its own, with what an include sets around it (the
  file, whether its scripts are trusted, the guard against cycles), in
  the three typesetters of `include*` (`bridge_rewrite`, the concater,
  `make_lazy_rewrite`). So a redefined `include`, a style without
  `part-info`, a script and a cycle give what they give without tagging.
  Only the `include*` which `print_doc` made are typeset so, found by
  their identity (`is_given_inclusion`, registered after `attach_dip`,
  which makes the nodes of no place anew): an `include*` of two children
  in a document is an error, as before, and cannot choose the trust of
  its content.
  Nothing is expanded in the preamble mode, nor when the body assigns
  `include`, nor in inactive markup or raw data, nor for a file which is
  being expanded (the typesetter reports the cycle). The `include*` is no
  element: the document holds the paragraphs.

  As the bridges read the tree of the buffer again at each place
  (`bridge_rep::my_resync`), this expanded body is the body of the buffer
  while the PDF is typeset and drawn, swapped in without telling the
  observers and put back after, also on an error (`body_swap`). The tables
  which the typesetting writes (the references, the auxiliary data, the
  attributes of the buffer or of its project) are put back too, in place:
  the labels of the expanded body lack the file they are in, which must
  not reach the document. The labels keep their numbers
  (`exec_auto_id`): the expanded body has those of the body, a tag of an
  included document numbers its labels on the `include*`, which has those
  of its include (as on the screen, where they are numbered on the
  include, the content of the include having no places of its own), and
  the numbers of the tags of the body are put back after.
  The buffer is as it was (convert-more checks the body, the auxiliary
  data and the labels after the document is typeset again).
* A link of the document (`hlink`) is a Link element; a link of no
  `hlink` (the call of a footnote and its way back) gets a Link of its
  own in the element of its text. A video is an Annot element.

**Marked content** (`tag_mark`). Before each drawing operation the writer
asks the element of the box being drawn (`tag_resolve`, cached for the
last `ip`). A change of element closes the block of marked content and
opens another: `/P <</MCID n>> BDC` for an element, `/Artifact BMC` for
none. Lines and fills outside a Formula or a Figure (rules, borders,
backgrounds) are artifacts. A block never crosses a text object (the text
object is ended first) nor an `ActualText` span (no new block inside one).

**The structure tree** (`write_structure`, when the document is closed).
The children of each element are put in the order of their places in the
document, then of their drawing: the reading order is that of the source,
whatever the pages do with the floats and the footnotes. MCR for the
marked contents, OBJR for the links (their annotations get `/Contents`
and `/StructParent`), the parent tree with the elements of each page by
MCID and of each link. Each page gets `/StructParents` and `/Tabs /S`. The
catalog gets `/MarkInfo <</Marked true>>`, `/Lang` (the language of the
document, `pdf-tag-language`), `/ViewerPreferences <</DisplayDocTitle
true>>`, and XMP metadata with the title and `pdfuaid:part 1`.

**PDFHummus.** The pages get `/StructParents` and `/Tabs` through
`OnPageWrite` of its extender, the catalog its keys through
`on_catalog_write`; the annotations are written at the end, so their
OBJR name them by the ids allocated when they were met. It writes a
`/CIDSet` for the subsets of CID fonts which does not identify exactly
their glyphs: in a tagged PDF it writes none (`hummus_write_cidset`, in
the vendored `DescendentFontWriter.cpp`), which PDF/UA allows.

**Fonts.** PDF/UA wants a Unicode value for every glyph drawn. The
glyphs of a font (`font_glyphs_rep`) carry the encoding their codes are in
(`encoding`, with the TeX metric, `metric`), said by the fonts which draw
through them, not guessed from a name: a TeX text font by its kind (`ec`:
Cork; `cm`: OT1, typewriter apart; `la`: T2A; `gr`:
`grmn.enc`; `adobe`: the Adobe standard encoding), a compound font by the
`.enc` file of the charmap of the entry (`cmmi`, `math-cal`...), a math
font by the section of its translator (`[cmmi]` of `math.enc`), a TeX
rubber font by its translator (`rubber-cmex`), a Unicode font as
`unicode`; the transformations of glyphs (`slanted`, `bolden`, the
effects...) have those of their font, `make_bbb` the double-struck forms
(`bbb:`), the poor fonts pass them to their base. A list is kept in one order
(by name), and the table of an encoding which only gives the letters as
themselves (`alphanum`, `capital`, `alpha`: the letters of a style) is
read last, so that a glyph drawn both as a letter of a style and as a
symbol (the Euler letters and the Fraktur symbols, both of eufm) is the
symbol; more generally a code which one encoding gives as a plain letter
or digit and another as a symbol is the symbol (x of cmbx, drawn by the
bold math font as x and by the math font as the bold x, is 𝐱), and of a
Greek and a Latin letter of one shape at a code (math-bold-1: b-Alpha,
b-up-A) the Latin one; a glyph only drawn as a letter of a style (R of
the math font Bbb, a letter of msbm) is that letter.

*One glyph, several characters* (#950). A map of a font gives one
character per glyph, but TeXmacs draws one glyph for different
characters: x of cmmib is x in the bold math font and 𝒙 (`b-x`) in the
math font, α of cmmib α and 𝜶; the sizes of a TeX font share one
program; a ligature of a TeX font stands for several letters. The fonts
which know what a glyph stands for say it to the renderer around its
drawing (`renderer_rep::begin_glyph_source`, the outermost font
deciding, and the writer taking it for that one glyph): a math font the
symbol or the letter it draws with one glyph (`math_font_rep::draw_fixed`:
`<b-x>`, `<bbb-R>`, `x`; not a sign, `-` being a minus, which the map of
the font says), a TeX text font (Cork, OT1, T2A, Adobe) its letters and
digits and its ligatures of letters (`ffi`, from where the ligature
program, `tfm->execute`, took each glyph; a code of a Cork font is the
character its map gives, `--` the dash; a math or symbol font says none
itself, j of cmsy being |), a TeX font of the symbols inside a text
(`special_draw`), a big delimiter of a TeX font its character
(`rubber_name_unicode`; not a big operator, whose name gives the
binary one), and a virtual font its symbol drawn as one glyph of its own
(a bitmap; not one drawn through its tree, even of one glyph). The first use of a code of a simple or Type 3 font
(MuPDF; of a glyph of a native font and a code of a Type 3 font in
PDFHummus, which keeps the first characters it is given) decides what
its `/ToUnicode` map gives: the characters said, or those of the table
when it was drawn first without a source. An occurrence which stands for
other ones says them with an `/ActualText`, and so does an occurrence
without a source after one which said another character (a `\` after a
`setminus`, the same glyph of cmsy): bold `a f` with a `b-f`
reads `af 𝒇` (`af f` in a reader of the maps only; Preview takes an
`/ActualText` of one character of the BMP only), a ligature of three
letters is ﬃ or ﬄ in the map (Ghostscript misreads three letters there)
and spelled by the `/ActualText`, and a size of a TeX
font no longer takes the characters of another one. The encoding tables
remain for the glyphs drawn without a source (an accent drawn over a
letter of an OT1 font, the markup of the symbol fonts, the pictures).
A delimiter of pieces gives its character to its first piece and nothing
to the others, each with an `/ActualText` of its own (`begin_glyph_text`).
A symbol of a virtual font drawn with several glyphs side by side (a
negation, `=` and `/`; a long arrow) says nothing: Preview reads an
`/ActualText` around them, or on each of them, as the text of the first
glyph and reads the others too (`≠ /`, `…..`), and MuPDF breaks the line
after an empty one. Preview also moves or drops a word space next to a
glyph with an `/ActualText` (`thenf`), and reads only the first piece of a
delimiter from its text.
*Rubber characters of slices* (#1082). A rubber character which a
virtual font draws as slices of glyphs (a wide brace of `tradi-long.vfn`,
an extensible arrow, a bracket of `emu-large.vfn`) is its character once:
an `/ActualText` around its slices (`begin_rubber_text`), as for the
delimiters of `poor_rubber`. The math font gives the virtual font the
name of the size (`<wide-overbrace-5>`, which is a size of
`rubber-overbrace-#` there) as the source; `rubber_name_unicode` also
knows the roots of the virtual fonts of no symbol of their name
(`varrightarrow`, `equal`, `lcurly`...). A reader of the maps only
still reads each slice: U+FFFD (nothing for a Type 1 font of an untagged
PDF; a TeX font of a table leaves out a code of no character there, where
PDFHummus gave the code itself: `;` for the leadsto of wasy, `z{|}` for
the pieces of the braces of cmex). `<leadsto>` (U+219D, as
`<rightsquigarrow>`) and the negations of no character of their own
(`<nleqslant>`, U+2A7D U+0338) translate one way into Unicode
(`symbol-unicode-fallback.scm`). *Left*: a TeX font of symbols used as a text font itself (`Bbb*`,
`(tex fam ...)`, and the capitals of the math fonts Bbb and cal, which
the smart font draws with the text font) says nothing, and reads after its table, which a symbol
of the same font drawn elsewhere gives it (`Bbb*` ABC reads 𝔸𝔹ℂ when the
document has a `bbb-R`, else ABC). A family not found is drawn with the glyphs of
ecrm, which are Cork; Dingbats (rpzdr) has no encoding.
The Cyrillic fonts are T2A (not `larm.enc`, which has Є and є at the
codes of Ѕ and ѕ); in the MuPDF writer the sizes of a TeX font, which
share one program, join their encodings. A TeX font used as a text font itself (`Bbb*`, `tex bbm`)
has no encoding: embedded, the names of its glyphs (the letters typed);
drawn as Type 3, U+FFFD. The table of an
encoding (`tex_encoding_table`, `Plugins/Metafont/tex_unicode.cpp`) is
that of the same `.enc` files the typesetter draws with, the larger
variants of a symbol (after the lists of the metric) standing for it. A
TeX font embedded as Type 1 takes its map from the table of a math or
T2A encoding, a text font from the names of its glyphs; in a tagged PDF,
a glyph of no character in the
table, or drawn by its number (the variants of the OpenType math fonts,
#943), has the character the font maps to it, else that of its name
(uXXXX of hexadecimal digits only; uniXXXXYYYY of the ligatures ff, fi,
fl, ffi, ffl their presentation forms; the names of the AMS, stmary,
wasy... fonts which TeXmacs ships, from a table made from MuPDF's glyph
list, as the PDFHummus build has none; never aNN, a number, which says
nothing), else, for a variant (divides.v1),
the one the font maps to the glyph of the name before the dot; never one
of a private use area; only those of none (the pieces of the horizontal
braces of cmex, the bar of mapsto of cmsy) are U+FFFD (a code of a
TeX font, by PDFHummus, is turned into its glyph of FreeType first:
the encoding of the font numbers its glyphs; code 161 of a TeX font of no
character there is the glyph of code 0, `requires_hack_notdef`; of the map
FreeType makes
of the names of a Type 1 font, the entries of aNN names are left out; of
two characters of a glyph, the one of no compatibility block: 文, not
the Kangxi radical ⽂). A font drawn as Type 3 maps its codes
(`tex_encoding_char`) through the table of its encoding, Unicode as
themselves; a code of no character, and the glyphs of no encoding (the
virtual fonts of TeXmacs, `#virtual-`, `#enhance-`: the emulated symbols;
the pieces of lines and circles), to U+FFFD, also in an untagged PDF,
where a reader would otherwise read the code itself (`tex_encoding_map_char`;
a font of no encoding keeps its codes there); never to a control. The vendored
PDFHummus maps the glyph 0 of a simple font too (a symbol of stmary10 or
wasy10, which it took for .notdef), and never to 0. A TrueType CID font
gets `/CIDToGIDMap /Identity`.

**Size.** The structure is tens of thousands of small objects in a long
document: the MuPDF writer puts them in compressed object streams (PDF
1.5), and a tagged PDF is about a tenth larger than an untagged one
(`TEXMACS_PDF_OBJSTMS=0`: not, which convert-more uses to read the
objects). PDFHummus writes no object streams: its tagged PDFs are up to
twice as large.

**Fonts of the pictures.** A PDF picture (a plot) often names its fonts
(Times-Roman, Helvetica, Courier, Symbol, Arial) without embedding them,
which PDF/UA forbids. In a tagged PDF both writers embed a font which
TeXmacs ships instead (`src/Plugins/Freetype/pdf_font_subst.cpp`): the
TeX Gyre clone of a standard font, by its family and style (Termes,
Heros, Cursor, Pagella, Bonum, Schola, Adventor), STIX Two Math for
Symbol (the pieces of the large delimiters included, with their Unicode
characters rather than those of the private use area), with the glyph of
each code found by its name (the encoding of the font and its
differences), the widths of the glyphs, the descriptor and a ToUnicode.
A code of no glyph in the replacement is `.notdef` (reported), never the
glyph of the code in the encoding of the program. The fonts are found in
the resources of the picture, of its forms, of its tiling patterns and of
its Type 3 fonts. The widths are those of the replacement (PDF/UA wants
them to agree with the program): a picture spaced for a font of other
widths (Calibri) changes a little. The MuPDF writer does it in the
resources it grafts, each program subset to the codes which the picture
draws with the font (a processor of its content; MuPDF's subsetter fails
on some glyphs of the TeX Gyre fonts, so a program is embedded whole
when it does). PDFHummus makes a copy of the picture with the fonts
embedded (an incremental update, subset by its CFF writer) and includes
it; it leaves a font which is not an object of its own (a direct
dictionary, rare) as it is, with a warning. A font of pictograms
(ZapfDingbats, Wingdings) has no replacement and is reported.

**Tagged pictures.** A picture which is itself a tagged PDF has marked
content (its tags, its artifacts) and a structure of its own.

* Without an alternative text of the user's (*Alternative text...*), its
  structure is grafted in place of its Figure, which becomes a Div (a
  Figure has an alternative text, which hides its children from a screen
  reader): the elements of its first page, read by the writer (types
  through its role map; a Document is a Div, a heading a P, since its
  level would not follow those of the document; another type
  NonStruct), without those of no content there, are children of the Div
  (`pdf_tags_rep::graft`), their marked content referred to in the form
  of the picture (`/MCR` with `/Stm`), which gets `/StructParents`, a key
  of the parent tree after those of the pages and the annotations. The
  marked content of the picture stays, its artifacts too; marked content
  of no element is an artifact (`pdf_graft_marked_content`); the forms
  inside the picture lose theirs. Such a picture has a form for each use:
  an element is in one place of the tree (PDFHummus copies its file once
  for all the uses, which share its fonts). PDFHummus adds
  `/StructParents` to the form through `OnFormXObjectWrite`.
* A picture is grafted only when its Figure is the image itself (not a
  drawing which holds pictures among other things), when its structure
  has no marked content in its forms (`/Stm`), and when all that its page
  paints is in marked content (`pdf_content_fully_marked`); else it is a
  Figure, its tags taken out. The structure tree is read once per object,
  with a budget (a tree may share or loop); an MCID belongs to the first
  element which has it; an artifact in kept marked content, or which
  holds some, is taken out (the picture's own irregularities).
* With an alternative text of the user's, it is a Figure: its marked
  content is taken out of its content and of its forms and patterns, but
  the optional content (`BDC /OC`), and the `/StructParents` of its forms
  (`pdf_strip_marked_content`, in `pdf_tags.cpp`).

Whether a picture is grafted is decided on the content the graft gives
(`pdf_graft_marked_content`): all it paints tagged or an artifact, its
blocks balanced; an MCID is read from the properties of a BDC or from
the resource its name gives. PDFHummus does not graft when the pictures
are distilled again (Ghostscript), and never reads an encrypted picture
(its parser damages its memory, also untagged; `hummus_pdf_plain` reads
the key Encrypt of the trailers and of the cross-reference streams, the
names decoded): Ghostscript gives its size and an unencrypted copy, or
else the placeholder is included; a picture it cannot copy is the
placeholder too, its fonts embedded. A reference of a picture to an
object which it lacks is null (it made PDFHummus hang). The MuPDF writer
reads each PDF picture once for all its uses: one copy of its resources
and of its layers.

The lexer of the content skips the data of an inline image by its length,
and the streams of a page are one content. The fonts and the forms of a
picture are each read once (a picture may make cycles), and a font which
also draws in a pattern or a Type 3 glyph, or by an ExtGState, keeps all
its codes.

## Checking a document

The export warns of nothing that the document lacks for accessibility: a
tagged PDF is the default, and a warning at each export of a document
with pictures (the window of the error messages, "94 images have no
alternative text...") was a nuisance, reported on the forum. The notes
of the writers on the fonts of pictures (no font to embed, characters of
no glyph in the replacement, a font which is not an object of its own)
are debugging output (`debug_convert`, the debug flag `convert`); the
failures of the writers themselves (MuPDF could not write the structure,
a font could not be embedded) are warnings as before.

*Tools → Accessibility → Check for a tagged PDF* (`pdf-tag-show-check`,
`tm-print.scm`) says what is missing, in a dialog, and puts the cursor on
the first picture without an alternative text; *Next picture without
alternative text* (`pdf-tag-next-picture`) goes to the next one, then to
the first again.

**Exact by construction.** The check prints the document as *Export as
PDF* does (`wrapped-print-to-file`, which makes the slides of a
presentation in a copy), tagged whatever the preference, to a file of its
own which it removes (`pdf-tag-render`). The tagger notes each picture it
meets without an alternative text of the user's (`no_alt`, in `alt_of`:
once per picture, when it is drawn), and `print_doc` keeps their places in
the body it printed and the pictures themselves (`pdf-tag-printed?`,
`pdf-tag-printed-places`, `pdf-tag-printed-images`, and the included
file and the mark on the way to each, `pdf-tag-printed-files`,
`pdf-tag-printed-sources`; kept only while the check prints,
`TEXMACS_PDF_TAG_CHECK`, not for each export; reset when a print begins,
so that nothing of an earlier PDF is read, and by the check once it has
read them, `pdf-tag-printed-reset`). So the pictures
reported are those which the PDF describes by a caption or a file name,
whatever decides what is printed (folds, conditions, notes in the margin,
styles, macros), with no rules of its own. A picture which is itself a
tagged PDF is reported too: its structure describes it, but not as the
author would. It costs an export (half a second for a document of 3000
pictures, as for a presentation of 100 slides of 10 pictures, on a recent
Mac); the buffer is left as it was (the expanded body is swapped back,
the copy of a presentation closed, also when making the slides fails). A
print which fails is reported with its error (its key and message), not
as a result, and so does *Next picture* after it, which checks again.
During the check the message "Done printing" and the check of the PDF by Ghostscript
(*texmacs->pdf:check*) are left out (`TEXMACS_PDF_TAG_CHECK`).

`(pdf-tag-check)` gives an association list, for scripts and the tests:

* `tagged`: whether a tagged PDF could be made (a native PDF writer).
* `drawn`: how many pictures the PDF describes by a caption or a file name.
* `error`: the error which stopped the print, else `#f`.
* `pictures`: the places of those in the body, in their order, each once.
  A place of the printed body is the same in the buffer (the printed body
  differs from it only by the expanded includes), the picture there being
  the same image. A presentation is printed from a copy whose slides are
  made: before they are, the check puts each picture of the copy, whose
  body is still that of the document, in `<with|pdf-tag-source|i|...>`
  (`pdf-tag-mark-copy`, through the optional argument of
  `wrapped-print-to-file`), which the slides keep: a picture printed, and
  each of its copies in the slides which a fold makes, is the picture i of
  the document. The mark changes nothing of the pages (a `with` of a
  variable which nothing reads), and the tagger passes over it (no
  element, as for the `include*` of an included document), so that the
  structure of the check's PDF is that of the export. A picture of an
  included document has no mark: it is counted in `included`.
* `included`: the `(file . n)` of those drawn from included files, the
  file being the innermost included one which holds the picture (the
  `include*` on the way in the printed body); their place is in that
  file, where the check finds them.
* `elsewhere`: how many have no place of their own (drawn by a macro).
* `title`: whether the document has a title of its own (`get-metadata`
  gives the name of the file otherwise, which becomes the title of the
  PDF).
* `language`: the language of the document when `language_to_locale`
  does not know it (the PDF then says `en-US`), else `#f`.

*Next picture* steps through the pictures of the last check of the buffer,
kept as trees, which follow the edits: those still without an alternative
text (an `image-alt` around them). It checks again for another buffer,
after a check which failed, when one of them is no longer in the buffer
(deleted, moved, replaced by an undo; the new check keeps the trees which
are), and when none is left and the images of the buffer changed since
the last check (their places and whether they have an alternative text,
`pdf-tag-signature`, a walk of the body: a picture added), so that
pressing it again when nothing is left does not print the document
again. The next one is the one after the picture in focus
(the one it went to: the editor moves a cursor put before an image in a
line to the end of the text before it, and one put in a specific out of
it), else the first one at or after the cursor. The image in focus is
also the one which *Focus → Alternative text...* sets when the cursor is
not in an image (`current-image`, `embedded-edit.scm`).

A drawing (`graphics`) is a Figure of Alt "Image": it is not reported,
and *Alternative text...* cannot give it one (the Focus menu has it for
images only). The tables have no header rows to check (TeXmacs has no
markup for them, see *Left*), and what only the writer finds (the fonts
of the pictures) is for veraPDF. `convert-more` checks, on documents of
folded, hidden, conditional and specific parts, notes in the margin,
macro definitions, nested includes, a presentation with a fold and one
with the same pictures on several slides, with and without an
alternative text, that the
pictures reported are those which the tagged export describes as "Image
f.png", that the buffer is not modified, the steps through pictures in
lines of text with the editor typesetting between them, the included
documents of a presentation, the alternative
text set from the focus, a picture added after all were described, the
copy of a presentation closed when making its slides fails, and that a
tagged export adds no message to the window of the errors.

## Checking it

`verapdf -f ua1 file.pdf` (Homebrew: `brew install verapdf`). On
2026-11-22 the 18 samples of `tests/documents/samples`, a paper of 21
pages, 14 documents drawn at random from the corpus
(`~/t/lab/test-documents`), a document with pictures of other programs
and one with alternative texts were compliant, from both writers. `convert-more` checks the
structure of a small document (`test-tagged-pdf-export`).

`tests/documents/tagged.sh [sample...]` does it for the samples. A dump of the
structure tree (`mutool run tests/documents/pdf-structure.js file.pdf`) is the
quickest way to see what a document gives; the PDF/UA rules are explained
in the Matterhorn Protocol.

## Left

* **Included PDF pictures**: a picture which is not tagged is a Figure
  as a whole. Of a tagged picture, only the structure of its first page,
  without its attributes (the headers of its tables) and with its
  headings as paragraphs, is grafted. A font of pictograms in a picture,
  a Type 3 font of no ToUnicode, and with PDFHummus a font which is a
  direct dictionary, are not compliant.
* **Table headers** (TH, with a Scope): TeXmacs has no markup for them.
* **The OpenType math variants** (#943): U+FFFD in the text until the
  fonts record their characters.
* **The call of a footnote** has the place of the footnote, as the number
  in front of the note, so it is in the Note rather than in its paragraph.
* **Marked content and the graphics state**: a block may open inside a
  `q` (a clipping) and close after its `Q`; veraPDF and MuPDF accept it,
  ISO 32000-1 does not forbid it, but they do not nest.
* **Headings which other macros write** (those not in `pdf-tag-roles`).
* **Languages** which `language_to_locale` does not know are `en-US`.
* **A missing glyph** (`.notdef`) drawn by the typesetter (STIX size
  fonts in a thesis of the corpus) is forbidden by PDF/UA (7.21.8).
* **PDF/UA-2** (PDF 2.0): MathML as associated files of the formulas,
  the namespaces of PDF 2.0.
