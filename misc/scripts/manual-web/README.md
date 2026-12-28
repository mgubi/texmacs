# Building the TeXmacs manuals as a web site

`build-manual-web.py` converts the complete manual sources in
`src/TeXmacs/doc` (`main/`, `devel/`, `about/`, all translations) into a
static HTML site, using the HTML exporter of a locally built TeXmacs.

## Quick start

```sh
# 1. Build TeXmacs (s7 is the default and needs no external Scheme library)
cd src
./configure --with-scheme=s7
make -j12
cd ..

# 2. Generate the site
misc/scripts/build-manual-web.py

# 3. Open build/manual-web/index.html
```

Useful options:

| Option | Meaning |
| --- | --- |
| `--langs en,zh` | only convert some translations (default: all) |
| `--math mathjax\|images\|html\|mathml` | formula rendering (default: MathJax) |
| `--out DIR` | output directory (default: `build/manual-web`) |
| `--jobs N` | number of parallel TeXmacs workers (default: 4) |
| `--chunk N` | files per TeXmacs process (default: 50) |
| `--texmacs PATH` | explicit TeXmacs executable |
| `--share PATH` | explicit data directory (the one containing `progs/`) |
| `--keep-work` | keep staged sources and worker homes for debugging |
| `--postprocess-only` | regenerate assets/navigation/index in an existing output tree |

The script looks for the binary produced by the autotools build
(`src/src/Objects/texmacs.bin`, `src/TeXmacs/bin/texmacs.bin`) and for CMake
builds under `build/`; pass `--texmacs`/`--share` to override.  For a serial
build use `--jobs 1` (batches of `--chunk` files are then converted one after
the other).

## Output layout

```
build/manual-web/
  index.html                  landing page, manual entries, full page index
  assets/                     local tmdoc.css, manual-web.css, js, logos
  main/...                    one page per source file
  devel/...
  about/...
  main/....en-1.png           images generated for drawings and formulas
```

Links between pages are relative, so the directory can be served from any
web server and from `file://` URLs.

## How it works

* Every `*.tm` file is exported with the regular `texmacs->html` converter
  (the same code path as *File -> Export -> Html*).  Files are converted in
  batches inside a few TeXmacs processes, which amortizes TeXmacs start-up
  time (about 1 second per process with s7).
* Each worker uses a private `TEXMACS_HOME_PATH`: TeXmacs deletes its style
  and font caches when it sees a second process sharing the same home.
* `native pdf` is turned off during the export.  In batch mode the native PDF
  renderer cannot be used; embedded snippets are therefore rasterized through
  Ghostscript/ImageMagick.
* After the export, the script redirects `texmacs.org` style sheets, scripts
  and logos to the local `assets/` directory, inserts a navigation bar with a
  language switcher, converts the exporter's `<class>` elements to `<span>`,
  and generates `index.html`.
* Absolute `file://` references produced by the exporter (links to pages, and
  icons below `$TEXMACS_PATH`) are rewritten to relative URLs; external local
  images are copied into `assets/media/`.  `--postprocess-only` can be used to
  apply these fixes to an existing output tree without re-converting.
* Formulas whose LaTeX form contains `\includegraphics` (TeXmacs markup such
  as `<tree|...>` inside a formula) are rendered as images instead, because
  MathJax cannot typeset `\includegraphics`.

## Related changes in the TeXmacs sources

* `TeXmacs/progs/doc/tmweb.scm`: new `tmweb-convert-file-list` entry point
  which converts an explicit list of files and keeps going when one document
  fails.
* `TeXmacs/progs/convert/html/tmhtml.scm`: MathJax fallback for formulas whose
  LaTeX form contains `\includegraphics`, and copying of images referenced by
  an absolute path (instead of emitting `file://` URLs).

## Notes and limitations

* MathJax is loaded from `cdn.jsdelivr.net` (the URL can be replaced in
  `tmhtml.scm` or by post-processing the pages).  Pages without formulas do
  not need network access; everything else (CSS, logos, drawings) is local.
* `--math mathml` produces `.xhtml` files with native MathML.  These are best
  served as `text/html`; the MathML entities used by the exporter are not
  defined in plain XML.
* A few links in the manual point to plugin documentation outside
  `TeXmacs/doc` (for instance `plugins/*/doc`).  They are reported as missing
  references at the end of a build unless the plugins are converted too.
* The manual uses some invalid nesting produced by the exporter (a `<p>`
  around `<dt>`/`<dd>`, headings inside paragraphs).  Browsers recover from
  this and `manual-web.css` hides the empty paragraphs it creates.
