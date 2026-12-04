###############################################################################
# MODULE     : Makefile (WebAssembly)
# DESCRIPTION: Build of TeXmacs for the browser, with Emscripten
# COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
###############################################################################
# This software falls under the GNU general public license version 3 or later.
# It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
# in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
###############################################################################
#
# From the top of the source tree:
#
#   . misc/wasm/emenv.sh build-wasm
#   make -C build-wasm -f ../misc/wasm/Makefile -j8
#
# The build directory holds the objects and the output; MuPDF is expected in
# it, built with its own "make OS=wasm build=release libs" (see
# docs/wasm/README.md). The sources are those of misc/wasm/sources.txt (see
# list-sources.sh), the configuration misc/wasm/config.h.

SCHEME   ?= s7
TM       := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))/../..)
S        := $(TM)/src
W        := $(TM)/misc/wasm
# the screenshots of the features of TeXmacs Upsilon (features.html, and
# src/docs/upsilon-screenshots.md on GitHub)
SHOTS    := $(TM)/misc/upsilon/screenshots
SCREENSHOTS  = $(patsubst $(SHOTS)/%,$(OUT)/web/screenshots/%,$(wildcard $(SHOTS)/*.webp))
MUPDF    ?= $(CURDIR)/mupdf-1.28.5-source
# the slim build of MuPDF (misc/wasm/build-mupdf.sh): no fonts of its own
# but the standard 14, no document formats but PDF, SVG and the images
MUPDF_LIB ?= $(MUPDF)/build/wasm/slim
OBJ      := obj
OUT      := out
ifeq ($(SCHEME),femtolisp)
OBJ      := obj-femtolisp
OUT      := out-femtolisp
endif
ifeq ($(SCHEME),guile_cpp)
OBJ      := obj-guile_cpp
OUT      := out-guile_cpp
endif
ifeq ($(SCHEME),chez)
OBJ      := obj-chez
OUT      := out-chez
endif

SOURCES  := $(shell cat $(W)/sources.txt)
# the Scheme interpreter: S7 (the default) or femtolisp (SCHEME=femtolisp,
# src/Scheme/Femtolisp, docs/femtolisp), whose objects go to obj-femtolisp
ifeq ($(SCHEME),femtolisp)
SOURCES  := $(filter-out Scheme/S7/%,$(SOURCES)) \
  Scheme/Femtolisp/fl_core.c Scheme/Femtolisp/fl_llt.c \
  Scheme/Femtolisp/femtolisp_tm.cpp
endif
# guile_cpp (SCHEME=guile_cpp: Guile 1.8 in C++, src/Scheme/guile_cpp and
# src/docs/guile_cpp.md), its objects in obj-guile_cpp; its collector sees
# the Scheme values of C++, which the compiler keeps on the stack of
# Emscripten there (see "WebAssembly" in the README of
# src/Scheme/guile_cpp/guile_cpp)
GCPP     := Scheme/guile_cpp/guile_cpp
ifeq ($(SCHEME),guile_cpp)
SOURCES  := $(filter-out Scheme/S7/%,$(SOURCES)) \
  $(patsubst $(S)/%,%,$(wildcard $(S)/$(GCPP)/src/*.cpp)) \
  Scheme/guile_cpp/guile_cpp_tm.cpp
endif
# Chez Scheme (SCHEME=chez, src/docs/chez, docs/chez/08-browser.md) with its
# native WebAssembly backend (machine type wasm32): CHEZ is a checkout of
# the branch wasm-backend of the fork of Chez, whose boot files were made
# with "make bootquick XM=wasm32" (boot/wasm32: scheme.h, equates.h,
# petite.boot, scheme.boot); its C kernel is compiled here, into
# $(OBJ)/chez, with its JavaScript (c/wasm.c, wasm/glue/library_chez_js.js)
CHEZ     ?= $(CURDIR)/ChezScheme
CHEZ_BOOT := $(CHEZ)/boot/wasm32
CHEZ_KERNEL := statics segment alloc symbol intern expeditor gcwrapper \
  gc-011 gc-par gc-ocd gc-oce number schsig io new-io print fasl vfasl stats \
  foreign prim prim5 flushcache schlib thread scheme compress-io random ffi \
  self-exe wasm
CHEZ_LZ4 := lz4 lz4frame lz4hc xxhash
# (the gzip files of the zlib of MuPDF, which libmupdf-third leaves out)
CHEZ_GZ  := gzlib gzread gzwrite gzclose
CHEZ_OBJECTS := $(patsubst %,$(OBJ)/chez/%.o,$(CHEZ_KERNEL)) \
  $(patsubst %,$(OBJ)/chez/lz4-%.o,$(CHEZ_LZ4)) \
  $(patsubst %,$(OBJ)/chez/zlib-%.o,$(CHEZ_GZ))
ifeq ($(SCHEME),chez)
SOURCES  := $(filter-out Scheme/S7/%,$(SOURCES)) \
  Scheme/Chez/chez_tm.cpp Scheme/Chez/glue_chez.cpp
endif
# node, as the shell finds it: make looks the command up itself, and takes
# the first "node" on the PATH even when it is a directory, as the one of
# emsdk, which the CI puts on the PATH ("node: Permission denied")
NODE     ?= $(shell command -v node)
OBJECTS  := $(patsubst %,$(OBJ)/%.o,$(basename $(SOURCES)))
# the spell checker, Hunspell, in the program (src/Plugins/Ispell/
# ispell_hunspell.cpp), from the sources fetched by get-hunspell.sh
HUNSPELL := hunspell-1.7.2
HUNSPELL_SRC := affentry affixmgr csutil filemgr hashmgr hunspell hunzip \
  phonet replist suggestmgr
HUNSPELL_OBJECTS := $(patsubst %,$(OBJ)/hunspell/%.o,$(HUNSPELL_SRC))
OBJECTS  += $(HUNSPELL_OBJECTS)

INCLUDE_DIRS := System System/Boot System/Classes System/Files System/Link \
  System/Misc System/Language Kernel/Abstractions Kernel/Containers \
  Kernel/Types Data/Convert Data/Drd Data/History Data/Observers \
  Data/Document Data/String Data/Tmfs Data/Tree Data/Parser Scheme \
  Graphics/Bitmap_fonts Graphics/Fonts Graphics/Gui Graphics/Mathematics \
  Graphics/Renderer Graphics/Handwriting Graphics/Types Graphics/Pictures \
  Graphics/Spacial Graphics/Colors Plugins Plugins/Unix \
  Style/Memorizer Style/Environment Style/Evaluate \
  Typeset Typeset/Bridge Typeset/Concat Typeset/Page \
  Edit Edit/Editor Edit/Interface Edit/Modify \
  Texmacs Texmacs/Data Plugins/Pdf/LibAesgm Plugins/Gnutls

# the model of exceptions and of setjmp/longjmp must be that of MuPDF
EH       := -fwasm-exceptions -sSUPPORT_LONGJMP=wasm
CPPFLAGS := -I$(W) -include $(W)/config.h $(patsubst %,-I$(S)/%,$(INCLUDE_DIRS)) \
  -I$(TM)/TeXmacs/include -I$(MUPDF)/include \
  -I$(MUPDF)/thirdparty/freetype/include -sUSE_SDL=3 \
  -I$(CURDIR)/$(HUNSPELL)/src -DHUNSPELL_STATIC
OPT      ?= -O2
CFLAGS   := $(OPT) $(EH) -w
CXXFLAGS := $(OPT) $(EH) -w -std=c++17
ifeq ($(SCHEME),femtolisp)
CPPFLAGS += -DUSE_FEMTOLISP
endif
ifeq ($(SCHEME),guile_cpp)
CPPFLAGS += -DUSE_GUILE_CPP
endif
ifeq ($(SCHEME),chez)
CPPFLAGS += -DUSE_CHEZ -I$(CHEZ_BOOT)
endif

# the GPU renderer of the Vue port (src/Plugins/Vue/vue_gpu.cpp), which the
# page uses unless ?gpu=0 or the browser has no WebGL2: ThorVG, by default
# the one of the build directory (build-wasm/thorvg/wasm), which is built
# when it is not there (misc/thorvg/build-thorvg.sh, which fetches ThorVG:
# git, and python3 for meson); THORVG=<dir> one installed elsewhere by
# build-thorvg.sh (<prefix>/wasm); THORVG=none a build with MuPDF only
THORVG   ?= $(CURDIR)/thorvg/wasm
ifeq ($(THORVG),none)
override THORVG :=
endif
THORVG_LIB :=
ifneq ($(THORVG),)
# (and its WebGPU engine: Dawn's webgpu.h for Emscripten, the port
# emdawnwebgpu, with which the page draws by WebGPU, gpu_backend_wg.cpp)
CPPFLAGS += -DUSE_THORVG -I$(THORVG)/include/thorvg-1 --use-port=emdawnwebgpu
THORVG_LIB := $(THORVG)/lib/libthorvg-1.a
endif

# the headers each object includes (obj/....d): a change of a header, of
# config.h (-include) or of those of MuPDF compiles again the objects which
# include it, else an object built against the old layout of a class gives
# "indirect call signature mismatch" at startup
DEPFLAGS := -MMD -MP

LDFLAGS  := $(OPT) $(EH) -sUSE_SDL=3 -sALLOW_MEMORY_GROWTH=1 \
  -sINITIAL_MEMORY=268435456 -sSTACK_SIZE=16777216 \
  -sEXIT_RUNTIME=0 -sFORCE_FILESYSTEM=1
LIBS     := $(MUPDF_LIB)/libmupdf.a $(MUPDF_LIB)/libmupdf-third.a -lm
ifneq ($(THORVG),)
LIBS     += $(THORVG)/lib/libthorvg-1.a
LDFLAGS  += -sMAX_WEBGL_VERSION=2 -sMIN_WEBGL_VERSION=2 --use-port=emdawnwebgpu
endif
# a new MuPDF (build-mupdf.sh, its patches) links the program again
LIBDEPS  := $(MUPDF_LIB)/libmupdf.a $(MUPDF_LIB)/libmupdf-third.a $(THORVG_LIB)
# Chez: its kernel, the JavaScript it needs (its EM_JS functions instantiate
# the modules of the compiled Scheme code in the table of functions, which
# grows), the zlib of MuPDF (libmupdf-third)
ifeq ($(SCHEME),chez)
OBJECTS  += $(CHEZ_OBJECTS)
LDFLAGS  += -sALLOW_TABLE_GROWTH=1 --js-library $(CHEZ)/wasm/glue/library_chez_js.js
LIBDEPS  += $(CHEZ)/wasm/glue/library_chez_js.js
endif

all: $(OUT)/texmacs.js

# the page: the files of TeXmacs/ go in packages (misc/wasm/package.py),
# loaded by the page (packages.js): the boot package before TeXmacs starts,
# the others in the background; brotli copies are written for the servers
# which serve them (misc/wasm/serve.mjs does)
# the icon of the page (the tab of the browser, its bookmarks, the home
# screen of a phone): the logo of TeXmacs Vue (misc/icons/vue-logo),
# declared in shell.html
WEB_ICONS := $(foreach n,16 32 48 64 128 192,$(OUT)/web/texmacs-vue-$(n).png) $(OUT)/web/favicon.ico

web: $(OUT)/web/texmacs.html $(OUT)/web/texmacs-files.json $(WEB_ICONS) $(OUT)/web/index.html $(OUT)/web/downloads.html $(OUT)/web/features.html $(SCREENSHOTS) $(OUT)/web/changes.html $(OUT)/web/changes.md $(OUT)/web/thanks.html $(OUT)/web/thanks.md $(OUT)/web/fixes.html $(OUT)/web/texmacs-64.png licenses tikzjax asymptote python r artwork

# the artwork of the styles (tmfs://artwork/..., progs/utils/misc/artwork.scm:
# the shadows, frames and textures of the themes), as files of the site:
# out/web/artwork/, copied from https://www.texmacs.org/artwork, which does
# not let a page read them (CORS, #322). The pictures are those which the
# packages of TeXmacs use (about 10 MB: the shadows, frames, blackboard,
# paper and wood of the themes); the others, offered by the pattern selector
# only, are shown as their thumbnails (TeXmacs/misc/.../thumbnail-<name>).
# ARTWORK_SET=all copies all those whose thumbnails TeXmacs ships (75 MB).
# A picture is fetched into a .part file, renamed once complete: one which
# cannot be fetched (no network, a time limit) is left out and tried again
# at the next build, and the page shows its thumbnail meanwhile
ARTWORK_USED := $(shell cd $(TM)/TeXmacs/packages && grep -rhoE 'tmfs://artwork/[A-Za-z0-9_./-]+[.](png|jpg)' . 2>/dev/null | sed 's|tmfs://artwork/||' | sort -u)
ARTWORK_THUMBS := $(shell cd $(TM)/TeXmacs/misc && find pictures textures -name 'thumbnail-*' 2>/dev/null)
ARTWORK_ALL := $(foreach t,$(ARTWORK_THUMBS),$(dir $(t))$(patsubst thumbnail-%,%,$(notdir $(t))))
ARTWORK := $(if $(filter all,$(ARTWORK_SET)),$(ARTWORK_ALL),$(ARTWORK_USED))

artwork:
	@for f in $(ARTWORK); do \
	  d=$(OUT)/web/artwork/$$f; [ -s $$d ] && continue; mkdir -p $$(dirname $$d); \
	  if curl -fsSL --connect-timeout 20 --max-time 300 --retry 2 \
	       -o $$d.part https://www.texmacs.org/artwork/$$f; \
	  then mv $$d.part $$d; \
	  else rm -f $$d.part; echo "artwork: $$f not fetched"; fi; \
	done

# the licenses of the components (TeXmacs/misc/licenses, also in the
# packages of the page), as files of the site: out/web/licenses/
licenses: $(OUT)/web/licenses/README.md

$(OUT)/web/licenses/README.md: $(wildcard $(TM)/TeXmacs/misc/licenses/*) $(TM)/LICENSE
	@mkdir -p $(OUT)/web/licenses
	cp $(TM)/TeXmacs/misc/licenses/* $(OUT)/web/licenses/
	cp $(TM)/LICENSE $(OUT)/web/licenses/GPL-3.0.txt

# the TeX of the TikZ plugin (plugins/tikz, src/docs/wasm/tikzjax.md):
# TikZJax, fetched by get-tikzjax.sh, without its fonts and the part of its
# pages, and the worker of the plugin, in out/web/tikzjax/
TIKZJAX := tikzjax-1.6.0
tikzjax: $(OUT)/web/tikzjax/tm-tikz.js $(OUT)/web/tikzjax/tables.js

# the tables of the worker: the codes of dvi2html, the encodings of TeXmacs
$(OUT)/web/tikzjax/tables.js: $(W)/tikzjax-tables.mjs $(TIKZJAX)/dist/run-tex.js $(wildcard $(TM)/TeXmacs/fonts/enc/*.enc)
	@mkdir -p $(OUT)/web/tikzjax
	$(NODE) $(W)/tikzjax-tables.mjs $(TIKZJAX)/dist/run-tex.js $(TM)/TeXmacs/fonts/enc $@ $(TIKZJAX:tikzjax-%=%)

$(TIKZJAX)/dist/run-tex.js:
	sh $(W)/get-tikzjax.sh $(CURDIR)

$(OUT)/web/tikzjax/tm-tikz.js: $(TM)/plugins/tikz/web/tm-tikz.js $(TIKZJAX)/dist/run-tex.js $(wildcard $(W)/tikzjax-extra/*) $(W)/tikzjax-sources.md
	@mkdir -p $(OUT)/web/tikzjax
	cp $(TIKZJAX)/dist/run-tex.js $(TIKZJAX)/dist/tex.wasm.gz $(TIKZJAX)/dist/core.dump.gz $(TIKZJAX)/LICENSE $(OUT)/web/tikzjax/
	# where their sources are, and the licenses of the libraries added
	cp $(W)/tikzjax-sources.md $(OUT)/web/tikzjax/SOURCES.md
	cp $(W)/tikzjax-extra/README.md $(OUT)/web/tikzjax/EXTRA.md
	rm -rf $(OUT)/web/tikzjax/tex_files; cp -R $(TIKZJAX)/dist/tex_files $(OUT)/web/tikzjax/
	# the libraries of pgfplots which TikZJax lacks (misc/wasm/tikzjax-extra)
	for f in $(W)/tikzjax-extra/*.tex; do gzip -9 -n -c $$f > $(OUT)/web/tikzjax/tex_files/`basename $$f`.gz; done
	cp $(TM)/plugins/tikz/web/tm-tikz.js $@

# the program of the Asymptote plugin (plugins/asymptote, docs/wasm/asymptote.md):
# Asymptote-web, Asymptote in WebAssembly, fetched by get-asymptote.sh, and
# the worker of the plugin, in out/web/asymptote/; version.js tells the
# versions to the worker (the one of Asymptote is that of the package)
ASYMPTOTE := asymptote-web-0.3.3
ASYMPTOTE_VERSION := 3.15
ASY_FILES := asymptote.js asymptote.wasm asy.data asymptote-web.js utils.js
asymptote: $(OUT)/web/asymptote/asymptote.wasm $(OUT)/web/asymptote/tm-asy.mjs $(OUT)/web/asymptote/version.js

$(ASYMPTOTE)/dist/asymptote.wasm:
	sh $(W)/get-asymptote.sh $(CURDIR)

$(OUT)/web/asymptote/version.js: $(ASYMPTOTE)/dist/asymptote.wasm
	@mkdir -p $(OUT)/web/asymptote
	printf 'export const ASYMPTOTE_VERSION = "%s";\nexport const ASYMPTOTE_WEB_VERSION = "%s";\n' \
	  $(ASYMPTOTE_VERSION) $(ASYMPTOTE:asymptote-web-%=%) > $@

# Asymptote-web, with brotli copies of its large files for the servers
# and its licenses (the LGPL, with the GPL it adds to) and where its
# sources are (the npm package has neither)
$(OUT)/web/asymptote/asymptote.wasm: $(ASYMPTOTE)/dist/asymptote.wasm $(W)/asymptote-sources.md
	@mkdir -p $(OUT)/web/asymptote
	cd $(ASYMPTOTE)/dist && cp $(ASY_FILES) $(CURDIR)/$(OUT)/web/asymptote/
	cp $(TM)/TeXmacs/misc/licenses/LGPL-3.0.txt $(OUT)/web/asymptote/LICENSE
	cp $(TM)/LICENSE $(OUT)/web/asymptote/COPYING
	cp $(W)/asymptote-sources.md $(OUT)/web/asymptote/SOURCES.md
	-command -v brotli > /dev/null && cd $(OUT)/web/asymptote && \
	  for f in asymptote.wasm asy.data asymptote.js; do brotli -f -q 9 -k $$f; done
	touch $@

$(OUT)/web/asymptote/tm-asy.mjs: $(TM)/plugins/asymptote/web/tm-asy.mjs
	@mkdir -p $(OUT)/web/asymptote
	cp $< $@

# the worker of the Python plugin (plugins/python), in out/web/python/: it
# loads Python in WebAssembly (Pyodide) from the CDN of jsDelivr
python: $(OUT)/web/python/tm-python.mjs

$(OUT)/web/python/tm-python.mjs: $(TM)/plugins/python/web/tm-python.mjs
	@mkdir -p $(OUT)/web/python
	cp $< $@

# the worker of the R plugin (plugins/r), in out/web/r/: it loads R in
# WebAssembly (webR) from webr.r-wasm.org
r: $(OUT)/web/r/tm-r.mjs

$(OUT)/web/r/tm-r.mjs: $(TM)/plugins/r/web/tm-r.mjs
	@mkdir -p $(OUT)/web/r
	cp $< $@

$(OUT)/web/texmacs-vue-%.png: $(TM)/TeXmacs/misc/images/texmacs-vue-%.png
	@mkdir -p $(OUT)/web
	cp $< $@

$(OUT)/web/favicon.ico: $(TM)/TeXmacs/misc/images/texmacs-vue.ico
	@mkdir -p $(OUT)/web
	cp $< $@

# the main page of the site: TeXmacs Upsilon and its builds (the files of
# the pre-release upsilon-latest, listed from the API of GitHub); TeXmacs in
# the browser is texmacs.html. downloads.html, its old address, goes there
$(OUT)/web/index.html: $(W)/index.html
	@mkdir -p $(OUT)/web
	cp $< $@

$(OUT)/web/downloads.html: $(W)/downloads.html
	@mkdir -p $(OUT)/web
	cp $< $@

# the page of TeXmacs Fixes (the packages of wip_fixes, fixes-latest), with
# the icon of the stock TeXmacs
$(OUT)/web/fixes.html: $(W)/fixes.html
	@mkdir -p $(OUT)/web
	cp $< $@

$(OUT)/web/texmacs-64.png: $(TM)/TeXmacs/misc/images/texmacs-64.png
	@mkdir -p $(OUT)/web
	cp $< $@

# the page of screenshots of the features, and its pictures
$(OUT)/web/features.html: $(W)/features.html
	@mkdir -p $(OUT)/web
	cp $< $@

# the page of the changes, and the list it shows: written once, in
# Markdown, and shown by GitHub too
$(OUT)/web/changes.html: $(W)/changes.html
	@mkdir -p $(OUT)/web
	cp $< $@

$(OUT)/web/changes.md: $(TM)/docs/upsilon-changes.md
	@mkdir -p $(OUT)/web
	cp $< $@

# the page of thanks, the same page on the list of thanks, which the help
# of TeXmacs Upsilon shows too (About > Upsilon features > Thanks)
$(OUT)/web/thanks.html: $(W)/changes.html
	@mkdir -p $(OUT)/web
	sed -e 's/TeXmacs Upsilon changes/TeXmacs Upsilon thanks/' \
	    -e 's/The recent changes and revisions of TeXmacs Upsilon/The people who reported problems in TeXmacs Upsilon or sent code/' \
	    -e 's/the list of the changes/the list of thanks/' \
	    -e 's|href="thanks.html">Thanks<|href="changes.html">Recent changes<|' \
	    -e "s|^  var SOURCE = 'src/docs/upsilon-changes.md';|  var SOURCE = 'src/TeXmacs/doc/about/welcome/upsilon-thanks.md';|" \
	    -e "s|^  var LIST = 'changes.md';|  var LIST = 'thanks.md';|" $< > $@

$(OUT)/web/thanks.md: $(TM)/TeXmacs/doc/about/welcome/upsilon-thanks.md
	@mkdir -p $(OUT)/web
	cp $< $@

$(OUT)/web/screenshots/%.webp: $(SHOTS)/%.webp
	@mkdir -p $(OUT)/web/screenshots
	cp $< $@

$(OUT)/web/texmacs.html: $(OBJECTS) $(LIBDEPS) $(W)/progress.js $(W)/packages.js $(W)/web-pre.js $(W)/files.js $(W)/frame.js $(W)/clipboard.js $(W)/print.js $(W)/workers.js $(W)/javascript.js $(W)/ime.js $(W)/wallet.js $(W)/shell.html
	@mkdir -p $(OUT)/web
	em++ $(LDFLAGS) -lidbfs.js --pre-js $(W)/progress.js --pre-js $(W)/packages.js --pre-js $(W)/web-pre.js \
	  --pre-js $(W)/files.js --pre-js $(W)/frame.js --pre-js $(W)/clipboard.js --pre-js $(W)/print.js --pre-js $(W)/workers.js --pre-js $(W)/javascript.js --pre-js $(W)/ime.js --pre-js $(W)/wallet.js --shell-file $(W)/shell.html \
	  $(OBJECTS) $(LIBS) -o $@
	perl -pi -e "s/\@TM_WASM_SIZE\@/$$(wc -c < $(OUT)/web/texmacs.wasm | tr -d ' ')/" $@
	perl -pi -e "s/\@TM_VERSION\@/$$(sed -n 's/^#define TEXMACS_VERSION \"\(.*\)\"/\1/p' $(W)/tm_configure.hpp)/" $@
	-command -v brotli > /dev/null && brotli -f -q 9 -k $(OUT)/web/texmacs.wasm $(OUT)/web/texmacs.js
	gzip -9 -n -k -f $(OUT)/web/texmacs.wasm

# with femtolisp, the cache of its compiled files, shipped in the page as
# /texmacs/cache/femtolisp (boot-femtolisp.scm reads it when the home has
# none): made by the program for node, which loads what TeXmacs loads at
# its start and when the menus are opened (femtolisp-cache.scm), at every
# build (a few seconds), so that it fits the Scheme code of the page
ifeq ($(SCHEME),femtolisp)
FL_CACHE      := $(CURDIR)/femtolisp-cache
PACKAGE_EXTRA := $(FL_CACHE):cache/femtolisp
PACKAGE_DEPS  := femtolisp-cache
endif

# with guile_cpp, the Scheme library of Guile 1.8 (ice-9, oop, srfi), in
# the boot package as /texmacs/boot/guile_cpp, where guile_cpp_tm.cpp looks
# for it; the node build reads it in TeXmacs/boot/guile_cpp of the source
# tree, where make copies it as on the desktop (GUILE_CPP_DATA of
# Makefile.in)
GCPP_DATA := $(S)/$(GCPP)/share/guile/1.8
ifeq ($(SCHEME),guile_cpp)
PACKAGE_EXTRA := $(GCPP_DATA):boot/guile_cpp
NODE_DEPS     := guile-cpp-data
endif

# with Chez, the Scheme code is compiled ahead of time, as on the desktop
# (docs/chez/01-build.md), by the program for node itself, into the boot
# directory of the build, $(OUT)/boot, not TeXmacs/boot, where a native
# build of the same tree keeps its own (the program for node reads it,
# node-chez-pre.js): the heap images of Chez, the modules of TeXmacs/progs
# compiled to wasm32 (-compile-modules: those which changed), then the boot
# image texmacs.boot, by the command line Scheme of the wasm32 kernel of
# CHEZ (its wasm/build-kernel.sh), which make-boot.scm needs
ifeq ($(SCHEME),chez)
NODE_DEPS     := chez-modules
NODE_PRE      := --pre-js $(W)/node-chez-pre.js
NODE_PRE_DEPS := $(W)/node-chez-pre.js
endif
CHEZ_HOME := $(CURDIR)/chez-compile-home
CHEZ_BOOT_OUT := $(CURDIR)/$(OUT)/boot
CHEZ_SCHEME ?= $(CHEZ)/bin/wasm32/scheme

chez-modules: $(OUT)/node/texmacs.js $(TM)/TeXmacs/SVNREV plugins-sync
	@mkdir -p $(CHEZ_BOOT_OUT) $(CHEZ_HOME)
	cp $(CHEZ_BOOT)/petite.boot $(CHEZ_BOOT)/scheme.boot $(CHEZ_BOOT_OUT)/
	cd $(TM) && HOME=$(CHEZ_HOME) TEXMACS_HOME_PATH=$(CHEZ_HOME) \
	  TEXMACS_PATH=$(TM)/TeXmacs TEXMACS_BOOT_PATH=$(CHEZ_BOOT_OUT) \
	  $(NODE) $(CURDIR)/$(OUT)/node/texmacs.js -headless -compile-modules \
	  > $(CHEZ_HOME)/compile.log 2>&1 || { tail -30 $(CHEZ_HOME)/compile.log; exit 1; }
	@grep -A3 'Built target' $(CHEZ_HOME)/compile.log || true
	cd $(TM) && TEXMACS_BOOT_PATH=$(CHEZ_BOOT_OUT) $(CHEZ_SCHEME) \
	  --script src/Scheme/Chez/make-boot.scm $(CHEZ_BOOT_OUT)/ $(CHEZ_BOOT_OUT)/texmacs.boot

guile-cpp-data: FORCE
	@mkdir -p $(TM)/TeXmacs/boot/guile_cpp
	@for d in ice-9 oop srfi; do \
	  rm -rf $(TM)/TeXmacs/boot/guile_cpp/$$d; \
	  cp -R $(GCPP_DATA)/$$d $(TM)/TeXmacs/boot/guile_cpp/ || exit 1; \
	done

femtolisp-cache: $(OUT)/node/texmacs.js $(TM)/TeXmacs/SVNREV plugins-sync
	rm -rf $(FL_CACHE) $(FL_CACHE)-home
	mkdir -p $(FL_CACHE) $(FL_CACHE)-home
	HOME=$(FL_CACHE)-home TEXMACS_PATH=$(TM)/TeXmacs TEXMACS_HOME_PATH=$(FL_CACHE)-home \
	  $(NODE) $(OUT)/node/texmacs.js -headless \
	  -x '(begin (load "$(W)/femtolisp-cache.scm") (exit 0))' -q > $(FL_CACHE)-home/log 2>&1
	cp $(FL_CACHE)-home/system/cache/femtolisp/TM%* $(FL_CACHE)/
	@echo "femtolisp cache: $$(ls $(FL_CACHE) | wc -l | tr -d ' ') files, $$(du -sh $(FL_CACHE) | cut -f1)"

# made at every build (package.py only writes the packages which changed)
# the help page of the browser version includes the facts of the build
# (misc/wasm/build-info.py: the commit, the versions, the sizes), written
# once the program and the files are there, then packaged again
BUILD_INFO := $(TM)/TeXmacs/doc/about/welcome/texmacs-vue-build.en.tm
$(OUT)/web/texmacs-files.json: FORCE plugins-sync $(OUT)/web/texmacs.html tikzjax asymptote $(PACKAGE_DEPS)
	@mkdir -p $(OUT)/web
	python3 $(W)/package.py $(TM)/TeXmacs $(OUT)/web $(W)/boot-files.txt $(PACKAGE_EXTRA)
	$(BROTLI_PACKS)
	python3 $(W)/build-info.py $(TM) $(CURDIR) $(MUPDF) "$(THORVG)" $(BUILD_INFO)
	python3 $(W)/package.py $(TM)/TeXmacs $(OUT)/web $(W)/boot-files.txt $(PACKAGE_EXTRA)
	$(BROTLI_PACKS)

BROTLI_PACKS = -command -v brotli > /dev/null && for f in $(OUT)/web/tm-*.pack $(OUT)/web/tm-font-*; do \
	  case $$f in *.br) continue;; esac; \
	  [ -f $$f.br ] || brotli -q 9 -k $$f; done; \
	  brotli -f -q 9 -k $(OUT)/web/texmacs-files.json

FORCE:

# a variant for node, which sees the host file system as it is (NODERAWFS)
# and takes its environment: to test the build headless, see
# docs/wasm/README.md
node: $(OUT)/node/texmacs.js $(TM)/TeXmacs/SVNREV plugins-sync $(NODE_DEPS)

# the version TeXmacs checks its files against (test_texmacs_path): made by
# configure, which a checkout of the sources (the CI) has not run; the node
# build reads the files of the source tree. That of a build with configure
# is left as it is
$(TM)/TeXmacs/SVNREV:
	sed -n 's/^#define ALTERNATIVE_VERSION "\(.*\)"/\1/p' $(W)/config.h > $@

# the plugins, which the build with configure copies from plugins/ (make at
# the top): a checkout of the sources has none in TeXmacs/ (and a lazy
# format of a plugin, looked for at the first conversion, then stopped it).
# Copied again at each build, so that a change of a plugin is packaged (only
# the files which changed, with their dates, by rsync)
plugins-sync: FORCE
	@mkdir -p $(TM)/TeXmacs/plugins
	@if command -v rsync > /dev/null; then \
	  rsync -a $(TM)/plugins/ $(TM)/TeXmacs/plugins/; \
	else cp -Rp $(TM)/plugins/. $(TM)/TeXmacs/plugins/; fi

$(OUT)/node/texmacs.js: $(OBJECTS) $(LIBDEPS) $(W)/node-pre.js $(NODE_PRE_DEPS)
	@mkdir -p $(OUT)/node
	em++ $(LDFLAGS) -sNODERAWFS=1 -sENVIRONMENT=node --pre-js $(W)/node-pre.js $(NODE_PRE) \
	  $(OBJECTS) $(LIBS) -o $@

$(OUT)/texmacs.js: $(OBJECTS)
	@mkdir -p $(OUT)
	em++ $(LDFLAGS) $(OBJECTS) $(LIBS) -o $@

$(OBJ)/Plugins/Vue/%.o: $(S)/Plugins/Vue/%.cpp
	@mkdir -p $(dir $@)
	em++ $(CPPFLAGS) $(DEPFLAGS) $(CXXFLAGS) -std=c++20 -c $< -o $@

$(HUNSPELL)/src/hunspell/hunspell.hxx:
	sh $(W)/get-hunspell.sh $(CURDIR)

# (the sources come with the header)
$(HUNSPELL)/src/hunspell/%.cxx: $(HUNSPELL)/src/hunspell/hunspell.hxx ;

$(HUNSPELL_OBJECTS): $(OBJ)/hunspell/%.o: $(HUNSPELL)/src/hunspell/%.cxx
	@mkdir -p $(dir $@)
	em++ $(CXXFLAGS) -DHUNSPELL_STATIC -c $< -o $@

$(OBJ)/Plugins/Ispell/ispell_hunspell.o: $(HUNSPELL)/src/hunspell/hunspell.hxx

# the kernel of Chez Scheme, as its wasm/build-kernel.sh compiles it with
# DYNLINK=0: a static kernel, whose foreign calls take no structs by value
# nor variable arguments (the glue of TeXmacs needs neither), and whose
# foreign symbols are those registered with Sforeign_symbol
CHEZ_CFLAGS := $(OPT) $(EH) -DWASM_BACKEND -I$(OBJ)/chez -I$(CHEZ_BOOT) \
  -I$(CHEZ)/c -I$(CHEZ)/lz4/lib -I$(MUPDF)/thirdparty/zlib -w
$(OBJ)/chez/config.h:
	@mkdir -p $(dir $@)
	printf '#define DISABLE_CURSES\n#define DEFAULT_HEAP_PATH "%%x/../../boot/%%m"\n' > $@
# (the headers of the kernel and those of the machine type, which
# build-kernel.sh checks too)
CHEZ_HEADERS = $(wildcard $(CHEZ)/c/*.h) $(CHEZ_BOOT)/equates.h $(CHEZ_BOOT)/scheme.h
$(OBJ)/chez/%.o: $(CHEZ)/c/%.c $(OBJ)/chez/config.h $(CHEZ_HEADERS)
	emcc $(CHEZ_CFLAGS) -c $< -o $@
$(OBJ)/chez/lz4-%.o: $(CHEZ)/lz4/lib/%.c
	@mkdir -p $(dir $@)
	emcc $(OPT) $(EH) -w -c $< -o $@
$(OBJ)/chez/zlib-%.o: $(MUPDF)/thirdparty/zlib/%.c
	@mkdir -p $(dir $@)
	emcc $(OPT) $(EH) -w -DHAVE_UNISTD_H -I$(MUPDF)/thirdparty/zlib -c $< -o $@

# guile_cpp: its headers are seen by its own objects and the binding only,
# and -O3 as on the desktop (src/makefile.in); before the rule of all
# the objects, which make 3.81 would take
$(OBJ)/$(GCPP)/src/%.o: $(S)/$(GCPP)/src/%.cpp
	@mkdir -p $(dir $@)
	em++ $(CPPFLAGS) -I$(S)/$(GCPP)/include $(DEPFLAGS) $(CXXFLAGS) -O3 -c $< -o $@

$(OBJ)/Scheme/guile_cpp/%.o: $(S)/Scheme/guile_cpp/%.cpp
	@mkdir -p $(dir $@)
	em++ $(CPPFLAGS) -I$(S)/$(GCPP)/include $(DEPFLAGS) $(CXXFLAGS) -c $< -o $@

$(OBJ)/%.o: $(S)/%.cpp
	@mkdir -p $(dir $@)
	em++ $(CPPFLAGS) $(DEPFLAGS) $(CXXFLAGS) -c $< -o $@

# the vendored femtolisp finds the headers of its library llt by their names
$(OBJ)/Scheme/Femtolisp/%.o: $(S)/Scheme/Femtolisp/%.c
	@mkdir -p $(dir $@)
	emcc $(CPPFLAGS) -I$(S)/Scheme/Femtolisp/femtolisp/llt $(DEPFLAGS) $(CFLAGS) -c $< -o $@

# the runtime of tree-sitter, vendored with its headers (as in src/makefile.in)
$(OBJ)/Plugins/TreeSitter/%.o: $(S)/Plugins/TreeSitter/%.c
	@mkdir -p $(dir $@)
	emcc $(CPPFLAGS) -I$(S)/Plugins/TreeSitter/tree-sitter/include \
	  -I$(S)/Plugins/TreeSitter/tree-sitter/src $(DEPFLAGS) $(CFLAGS) -c $< -o $@

$(OBJ)/%.o: $(S)/%.c
	@mkdir -p $(dir $@)
	emcc $(CPPFLAGS) $(DEPFLAGS) $(CFLAGS) -c $< -o $@

-include $(OBJECTS:.o=.d)

# ThorVG, built in the build directory when it is the default one and is
# not there yet; the objects need its header. Without the jobs of make in
# its environment: ninja joins them, which stopped a make -j ("read jobs
# pipe: Resource temporarily unavailable")
ifneq ($(THORVG_LIB),)
$(THORVG_LIB):
	@if [ "$(THORVG)" = "$(CURDIR)/thorvg/wasm" ]; then \
	  env -u MAKEFLAGS -u MFLAGS -u MAKELEVEL \
	    sh $(TM)/misc/thorvg/build-thorvg.sh $(CURDIR)/thorvg wasm; \
	else echo "no ThorVG in $(THORVG) (THORVG=none for a build without it)"; exit 1; fi
$(OBJECTS): | $(THORVG_LIB)
endif

# the flags of the compilation, kept in obj/.flags: an object is compiled
# again when they change (ThorVG on or off, say), which make does not see
# by itself (an object of a build without ThorVG was linked with ThorVG)
FLAGS_FILE := $(OBJ)/.flags
$(FLAGS_FILE): FORCE
	@mkdir -p $(OBJ); echo '$(CPPFLAGS) $(CXXFLAGS) $(CFLAGS) $(EH)' > $@.new; \
	  if cmp -s $@.new $@; then rm -f $@.new; else mv $@.new $@; fi
$(OBJECTS): $(FLAGS_FILE)

clean:
	rm -rf $(OBJ) $(OUT)

.PHONY: all web node clean licenses tikzjax asymptote python r artwork plugins-sync femtolisp-cache guile-cpp-data chez-modules
