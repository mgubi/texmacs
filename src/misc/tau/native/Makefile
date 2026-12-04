###############################################################################
# MODULE     : Makefile (Tau, native)
# DESCRIPTION: The core of Tau as a native program, and a shell for it
# COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
###############################################################################
# This software falls under the GNU general public license version 3 or later.
# It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
# in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
###############################################################################
#
# A trial (docs/tau-design.md, "On the desktop"): the same core as the one
# of the page, built for the machine, which talks to another process over
# pipes (src/Tau/tau_native.cpp), and a window of SDL which is that other
# process (tau_trial.cpp: no menus, to try and measure the transport;
# the program of Tau is src/Tau/tau_shell_main.cpp, misc/tau/shell). From the top of the source tree:
#
#   mkdir -p build-tau-native
#   make -C build-tau-native -f ../misc/tau/native/Makefile -j8
#   build-tau-native/tau_trial
#   make -C build-tau-native -f ../misc/tau/native/Makefile native-check
#
# native-check runs the core without the shell and without a display: the
# messages of the shell are written to it, and what it says is checked
# (misc/tau/test/native-test.mjs).
#
# proof_typeset is the lower layers alone (L0-L2 of misc/tau/layers.txt, as
# libraries), without Scheme: proof-check, part of native-check.
#
# The files of the layers L0-L3 are compiled from trees of their own
# (layers/N, made by misc/tau/check-layers.py --trees), which hold only the
# files of their layer and of the lower ones, and the headers which
# misc/tau/layers-allow.txt still lets them include (scheme.hpp, for the
# editor): a file which includes a header of a higher layer does not
# compile.
#
# MuPDF, FreeType and SDL3 are those of the system (PREFIX, Homebrew here).

TM       := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))/../../..)
S        := $(TM)/src
W        := $(TM)/misc/tau
N        := $(W)/native
PREFIX   ?= /opt/homebrew
OBJ      := obj

SOURCES  := $(shell grep -v '^\#' $(W)/sources.txt) Tau/tau_native.cpp
OBJECTS  := $(patsubst %,$(OBJ)/%.o,$(basename $(SOURCES)))

INCLUDE_DIRS := System System/Boot System/Classes System/Files System/Link \
  System/Misc System/Language Kernel/Abstractions Kernel/Containers \
  Kernel/Types Data/Convert Data/Format Data/Drd Data/History Data/Observers \
  Data/Document Data/String Data/Tmfs Data/Tree Data/Parser Scheme \
  Graphics/Bitmap_fonts Graphics/Fonts Graphics/Gui Graphics/Mathematics \
  Graphics/Renderer Graphics/Handwriting Graphics/Types Graphics/Pictures \
  Graphics/Spacial Graphics/Colors Plugins Plugins/Unix \
  Typeset Typeset/Bridge Typeset/Concat Typeset/Page \
  Edit Edit/Editor Edit/Interface Edit/Modify \
  Texmacs Texmacs/Data Plugins/Gnutls

CPPFLAGS := -I$(N) -include $(N)/config.h -I$(S) $(patsubst %,-I$(S)/%,$(INCLUDE_DIRS)) \
  -I$(TM)/TeXmacs/include -I$(PREFIX)/include -I$(PREFIX)/include/freetype2
OPT      ?= -O2
CFLAGS   := $(OPT) -w
CXXFLAGS := $(OPT) -w -std=c++17
DEPFLAGS := -MMD -MP
LIBS     := -L$(PREFIX)/lib -lmupdf -lmupdf-third -lfreetype -liconv -lz -lm

all: tau_core tau_trial proof_typeset

# The lower layers as libraries (docs/tau-design.md, "The layers"):
# proof_typeset links them alone, without the editor, the application and
# Scheme, which proves that they need nothing above them.
LAYER    = $(patsubst %,$(OBJ)/%.o,$(basename $(shell python3 $(W)/check-layers.py --sources $(1))))
L0_OBJ   := $(call LAYER,0)
L1_OBJ   := $(call LAYER,1)
L2_OBJ   := $(call LAYER,2)
L3_OBJ   := $(call LAYER,3)

LT       := layers
LT_MADE  := $(shell python3 $(W)/check-layers.py --trees $(LT))
LT_FLAGS  = -I$(N) -include $(N)/config.h -I$(LT)/$(1) \
  $(patsubst %,-I$(LT)/$(1)/%,$(INCLUDE_DIRS)) \
  -I$(TM)/TeXmacs/include -I$(PREFIX)/include -I$(PREFIX)/include/freetype2

define LAYER_RULES
$$(L$(1)_OBJ): CPPFLAGS = $$(call LT_FLAGS,$(1))
$$(filter-out $$(OBJ)/System/Misc/fakedlopen.o,$$(L$(1)_OBJ)): $$(OBJ)/%.o: $$(LT)/$(1)/%.cpp
	@mkdir -p $$(dir $$@)
	$$(CXX) $$(CXXFLAGS) $$(CPPFLAGS) $$(DEPFLAGS) -c $$< -o $$@
endef
$(foreach n,0 1 2 3,$(eval $(call LAYER_RULES,$(n))))
$(OBJ)/System/Misc/fakedlopen.o: $(LT)/0/System/Misc/fakedlopen.c
	@mkdir -p $(dir $@)
	$(CC) $(CFLAGS) $(CPPFLAGS) $(DEPFLAGS) -c $< -o $@

libtau_l0.a: $(L0_OBJ)
libtau_l1.a: $(L1_OBJ)
libtau_l2.a: $(L2_OBJ)
libtau_l%.a:
	rm -f $@
	$(AR) rcs $@ $^

proof_typeset: $(OBJ)/proof_typeset.o libtau_l2.a libtau_l1.a libtau_l0.a
	$(CXX) $(OPT) $^ $(LIBS) -o $@

$(OBJ)/proof_typeset.o: $(N)/proof_typeset.cpp
	@mkdir -p $(dir $@)
	$(CXX) $(CXXFLAGS) $(CPPFLAGS) $(DEPFLAGS) -c $< -o $@

# the lower layers alone typeset a document of the examples to a PDF, with a
# home directory of their own (the math grammar and the font profiles, which
# Scheme gives, are missing: the formulas are not spaced as in TeXmacs)
PROOF_DOC ?= $(TM)/TeXmacs/examples/texts/bracket-test.tm
proof-check: proof_typeset
	@if nm proof_typeset | grep -q ' _*s7_'; then echo "proof: FAILED, S7 is linked"; exit 1; fi
	@home=$$(mktemp -d); \
	  TEXMACS_PATH="$(TM)/TeXmacs" TEXMACS_HOME_PATH="$$home/.TeXmacs" HOME="$$home" \
	    ./proof_typeset $(PROOF_DOC) $$home/proof.pdf > $$home/proof.log 2>&1; \
	  if head -c 5 $$home/proof.pdf 2> /dev/null | grep -q '%PDF'; then \
	    echo "proof: $(notdir $(PROOF_DOC)) -> PDF of $$(wc -c < $$home/proof.pdf | tr -d ' ') bytes, without Scheme"; \
	    rm -rf $$home; \
	  else echo "proof: FAILED, see $$home/proof.log"; exit 1; fi

tau_core: $(OBJECTS)
	$(CXX) $(OPT) $(OBJECTS) $(LIBS) -o $@

tau_trial: $(N)/tau_trial.cpp
	$(CXX) $(OPT) -std=c++17 -I$(PREFIX)/include $< -L$(PREFIX)/lib -lSDL3 -o $@

# the runtime of tree-sitter, vendored with its headers (as in src/makefile.in)
$(OBJ)/Plugins/TreeSitter/%.o: CPPFLAGS += -I$(S)/Plugins/TreeSitter/tree-sitter/include \
  -I$(S)/Plugins/TreeSitter/tree-sitter/src

$(OBJ)/%.o: $(S)/%.cpp
	@mkdir -p $(dir $@)
	$(CXX) $(CXXFLAGS) $(CPPFLAGS) $(DEPFLAGS) -c $< -o $@

$(OBJ)/%.o: $(S)/%.c
	@mkdir -p $(dir $@)
	$(CC) $(CFLAGS) $(CPPFLAGS) $(DEPFLAGS) -c $< -o $@

NODE     ?= $(shell command -v node)
native-check: tau_core proof-check
	$(NODE) $(W)/test/native-test.mjs --core tau_core --texmacs $(TM)/TeXmacs

clean:
	rm -rf $(OBJ) $(LT) tau_core tau_trial proof_typeset libtau_l*.a

-include $(OBJECTS:.o=.d)
.PHONY: all clean native-check proof-check
