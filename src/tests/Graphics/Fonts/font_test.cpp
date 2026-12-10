
/******************************************************************************
* MODULE     : font_test.cpp
* DESCRIPTION: tests on font
* COPYRIGHT  : (C) 2021  Darcy Shen
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_test.hpp"
#include "font.hpp"
#include "Freetype/tt_file.hpp"
#include "Metafont/tex_files.hpp"

static void
test_default_chinese_font_name () {
#ifdef OS_MACOS
  CHECK_EQ (default_chinese_font_name (), string ("Songti SC"));
#else
  SKIP ("the default Chinese font is checked on macOS only");
#endif
}

extern hashmap<string,tree> font_substitutions;

static array<string>
strings (string a, string b= "") {
  array<string> r;
  r << a;
  if (b != "") r << b;
  return r;
}

static tree
rule (string m1, string p1, string m2) {
  // the substitution ((m1 p1) (m2)) of font-substitutions.scm
  return tuple (tuple (m1, p1), tuple (m2));
}

static void
test_apply_substitutions () {
  // the rules are those of font-substitutions.scm which apply: the test adds
  // its own, for masters which no font has
  font_database_load ();
  font_substitutions ("TestRoman")= tuple (rule ("TestRoman", "cjk", "TestX"));
  // the glyphs asked for are kept: (roman cjk) became (SimSun), the next
  // fallback fonts were then those closest to SimSun, without CJK (#536)
  CHECK_EQ (apply_substitutions (strings ("TestRoman", "cjk")),
            strings ("TestX", "cjk"));
  // the other properties of the rule are replaced as before
  font_substitutions ("TestSerif")=
    tuple (rule ("TestSerif", "sansserif", "TestSans"));
  CHECK_EQ (apply_substitutions (strings ("TestSerif", "sansserif")),
            strings ("TestSans"));
  // rules in a cycle end: the kept glyphs could make (A cjk) -> (B cjk) ->
  // (A cjk) ..., and a rule which gives back its property loops by itself
  font_substitutions ("TestA")= tuple (rule ("TestA", "cjk", "TestB"));
  font_substitutions ("TestB")= tuple (rule ("TestB", "cjk", "TestA"));
  array<string> r= apply_substitutions (strings ("TestA", "cjk"));
  CHECK (N(r) == 2 && (r[0] == "TestA" || r[0] == "TestB"));
  CHECK_EQ (r[1], string ("cjk"));
  font_substitutions ("TestC")=
    tuple (tuple (tuple ("TestC", "bold"), tuple ("TestC", "bold")));
  r= apply_substitutions (strings ("TestC", "bold"));
  CHECK_EQ (r[0], string ("TestC"));
  font_substitutions->reset ("TestRoman");
  font_substitutions->reset ("TestSerif");
  font_substitutions->reset ("TestA");
  font_substitutions->reset ("TestB");
  font_substitutions->reset ("TestC");
}

// #1052: the Adobe ec-fonts lack some Cork codes (the SS in all of them,
// IJ and ij in Palatino...), in their TFM and their Type 1 program, which
// drew .notdef: the font says it does not have them, so that the smart
// font draws them otherwise. A Unicode font does not take the Cork SS for
// its first letter S.
static void
test_missing_cork_glyphs () {
  reset_tfm_path (false);
  reset_pfb_path ();
  if (!tt_font_exists ("times-rm") || !tt_font_exists ("palatino-rm"))
    SKIP ("the Adobe ec-fonts are missing");
  font times= tex_ec_font ("times-rm", 10, 600);
  CHECK (times->supports ("A"));
  CHECK (times->supports ("\234"));    // IJ
  CHECK (times->supports ("\377"));    // sharp s
  CHECK (!times->supports ("\337"));   // SS
  font pala= tex_ec_font ("palatino-rm", 10, 600);
  CHECK (pala->supports ("A"));
  CHECK (!pala->supports ("\234"));
  CHECK (!pala->supports ("\274"));
  CHECK (!pala->supports ("\337"));
  // (the word joiner, which draws nothing, stays with the font)
  CHECK (times->supports ("\027"));
  if (tt_font_exists ("bookman-rm")) {
    // (the dotless j, which Bookman lacks)
    font book= tex_ec_font ("bookman-rm", 10, 600);
    CHECK (!book->supports ("\032"));
  }
  if (tt_font_exists ("ecrm10")) {
    // (the EC fonts have them)
    font ec= tex_ec_font ("ecrm", 10, 600);
    CHECK (ec->supports ("\337"));
    CHECK (ec->supports ("\234"));
    CHECK (ec->supports ("\027"));   // (the word joiner, of no glyph)
  }
  if (tt_font_exists ("texgyretermes-regular")) {
    font ter= unicode_font ("texgyretermes-regular", 10, 600);
    CHECK (ter->supports ("S"));
    CHECK (ter->supports ("\234"));
    CHECK (!ter->supports ("\337"));
  }
}

int
main () {
  RUN (test_default_chinese_font_name);
  RUN (test_apply_substitutions);
  RUN (test_missing_cork_glyphs);
  return test_report ();
}
