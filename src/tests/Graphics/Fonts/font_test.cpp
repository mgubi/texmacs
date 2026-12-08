
/******************************************************************************
* MODULE     : font_test.cpp
* DESCRIPTION: tests on font
* COPYRIGHT  : (C) 2021  Darcy Shen
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include <QtTest/QtTest>
#include "font.hpp"
#include "Freetype/tt_file.hpp"
#include "Metafont/tex_files.hpp"

class TestFont: public QObject {
  Q_OBJECT

private slots:
  void test_default_chinese_font_name();
  void test_apply_substitutions();
  void test_tex_gyre_sizes_unicode();
  void test_missing_cork_glyphs();
};

void TestFont::test_default_chinese_font_name() {
#ifdef OS_MACOS
  QCOMPARE (default_chinese_font_name (), string ("Songti SC"));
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

void TestFont::test_apply_substitutions() {
  // the rules are those of font-substitutions.scm which apply: the test adds
  // its own, for masters which no font has
  font_database_load ();
  font_substitutions ("TestRoman")= tuple (rule ("TestRoman", "cjk", "TestX"));
  // the glyphs asked for are kept: (roman cjk) became (SimSun), the next
  // fallback fonts were then those closest to SimSun, without CJK (#536)
  QCOMPARE (apply_substitutions (strings ("TestRoman", "cjk")),
            strings ("TestX", "cjk"));
  // the other properties of the rule are replaced as before
  font_substitutions ("TestSerif")=
    tuple (rule ("TestSerif", "sansserif", "TestSans"));
  QCOMPARE (apply_substitutions (strings ("TestSerif", "sansserif")),
            strings ("TestSans"));
  // rules in a cycle end: the kept glyphs could make (A cjk) -> (B cjk) ->
  // (A cjk) ..., and a rule which gives back its property loops by itself
  font_substitutions ("TestA")= tuple (rule ("TestA", "cjk", "TestB"));
  font_substitutions ("TestB")= tuple (rule ("TestB", "cjk", "TestA"));
  array<string> r= apply_substitutions (strings ("TestA", "cjk"));
  QVERIFY (N(r) == 2 && (r[0] == "TestA" || r[0] == "TestB"));
  QCOMPARE (r[1], string ("cjk"));
  font_substitutions ("TestC")=
    tuple (tuple (tuple ("TestC", "bold"), tuple ("TestC", "bold")));
  r= apply_substitutions (strings ("TestC", "bold"));
  QCOMPARE (r[0], string ("TestC"));
  font_substitutions->reset ("TestRoman");
  font_substitutions->reset ("TestSerif");
  font_substitutions->reset ("TestA");
  font_substitutions->reset ("TestB");
  font_substitutions->reset ("TestC");
}

// The character recorded for what the font f draws for s by its glyph
// number; -2 when it is not drawn by its number
static int
recorded_unicode (font f, string s) {
  font_metric fnm;
  font_glyphs fng;
  int c= f->index_glyph (s, fnm, fng);
  if (c < 0xc000000 || is_nil (fng)) return -2;
  return native_glyph_get_unicode (fng->res_name, c - 0xc000000);
}

// #943: the larger sizes of the hand-tuned TeX Gyre math fonts, which the
// font draws by glyph number, stand for the character of their base glyph
// in the text of a PDF, at every size and resolution
void TestFont::test_tex_gyre_sizes_unicode () {
  if (!tt_font_exists ("texgyretermes-math"))
    QSKIP ("TeX Gyre Termes Math missing");
  for (int i= 0; i < 2; i++) {
    font ter= unicode_font ("texgyretermes-math", i == 0? 10: 12,
                            i == 0? 600: 1200);
    QCOMPARE (recorded_unicode (ter, "<left-langle-5>"), 0x27E8);
    QCOMPARE (recorded_unicode (ter, "<right-rangle-5>"), 0x27E9);
    QCOMPARE (recorded_unicode (ter, "<left-(-2>"), 0x28);
    QCOMPARE (recorded_unicode (ter, "<right-}-4>"), 0x7D);
    QCOMPARE (recorded_unicode (ter, "<mid-|-5>"), 0x7C);
    QCOMPARE (recorded_unicode (ter, "<left-||-6>"), 0x2016);
    QCOMPARE (recorded_unicode (ter, "<left-rfloor-3>"), 0x230B);
    QCOMPARE (recorded_unicode (ter, "<large-sqrt-1>"), 0x221A);
    QCOMPARE (recorded_unicode (ter, "<large-sqrt-6>"), 0x221A);
    QCOMPARE (recorded_unicode (ter, "<big-sum-2>"), 0x2211);
    QCOMPARE (recorded_unicode (ter, "<big-amalg-2>"), 0x2210);
    QCOMPARE (recorded_unicode (ter, "<big-upoiintlim-2>"), 0x222F);
    QCOMPARE (recorded_unicode (ter, "<big-cap-2>"), 0x22C2);
    QCOMPARE (recorded_unicode (ter, "<wide-hat-0>"), 0x2C6);
    QCOMPARE (recorded_unicode (ter, "<wide-hat-6>"), 0x302);
    QCOMPARE (recorded_unicode (ter, "<wide-underbrace*-5>"), 0x23DF);
  }
}

// #1052: the Adobe ec-fonts lack some Cork codes (the SS in all of them,
// IJ and ij in Palatino...), in their TFM and their Type 1 program, which
// drew .notdef: the font says it does not have them, so that the smart
// font draws them otherwise. A Unicode font does not take the Cork SS for
// its first letter S.
void TestFont::test_missing_cork_glyphs () {
  reset_tfm_path (false);
  reset_pfb_path ();
  if (!tt_font_exists ("times-rm") || !tt_font_exists ("palatino-rm"))
    QSKIP ("the Adobe ec-fonts are missing");
  font times= tex_ec_font ("times-rm", 10, 600);
  QVERIFY (times->supports ("A"));
  QVERIFY (times->supports ("\234"));    // IJ
  QVERIFY (times->supports ("\377"));    // sharp s
  QVERIFY (!times->supports ("\337"));   // SS
  font pala= tex_ec_font ("palatino-rm", 10, 600);
  QVERIFY (pala->supports ("A"));
  QVERIFY (!pala->supports ("\234"));
  QVERIFY (!pala->supports ("\274"));
  QVERIFY (!pala->supports ("\337"));
  // (the word joiner, which draws nothing, stays with the font)
  QVERIFY (times->supports ("\027"));
  if (tt_font_exists ("bookman-rm")) {
    // (the dotless j, which Bookman lacks)
    font book= tex_ec_font ("bookman-rm", 10, 600);
    QVERIFY (!book->supports ("\032"));
  }
  if (tt_font_exists ("ecrm10")) {
    // (the EC fonts have them)
    font ec= tex_ec_font ("ecrm", 10, 600);
    QVERIFY (ec->supports ("\337"));
    QVERIFY (ec->supports ("\234"));
    QVERIFY (ec->supports ("\027"));   // (the word joiner, of no glyph)
  }
  if (tt_font_exists ("texgyretermes-regular")) {
    font ter= unicode_font ("texgyretermes-regular", 10, 600);
    QVERIFY (ter->supports ("S"));
    QVERIFY (ter->supports ("\234"));
    QVERIFY (!ter->supports ("\337"));
  }
}

QTEST_MAIN(TestFont)
#include "font_test.moc"
