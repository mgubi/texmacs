
/******************************************************************************
* MODULE     : smart_font.cpp
* DESCRIPTION: smart merging of several fonts for different unicode ranges
* COPYRIGHT  : (C) 2013  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <tp://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "font.hpp"
#include "data_format.hpp"
#include "converter.hpp"
#include "Freetype/tt_tools.hpp"
#include "Freetype/tt_file.hpp"
#include "translator.hpp"
#include "iterator.hpp"
#include "analyze.hpp" // contains
#include "colors.hpp"
#include "boot.hpp" // get_user_preference

bool virtually_defined (string c, string name);
font smart_font_bis (string f, string v, string s, string sh, int sz,
                     int hdpi, int vdpi);

/******************************************************************************
* Efficient computation of the appropriate subfont
******************************************************************************/

RESOURCE(smart_map);

#define SUBFONT_MAIN  0
#define SUBFONT_ERROR 1

#define REWRITE_NONE            0
#define REWRITE_MATH            1
#define REWRITE_CYRILLIC        2
#define REWRITE_LETTERS         3
#define REWRITE_SPECIAL         4
#define REWRITE_EMULATE         5
#define REWRITE_POOR_BBB        6
#define REWRITE_ITALIC_GREEK    7
#define REWRITE_UPRIGHT_GREEK   8
#define REWRITE_UPRIGHT         9
#define REWRITE_ITALIC         10
#define REWRITE_IGNORE         11
#define REWRITE_MATH_ITALIC    12
#define REWRITE_CORK           13
#define REWRITE_EMOJI          14

static string substitute_math_italic (string s);

struct smart_map_rep: rep<smart_map> {
  int chv[256];
  hashmap<string,int> cht;
  hashmap<tree,int> fn_nr;
  array<tree> fn_spec;
  array<int> fn_rewr;

public:
  smart_map_rep (string name, tree fn):
    rep<smart_map> (name), cht (-1), fn_nr (-1), fn_spec (2), fn_rewr (2)
  {
    (void) fn;
    for (int i=0; i<256; i++) chv[i]= -1;
    fn_nr (tuple ("main" ))= SUBFONT_MAIN;
    fn_nr (tuple ("error"))= SUBFONT_ERROR;
    fn_spec[SUBFONT_MAIN ]= tuple ("main");
    fn_spec[SUBFONT_ERROR]= tuple ("error");
    fn_rewr[SUBFONT_MAIN ]= REWRITE_NONE;
    fn_rewr[SUBFONT_ERROR]= REWRITE_NONE;
  }

  int
  add_font (tree fn, int rewr) {
    if (!fn_nr->contains (fn)) {
      int sz= N (fn_spec);
      fn_nr (fn)= sz;
      fn_spec << fn;
      fn_rewr << rewr;
      //cout << "Create " << sz << " -> " << fn << "\n";
    }
    return fn_nr[fn];
  }

  int
  add_char (tree fn, string c) {
    //cout << "Add " << c << " to " << fn << "\n";
    add_font (fn, REWRITE_NONE);
    int nr= fn_nr [fn];
    if (starts (c, "<")) {
      if (!cht->contains (c)) cht (c)= nr;
      else cht (c)= min (nr, cht [c]);
    }
    else {
      int code= (int) (unsigned char) c[0];
      if (chv[code] == -1) chv [code]= nr;
      else chv[code]= min (nr, chv [code]);
    }
    return nr;
  }
};


RESOURCE_CODE(smart_map);

void
smart_fonts_forget () {
  smart_map::instances= hashmap<string,pointer> (NULL);
}

smart_map
get_smart_map (tree fn) {
  string name= recompose (tuple_as_array (fn), "-");
  if (smart_map::instances -> contains (name))
    return smart_map (name);
  return make (smart_map, name, tm_new<smart_map_rep> (name, fn));
}

/******************************************************************************
* Virtual font handling
******************************************************************************/

static bool virt_initialized= false;
static array<string> std_virt;
static array<translator> std_trl;

static void
initialize_virtual () {
  if (virt_initialized) return;
  std_virt << string ("tradi-long")
           << string ("tradi-negate")
           << string ("tradi-misc");
  for (int i=0; i<N(std_virt); i++)
    std_trl << load_translator (std_virt[i]);
  virt_initialized= true;
}

static string
find_in_virtual (string c) {
  initialize_virtual ();
  for (int i=0; i<N(std_virt); i++)
    if (std_trl[i]->dict->contains (c))
      return std_virt[i];
  return "";
}

static bool gen_initialized= false;
static translator gen_trl;

static bool
find_in_emu_bracket (string c) {
  if (!gen_initialized) {
    gen_trl= load_translator ("emu-bracket");
    gen_initialized= true;
  }
  return gen_trl->dict->contains (c);
}

static array<string>
emu_font_names () {
  array<string> a;
  a << string ("emu-fundamental")
    << string ("emu-greek")
    << string ("emu-operators")
    << string ("emu-relations")
    << string ("emu-orderings")
    << string ("emu-setrels")
    << string ("emu-arrows");
  return a;
}

/******************************************************************************
* Special characters in mathematical fonts
******************************************************************************/

static string rewrite_math (string s);

static bool
is_math_family (string f) {
  // Tau: the families which took their symbols from compounds of TeX fonts
  // (find_font of a "math" tuple: roman, concrete, Euler, ENR). There are
  // no TeX fonts, so there is none
  (void) f;
  return false;
}

static bool
is_greek (string c) {
  static hashmap<string,bool> t (false);
  if (N(t) == 0) {
    array<int> a;
    //for (int i= 0x391; i<=0x3a9; i++) if (i != 0x3a2) a << i;
    for (int i= 0x3b1; i <= 0x3c9; i++) a << i;
    a << 0x3d1 << 0x3d5 << 0x3d6 << 0x3f0 << 0x3f1 << 0x3f5;
    for (int i= 0; i<N(a); i++) {
      string s= upcase_all ("<#" * as_hexadecimal (a[i]) * ">");
      t (s)= true;
      t (locase_all (s))= true;
      t (rewrite_math (s))= true;
    }
  }
  return t[c];
}

static bool
is_rubber (string c) {
  return (starts (c, "<large-") ||
          starts (c, "<left-") ||
          starts (c, "<right-") ||
          starts (c, "<mid-") ||
          starts (c, "<wide-") ||
          starts (c, "<rubber-")) && ends (c, ">");
}

static hashmap<string,string> special_table ("");

static bool
unicode_provides (string s) {
  return strict_cork_to_utf8 (s) != s;
}

static bool
is_special (string s) {
  if (N (special_table) == 0) {
    special_table ("<noplus>")= "";
    special_table ("<nocomma>")= "";
    special_table ("<nospace>")= "";
    special_table ("<nobracket>")= "";
    special_table ("<nosymbol>")= "";
    special_table ("*")= "";
    special_table ("-")= "<minus>";
    special_table ("|")= "<mid>";
    special_table ("'")= "<#2B9>";
    special_table ("`")= "<backprime>";
    special_table ("<hat>")= "<#2C6>";
    special_table ("<tilde>")= "<#2DC>";
    special_table ("<comma>")= ",";
  }
  if (starts (s, "<big-."))
    special_table (s)= "";
  if (starts (s, "<big-") && (ends (s, "-1>") || ends (s, "-2>"))) {
    string ss= s (0, N(s)-3) * ">";
    //cout << "Search " << ss << "\n";
    if (unicode_provides (ss))
      special_table (s)= ss;
    ss= "<big" * s (5, N(s)-3) * ">";
    //cout << "Search " << ss << "\n";
    if (unicode_provides (ss))
      special_table (s)= ss;
    ss= "<" * s (5, N(s)-3) * ">";
    if (ends (ss, "lim>")) ss= ss (0, N(ss)-4) * ">";
    //cout << "Search " << ss << "\n";
    if (unicode_provides (ss))
      special_table (s)= ss;
  }
  return special_table->contains (s);
}

/******************************************************************************
* Mathematical letters in Unicode
******************************************************************************/

static hashmap<string,string> substitution_char ("");
static hashmap<string,string> substitution_font ("");

static void
unicode_subst (int src, int dest, int nr, string fn) {
  for (int i=0; i<nr; i++) {
    string csrc = upcase_all ("<#" * as_hexadecimal (src  + i) * ">");
    string cdest= upcase_all ("<#" * as_hexadecimal (dest + i) * ">");
    if (dest + i < 128) cdest= string ((char) (dest + i));
    substitution_char (csrc)= cdest;
    substitution_font (csrc)= fn;
    csrc= locase_all (csrc);
    substitution_char (csrc)= cdest;
    substitution_font (csrc)= fn;
    csrc= rewrite_math (csrc);
    substitution_char (csrc)= cdest;
    substitution_font (csrc)= fn;
  }
}

static void
unicode_letters (int start, string fn) {
  unicode_subst (start, 0x41, 26, fn);
  unicode_subst (start + 26, 0x61, 26, fn);
}

static void
unicode_greek (int start, string fn) {
  unicode_subst (start, 0x391, 25, fn); // FIXME: attention to 0x3a2
  unicode_subst (start + 25, 0x2207, 1, fn);
  unicode_subst (start + 26, 0x3b1, 25, fn);
  unicode_subst (start + 51, 0x2202, 1, fn);
  unicode_subst (start + 52, 0x3f5, 1, fn);
  unicode_subst (start + 53, 0x3d1, 1, fn);
  unicode_subst (start + 54, 0x3f0, 1, fn);
  unicode_subst (start + 55, 0x3d5, 1, fn);
  unicode_subst (start + 56, 0x3f1, 1, fn);
  unicode_subst (start + 57, 0x3d6, 1, fn);
}

static void
unicode_digits (int start, string fn) {
  unicode_subst (start, 0x30, 10, fn);
}

static void
init_unicode_substitution () {
  if (N (substitution_char) != 0) return;
  unicode_letters (0x1d400, "bold-math");
  unicode_letters (0x1d434, "italic-math");
  unicode_letters (0x1d468, "bold-italic-math");
  unicode_letters (0x1d49c, "cal");
  unicode_letters (0x1d4d0, "bold-cal");
  unicode_letters (0x1d504, "frak");
  unicode_letters (0x1d56c, "bold-frak");
  unicode_letters (0x1d538, "bbb");
  unicode_letters (0x1d5a0, "ss");
  unicode_letters (0x1d5d4, "bold-ss");
  unicode_letters (0x1d608, "italic-ss");
  unicode_letters (0x1d63c, "bold-italic-ss");
  unicode_letters (0x1d670, "tt");
  unicode_greek (0x1d6a8, "bold-math");
  unicode_greek (0x1d6e2, "italic-math");
  unicode_greek (0x1d71c, "bold-italic-math");
  unicode_greek (0x1d756, "bold-ss");
  unicode_greek (0x1d790, "bold-italic-ss");
  unicode_digits (0x1d7ce, "bold-math");
  unicode_digits (0x1d7d8, "bbb");
  unicode_digits (0x1d7e2, "ss");
  unicode_digits (0x1d7ec, "bold-ss");
  unicode_digits (0x1d7f6, "tt");
  unicode_subst (0x212c, 0x42, 1, "cal");
  unicode_subst (0x2130, 0x45, 1, "cal");
  unicode_subst (0x2131, 0x46, 1, "cal");
  unicode_subst (0x210b, 0x48, 1, "cal");
  unicode_subst (0x2110, 0x49, 1, "cal");
  unicode_subst (0x2112, 0x4c, 1, "cal");
  unicode_subst (0x2133, 0x4d, 1, "cal");
  unicode_subst (0x211b, 0x52, 1, "cal");
  unicode_subst (0x212f, 0x65, 1, "cal");
  unicode_subst (0x210a, 0x67, 1, "cal");
  unicode_subst (0x2134, 0x6f, 1, "cal");
  unicode_subst (0x212d, 0x43, 1, "frak");
  unicode_subst (0x210c, 0x49, 1, "frak");
  unicode_subst (0x2111, 0x4a, 1, "frak");
  unicode_subst (0x211c, 0x52, 1, "frak");
  unicode_subst (0x2128, 0x5a, 1, "frak");
  unicode_subst (0x2102, 0x43, 1, "bbb");
  unicode_subst (0x210d, 0x48, 1, "bbb");
  unicode_subst (0x2115, 0x4e, 1, "bbb");
  unicode_subst (0x2119, 0x50, 1, "bbb");
  unicode_subst (0x211a, 0x51, 1, "bbb");
  unicode_subst (0x211d, 0x52, 1, "bbb");
  unicode_subst (0x2124, 0x5a, 1, "bbb");
}

int
get_utf8_code (string c) {
  string uc= strict_cork_to_utf8 (c);
  int pos= 0;
  int code= decode_from_utf8 (uc, pos);
  if (pos > 0 && pos == N(uc)) return code;
  else return -1;
}

string
substitute_math_letter (string c, int math_kind) {
  if (math_kind == 0) return "";
  int code= get_utf8_code (c);
  if ((code >= 0x1d400 && code <= 0x1d7ff) ||
      (code >= 0x2100 && code <= 0x213f)) {
    init_unicode_substitution ();
    string nc= "<#" * as_hexadecimal (code) * ">";
    string sc= substitution_char [nc];
    string sf= substitution_font [nc];
    //cout << c << " (" << nc << ") -> " << sc << ", " << sf << "\n";
    if (sc != "" && sc != c) {
      bool flag= ends (sf, "cal") || ends (sf, "frak") || ends (sf, "bbb");
      if (!flag || math_kind == 2) return sf;
    }
  }
  return "";
}

/******************************************************************************
* Getting mathematical characters from unicode planes
******************************************************************************/

static hashmap<string,string> italic_greek ("");

static void
unicode_subst_back (int dest, int src, int nr, hashmap<string,string>& h) {
  for (int i=0; i<nr; i++) {
    string csrc = upcase_all ("<#" * as_hexadecimal (src  + i) * ">");
    string cdest= upcase_all ("<#" * as_hexadecimal (dest + i) * ">");
    if (src  + i < 128) csrc = string ((char) (src + i));
    if (dest + i < 128) cdest= string ((char) (dest + i));
    h (csrc)= cdest;
    csrc= locase_all (csrc);
    h (csrc)= cdest;
    csrc= rewrite_math (csrc);
    h (csrc)= cdest;
  }
}

string
substitute_italic_greek (string c) {
  hashmap<string,string>& h (italic_greek);
  if (N (h) == 0) {
    int start= 0x1d6e2;
    unicode_subst_back (start, 0x391, 25, h); // FIXME: attention to 0x3a2
    unicode_subst_back (start + 25, 0x2207, 1, h);
    unicode_subst_back (start + 26, 0x3b1, 25, h);
    unicode_subst_back (start + 51, 0x2202, 1, h);
    unicode_subst_back (start + 52, 0x3f5, 1, h);
    unicode_subst_back (start + 53, 0x3d1, 1, h);
    unicode_subst_back (start + 54, 0x3f0, 1, h);
    unicode_subst_back (start + 55, 0x3d5, 1, h);
    unicode_subst_back (start + 56, 0x3f1, 1, h);
    unicode_subst_back (start + 57, 0x3d6, 1, h);
  }
  if (!italic_greek->contains (c)) return "";
  return italic_greek[c];
}

string
substitute_upright_greek (string c) {
  if (!starts (c, "<up")) return "";
  if (starts (c, "<up-")) c= "<" * c (4, N(c));
  else if (starts (c, "<up")) c= "<" * c (3, N(c));
  if (!is_greek (c)) return "";
  return c;
}

string
substitute_upright (string c) {
  if (!starts (c, "<up-") || !ends (c, ">")) return "";
  if (N(c) == 6) return c (4, 5);
  return "<" * c (4, N(c));
}

string
substitute_italic (string c) {
  if (!starts (c, "<it-") || !ends (c, ">")) return "";
  if (N(c) == 6) return c (4, 5);
  return "<" * c (4, N(c));
}

/******************************************************************************
* Font sequences
******************************************************************************/

array<string>
trimmed_tokenize (string s, string sep) {
  return trim_spaces (tokenize (s, sep));
}

string
main_family (string f) {
  array<string> a= trimmed_tokenize (f, ",");
  for (int i=0; i<N(a); i++)
    if (N (trimmed_tokenize (a[i], "=")) <= 1)
      return a[i];
  if (N(a) == 0) return f;
  a= trimmed_tokenize (a[0], "=");
  if (N(a) <= 1) return f;
  return a[1];
}

string
get_unicode_range (int code) {
  if (code <= 0x7f) return "ascii";
  else if (code >= 0x80 && code <= 0x37f) return "latin";
  else if (code >= 0x380 && code <= 0x3ff) return "greek";
  else if (code >= 0x400 && code <= 0x4ff) return "cyrillic";
  else if (code >= 0x3000 && code <= 0x303f) return "cjk";
  else if (code >= 0x3400 && code <= 0x4dbf) return "cjk"; // extension A
  else if (code >= 0x4e00 && code <= 0x9fff) return "cjk";
  else if (code >= 0xf900 && code <= 0xfaff) return "cjk"; // compatibility
  else if (code >= 0xff00 && code <= 0xffef) return "cjk";
  else if (code >= 0x20000 && code <= 0x3134f) return "cjk"; // ext. B-G
  else if (code >= 0x3040 && code <= 0x309F) return "hiragana";
  else if (code >= 0x30a0 && code <= 0x30ff) return "katakana";
  else if (code >= 0x31f0 && code <= 0x31ff) return "katakana";
  else if (code >= 0xac00 && code <= 0xd7af) return "hangul";
  else if (code >= 0x1100 && code <= 0x11ff) return "hangul"; // jamo
  else if (code >= 0x3130 && code <= 0x318f) return "hangul";
  else if (code >= 0x2000 && code <= 0x23ff) return "mathsymbols";
  else if (code >= 0x2900 && code <= 0x2e7f) return "mathextra";
  else if (code >= 0x1d400 && code <= 0x1d7ff) return "mathletters";
  else return "";
}

string
get_unicode_range (string c) {
  string uc= strict_cork_to_utf8 (c);
  if (N(uc) == 0) return "";
  int pos= 0;
  int code= decode_from_utf8 (uc, pos);
  string range= get_unicode_range (code);
  if (pos == N(uc)) return range;
  return "";
}

bool
in_unicode_range (string c, string range) {
  string uc= strict_cork_to_utf8 (c);
  if (N(uc) == 0) return false;
  int pos= 0;
  int code= decode_from_utf8 (uc, pos);
  string got= get_unicode_range (code);
  if (range == got) return range != "";
  if (range == "cjk" &&
      (got == "hangul" || got == "hiragana" || got == "katakana")) return true;
    // There are actually two ranges (cjk/hangul) for Korean characters and
    // three ranges (cjk/hiragana/katakana) for Japanese characters
    // For example, on macOS, `sys-korean` is expanded to `cjk=Apple SD Gothic Neo,roman`,
    // assuming that `Apple SD Gothic Neo` is the default korean font on macOS
  if (range == "mathlarge" || range == "mathbigop")
    if (starts (c, "<big-") ||
        (code >= 0x220f && code <= 0x2211) ||
        (code >= 0x222b && code <= 0x2233) ||
        (code >= 0x22c0 && code <= 0x22c3) ||
        (code >= 0x2a00 && code <= 0x2a1c))
      return true;
  if (range == "mathlarge" || range == "mathrubber")
    if (starts (c, "<wide-") ||
        starts (c, "<large-") ||
        starts (c, "<left-") ||
        starts (c, "<mid-") ||
        starts (c, "<right-"))
      return true;
  return false;
}

/******************************************************************************
* Further character collections
******************************************************************************/

static hashmap<string,hashset<string> > char_collections;

static void
collection_insert (string name, string c) {
  if (c == "") return;
  if (!char_collections->contains (name))
    char_collections (name)= hashset<string> ();
  char_collections (name) -> insert (c);
  int code= get_utf8_code (c);
  if (code >= 0) {
    string uc= "<#" * upcase_all (as_hexadecimal (code)) * ">";
    if (uc != c) char_collections (name) -> insert (uc);
  }
}

static void
collection_inherit (string name, string base) {
  hashset<string> h= char_collections [base];
  iterator<string> it= iterate (h);
  while (it->busy ())
    collection_insert (name, it->next ());
}

static void
init_collections () {
  if (N(char_collections) > 0) return;
  for (char c='0'; c <= '9'; c++)
    collection_insert ("digit", string (c));
  for (char c='a'; c <= 'z'; c++) {
    collection_insert ("lowercase-latin", string (c));
    collection_insert ("lowercase-latin-bold", "<b-" * string (c) * ">");
  }
  for (char c='A'; c <= 'Z'; c++) {
    collection_insert ("uppercase-latin", string (c));
    collection_insert ("uppercase-latin-bold", "<b-" * string (c) * ">");
  }
  collection_inherit ("latin", "lowercase-latin");
  collection_inherit ("latin", "uppercase-latin");
  collection_inherit ("latin-bold", "lowercase-latin-bold");
  collection_inherit ("latin-bold", "uppercase-latin-bold");
  for (int code= 0x380; code <= 0x3ff; code++) {
    string uc= upcase_all ("<#" * as_hexadecimal (code) * ">");
    string gc= rewrite_math (uc);
    if (gc != uc) {
      string bgc= "<b-" * gc (1, N(gc));
      if (is_locase (gc[1])) {
        collection_insert ("lowercase-greek", gc);
        collection_insert ("lowercase-greek", substitute_italic_greek (gc));
        collection_insert ("lowercase-greek-bold", bgc);
      }
      if (is_upcase (gc[1])) {
        collection_insert ("uppercase-greek", gc);
        collection_insert ("uppercase-greek", substitute_italic_greek (gc));
        collection_insert ("uppercase-greek-bold", bgc);
      }
      collection_insert ("greek", gc);
      collection_insert ("greek", substitute_italic_greek (gc));
      collection_insert ("greek-bold", bgc);
    }
  }
  collection_inherit ("basic-letters", "digit");
  collection_inherit ("basic-letters", "latin");
  collection_inherit ("basic-letters", "latin-bold");
  collection_inherit ("basic-letters", "greek");
  collection_inherit ("basic-letters", "greek-bold");
}

static bool
in_collection (string c, string name) {
  init_collections ();
  return char_collections->contains (name) &&
         char_collections [name] -> contains (c);
}

/******************************************************************************
* Font substitutions
******************************************************************************/

string
tex_gyre_fix (string family, string series, string shape) {
  for (int i=N(family)-1; i>=0; i--)
    if (family[i] == ',')
      return family (0, i+1) *
             tex_gyre_fix (family (i+1, N(family)), series, shape);
  if (family == "bonum") family= "TeX Gyre Bonum";
  if (family == "pagella") family= "TeX Gyre Pagella";
  if (family == "schola") family= "TeX Gyre Schola";
  if (family == "termes") family= "TeX Gyre Termes";
  if (starts (family, "TeX Gyre")) {
    if (starts (family, "TeX Gyre Bonum") ||
        starts (family, "TeX Gyre Pagella") ||
        starts (family, "TeX Gyre Schola") ||
        starts (family, "TeX Gyre Termes")) {
      if (starts (shape, "math") && series == "medium") {
        if (!ends (family, " Math")) family= family * " Math";
      }
      else if (ends (family, " Math"))
        family= family (0, N(family) - 5);
    }
  }
  return family;
}

string
kepler_fix (string family, string series, string shape) {
  for (int i=N(family)-1; i>=0; i--)
    if (family[i] == ',')
      return family (0, i+1) *
             kepler_fix (family (i+1, N(family)), series, shape);
  if (starts (family, "Kepler")) {
    if (starts (shape, "math") && series == "medium") {
      if (!ends (family, " Math")) family= family * " Math";
    }
    else if (ends (family, " Math"))
      family= family (0, N(family) - 5);
  }
  return family;
}

string
stix_fix (string family, string series, string shape) {
  if (family == "stix") family= "Stix";
  if (starts (family, "Stix")) {
    if (starts (shape, "math") && series == "medium") {
      if (!ends (family, " Math")) family= family * " Math";
    }
    else if (ends (family, " Math"))
      family= family (0, N(family) - 5);
  }
  return family;
}

// Profiled OpenType math fonts: in math shapes a text family is replaced
// by its math companion when that font is installed, in text shapes a math
// family by its text companion. Sans serif and typewriter, in text as in
// math, are served by the companions the profile declares, since a math
// font has no sans or typewriter face of its own and a text master often
// has none either (Latin Modern Roman, TeX Gyre Pagella).
// A math font TeXmacs knows by name may be installed and yet be absent
// from the font database, which only holds what the shipped database
// records and what a scan of the disk found: the math fonts of a TeX
// distribution are the usual case. Selecting such a family would find no
// font at all and fall back on the nearest text face by feature distance,
// so add the file to the database of the home directory, once.
// The text companion may be just as absent, as New Computer Modern Sans is
// from a TeX distribution; a profile then names one of its files, and the
// directory of that file, which holds the other faces, is added.
static void
register_profiled_font (string math_family) {
  static hashset<string> done;
  if (done->contains (math_family)) return;
  done->insert (math_family);
  if (N (font_database_styles (math_family)) == 0) {
    string file= math_font_profile_attr (math_family, "file");
    url u= (file == ""? url_none (): tt_font_find (file));
    if (!is_none (u)) {
      cout << "TeXmacs] registering " << math_family
           << ", the math font of " << as_string (u) << "\n";
      font_database_extend_local (u);
    }
  }
  string text = math_font_profile_attr (math_family, "text");
  string tfile= math_font_profile_attr (math_family, "text-file");
  if (text != "" && tfile != "" && N (font_database_styles (text)) == 0) {
    url u= tt_font_find (tfile);
    if (!is_none (u)) {
      cout << "TeXmacs] registering " << text << ", the text fonts of "
           << as_string (head (u)) << "\n";
      font_database_extend_local (head (u));
    }
  }
}

// The profile of a math family, also when it is named by its master: in
// prog mode the shape is mathupright, and kepler_fix has then turned Kepler
// into Kepler Math, the master of the profile KpMath
static string
profile_family (string math_family) {
  if (N (math_font_profile (math_family)) > 0) return math_family;
  static hashmap<string,string> cache ("?");
  if (cache->contains (math_family)) return cache [math_family];
  string r= "";
  array<string> a= math_font_profile_families ();
  for (int i= 0; i < N(a) && r == ""; i++)
    if (font_database_master (a[i]) == math_family) r= a[i];
  cache (math_family)= r;
  return r;
}

// The companion a profile declares for a sans serif or typewriter variant;
// as in variant_features, the parts of a variant count separately, so that
// the variant rm-tt of prog mode (session inputs) is a typewriter one
static string
profile_variant_fix (string math_family, string variant, string item) {
  array<string> v= tokenize (variant, "-");
  string key= (contains (string ("tt"), v)? string ("mono"):
               (contains (string ("ss"), v)? string ("sans"): string ("")));
  if (key == "") return item;
  string prof= profile_family (math_family);
  if (prof == "") return item;
  // the companion may be a list of alternatives, the first installed wins
  array<string> comps= trimmed_tokenize (math_font_profile_attr (prof, key), ",");
  for (int i= 0; i < N(comps); i++)
    if (comps[i] != "" && N (font_database_styles (comps[i])) > 0)
      return comps[i];
  return item;
}

string
profile_fix (string family, string variant, string series, string shape) {
  (void) series;
  array<string> a= trimmed_tokenize (family, ","), r;
  for (int i= 0; i < N(a); i++) {
    string item= a[i];
    if (!occurs ("=", item)) {
      // the name may be that of a math font, in text as well as in math:
      // the companion a profile declares is the math font itself when the
      // family has no text face of its own, as Concrete Math and Euler
      // Math have none
      register_profiled_font (item);
      string m= math_family_for_text (item);
      bool has_math=
        m != "" && tt_font_exists (math_font_profile_attr (m, "file"));
      if (has_math) register_profiled_font (m);
      if (starts (shape, "math")) {
        if (has_math) item= m;
        item= profile_variant_fix (item, variant, item);
        // the font selection is driven by masters, and a profile names a
        // family when the two differ ("KpMath" belongs to "Kepler Math")
        string mst= font_database_master (item);
        if (mst != "") item= mst;
      }
      else {
        string t= text_family_for_math (item);
        if (t != "" && t != item) {
          item= profile_variant_fix (item, variant, t);
        }
        else if (has_math) item= profile_variant_fix (m, variant, item);
        // a text font without mathematics may have a profile with its
        // companions only, as the Palatino of macOS
        else item= profile_variant_fix (item, variant, item);
        string mst= font_database_master (item);
        if (mst != "") item= mst;
      }
    }
    r << item;
  }
  return recompose (r, ",");
}

/******************************************************************************
* Rubber characters of one font in the sizes of another one
******************************************************************************/

// The numbered sizes <name-N> of a rubber character mean other heights in
// every rubber font. This font draws the sizes which another rubber font
// builds from pieces with the glyphs of a font with a MATH table instead:
// the tallest variant or assembly of that font which is not taller than
// the construction of the same number. The search of the typesetter
// through the sizes then stops at the same number as with the other font
// or at a later one, never before a size which that font has as a glyph.
struct fitted_rubber_font_rep: font_rep {
  font own;  // the font which draws
  font ref;  // the font which says how tall a size is
  hashmap<string,string> cache;

  fitted_rubber_font_rep (string name, font own, font ref);
  string fit (string s);

  bool   supports (string c);
  void   get_extents (string s, metric& ex);
  void   get_xpositions (string s, SI* xpos);
  void   get_xpositions (string s, SI* xpos, SI xk);
  void   draw_fixed (renderer ren, string s, SI x, SI y);
  void   draw_fixed (renderer ren, string s, SI x, SI y, SI xk);
  font   magnify (double zoomx, double zoomy);
  glyph  get_glyph (string s);
  int    index_glyph (string s, font_metric& fnm, font_glyphs& fng);
  double get_left_slope  (string s);
  double get_right_slope (string s);
  SI     get_left_correction  (string s);
  SI     get_right_correction (string s);
  SI     get_lsub_correction  (string s);
  SI     get_lsup_correction  (string s);
  SI     get_rsub_correction  (string s);
  SI     get_rsup_correction  (string s);
  SI     get_wide_correction  (string s, int mode);
};

fitted_rubber_font_rep::fitted_rubber_font_rep (string name, font own2,
                                                font ref2):
  font_rep (name, ref2), own (own2), ref (ref2), cache ("")
{
  this->copy_math_pars (ref);
}

string
fitted_rubber_font_rep::fit (string s) {
  if (cache->contains (s)) return cache[s];
  string r= "";
  int pos= search_backwards ("-", N(s), s);
  if (pos > 0 && ends (s, ">") && is_int (s (pos+1, N(s)-1)) &&
      ref->supports (s) && poor_rubber_constructs (ref, s)) {
    metric ex;
    ref->get_extents (s, ex);
    SI h  = ex->y2 - ex->y1;
    SI tol= own->wfn / 100;
    // an assembly made to measure, when the parts can be that short
    string v;
    if (own->get_rubber_variant (s (0, pos) * ">", h, v) &&
        own->supports (v)) {
      own->get_extents (v, ex);
      if (ex->y2 - ex->y1 <= h + tol) r= v;
    }
    // or else the tallest of the numbered sizes below
    for (int i= 0; r == "" && i < 128; i++) {
      string t= s (0, pos+1) * as_string (i) * ">";
      if (!own->supports (t)) break;
      own->get_extents (t, ex);
      if (ex->y2 - ex->y1 > h + tol) {
        if (i > 0) r= s (0, pos+1) * as_string (i-1) * ">";
        break;
      }
    }
  }
  cache (s)= r;
  return r;
}

bool
fitted_rubber_font_rep::supports (string s) {
  return fit (s) != "";
}

void
fitted_rubber_font_rep::get_extents (string s, metric& ex) {
  own->get_extents (fit (s), ex);
}

void
fitted_rubber_font_rep::get_xpositions (string s, SI* xpos) {
  font_rep::get_xpositions (s, xpos);
}

void
fitted_rubber_font_rep::get_xpositions (string s, SI* xpos, SI xk) {
  font_rep::get_xpositions (s, xpos, xk);
}

void
fitted_rubber_font_rep::draw_fixed (renderer ren, string s, SI x, SI y) {
  own->draw_fixed (ren, fit (s), x, y);
}

void
fitted_rubber_font_rep::draw_fixed (renderer ren, string s, SI x, SI y,
                                    SI xk) {
  own->draw_fixed (ren, fit (s), x, y, xk);
}

font fitted_rubber_font (font own, font ref);

font
fitted_rubber_font_rep::magnify (double zoomx, double zoomy) {
  return fitted_rubber_font (own->magnify (zoomx, zoomy),
                             ref->magnify (zoomx, zoomy));
}

glyph
fitted_rubber_font_rep::get_glyph (string s) {
  return own->get_glyph (fit (s));
}

int
fitted_rubber_font_rep::index_glyph (string s, font_metric& fnm,
                                     font_glyphs& fng) {
  return own->index_glyph (fit (s), fnm, fng);
}

double fitted_rubber_font_rep::get_left_slope (string s) {
  return own->get_left_slope (fit (s)); }
double fitted_rubber_font_rep::get_right_slope (string s) {
  return own->get_right_slope (fit (s)); }
SI fitted_rubber_font_rep::get_left_correction (string s) {
  return own->get_left_correction (fit (s)); }
SI fitted_rubber_font_rep::get_right_correction (string s) {
  return own->get_right_correction (fit (s)); }
SI fitted_rubber_font_rep::get_lsub_correction (string s) {
  return own->get_lsub_correction (fit (s)); }
SI fitted_rubber_font_rep::get_lsup_correction (string s) {
  return own->get_lsup_correction (fit (s)); }
SI fitted_rubber_font_rep::get_rsub_correction (string s) {
  return own->get_rsub_correction (fit (s)); }
SI fitted_rubber_font_rep::get_rsup_correction (string s) {
  return own->get_rsup_correction (fit (s)); }
SI fitted_rubber_font_rep::get_wide_correction (string s, int mode) {
  return own->get_wide_correction (fit (s), mode); }

font
fitted_rubber_font (font own, font ref) {
  string name= "fitted[" * own->res_name * "," * ref->res_name * "]";
  return make (font, name,
               tm_new<fitted_rubber_font_rep> (name, own, ref));
}

string
math_fix (string family, string series, string shape) {
  if (starts (shape, "math")) {
    array<string> a= trimmed_tokenize (family, ","), r;
    for (int i=0; i<N(a); i++) {
      array<string> b= trimmed_tokenize (a[i], "=");
      if (N(b) == 2) {
        array<string> c= trimmed_tokenize (b[0], " ");
        if (contains (string ("math"), c)) {
          for (int j=0; j<N(c); j++)
            if (c[j] == "math") {
              c= append (range (c, 0, j), range (c, j+1, N(c)));
              break;
            }
          string conds = recompose (c, " ");
          string base  = tex_gyre_fix (b[1], series, shape);
          base= kepler_fix (base, series, shape);
          //base= stix_fix (base, series, shape);
          string mathfn= (N(c)==0? base: conds * "=" * base);
          r << mathfn;
        }
        else r << a[i];
      }
      else r << a[i];
    }
    family= recompose (r, ",");
  }
  return family;
}

/******************************************************************************
* The smart font class
******************************************************************************/

typedef int int_vector[256];
typedef hashmap<string,int> int_table;

struct smart_font_rep: font_rep {
  string mfam;
  string family;
  string variant;
  string series;
  string shape;
  string rshape;
  int    sz;
  int    hdpi;
  int    dpi;
  int    math_kind;
  int    italic_nr;
  bool   ot_math;    // the main font is an OpenType math font without
                     // hand-tuned customizations: letters and Greek come
                     // from its own math alphabets

  array<font> fn;
  smart_map   sm;

  // OpenType features: each one replaces glyphs inside the subfont which
  // draws them, after the string has been split among the subfonts
  font          base_fn;   // the fonts this one was made from
  font          err_fn;
  string        plain;     // name of the same font without features
  array<string> feat_tags;
  array<int>    feat_alts;
  array<font>   ffn;       // the subfonts with the features applied
  font   sub (int nr);
  array<int>  origins; // debug switch "fonts": where each subfont comes from

  smart_font_rep (string name, font base_fn, font err_fn,
                  string family, string variant,
                  string series, string shape, int sz, int hdpi, int vdpi);
  font   adjust_subfont (font fn);
  font   get_math_font (string fam, string var, string ser, string sh);
  font   get_cyrillic_font (string fam, string var, string ser, string sh);
  font   get_greek_font (string fam, string var, string ser, string sh);

  void   advance (string s, int& pos, string& r, int& nr);
  int    resolve (string c, string fam, int attempt);
  bool   is_italic_prime (string c);
  int    resolve_rubber (string c, string fam, int attempt);
  int    resolve_shipped_math (string c);
  int    resolve_math_big (string c);
  int    emoji_font ();
  int    resolve_emoji (string c);
  int    emoji_before_selector (string s, int pos, int end, int next);
  int    resolve (string c);
  void   initialize_font (int nr);
  int    adjusted_dpi (string fam, string var, string ser, string sh, int att);

  font make_rubber_font (font base);
  int  rubber_subfont (string s);
  bool get_rubber_variant (string s, SI height, string& r);
  bool is_extended_shape (string s);
  bool get_wide_variant (string s, SI width, string& r);
  bool get_top_accent (string s, SI& x);
  bool get_feature_variant (string s, string feature, int alt, string& r);

  bool   supports (string c);
  void   get_extents (string s, metric& ex);
  void   get_xpositions (string s, SI* xpos);
  void   get_xpositions (string s, SI* xpos, SI xk);
  void   draw_fixed (renderer ren, string s, SI x, SI y);
  void   draw_fixed (renderer ren, string s, SI x, SI y, SI xk);
  int    debug_origin (int nr);
  void   debug_draw (renderer ren, int nr, string r, SI x, SI y, SI xk);
  tree   debug_info (string s, int pos);
  font   magnify (double zoomx, double zoomy);
  void   advance_glyph (string s, int& pos, bool ligf);
  glyph  get_glyph (string s);
  int    index_glyph (string s, font_metric& fnm, font_glyphs& fng);
  double get_left_slope  (string s);
  double get_right_slope (string s);
  SI     get_left_correction  (string s);
  SI     get_right_correction (string s);
  SI     get_lsub_correction  (string s);
  SI     get_lsup_correction  (string s);
  SI     get_rsub_correction  (string s);
  SI     get_rsup_correction  (string s);
  SI     get_lsub_correction_at (string s, SI h);
  SI     get_lsup_correction_at (string s, SI h);
  SI     get_rsub_correction_at (string s, SI h);
  SI     get_rsup_correction_at (string s, SI h);
  SI     get_wide_correction  (string s, int mode);
};

smart_font_rep::smart_font_rep (
  string name, font base_fn2, font err_fn2, string family2, string variant2,
  string series2, string shape2, int sz2, int hdpi2, int vdpi2):
    font_rep (name, base_fn2), mfam (main_family (family2)),
    family (family2), variant (variant2),
    series (series2), shape (shape2), rshape (shape2),
    sz (sz2), hdpi (hdpi2), dpi (vdpi2),
    math_kind (0), italic_nr (-1),
    // the letters come from the math font when it has them: a text font
    // may carry a MATH table without the mathematical alphabets
    ot_math (!is_nil (base_fn2) && base_fn2->math_type == MATH_TYPE_OPENTYPE &&
             math_font_profile_attr (main_family (family2), "letters") != "text" &&
             base_fn2->supports ("<#1D44E>")),
    fn (2), sm (get_smart_map (tuple (family2 * hand_tuned_suffix (),
                                      variant2, series2, shape2))),
    base_fn (base_fn2), err_fn (err_fn2), plain (name)
{
  fn[SUBFONT_MAIN ]= adjust_subfont (base_fn);
  fn[SUBFONT_ERROR]= adjust_subfont (err_fn);
  this->copy_math_pars (base_fn);
  if (shape == "mathitalic" || shape == "mathupright" || shape == "mathshape") {
    if (is_math_family (mfam)) {
      rshape= "right";
      if (shape == "mathupright")
        this->copy_math_pars (base_fn);
      else {
        tree key= tuple ("math", mfam, variant, series, rshape);
        int nr= sm->add_font (key, REWRITE_MATH);
        initialize_font (nr);
        this->copy_math_pars (fn[nr]);
        fn[SUBFONT_MAIN]= fn[nr];
      }
    }
    else {
      math_kind= 1;
      if (shape == "mathupright") math_kind= 2;
      if (shape == "mathshape") math_kind= 3;
      rshape= "right";
      if (math_kind == 2)
        this->copy_math_pars (base_fn);
      else if (ot_math && math_kind == 1) {
        // letters from the math italic alphabet of the math font itself
        italic_nr= sm->add_font (tuple ("ot-italic"), REWRITE_MATH_ITALIC);
        initialize_font (italic_nr);
        this->copy_math_pars (fn[italic_nr]);
      }
      else {
        italic_nr= sm->add_font (tuple ("fast-italic"), REWRITE_NONE);
        initialize_font (italic_nr);
        this->copy_math_pars (fn[italic_nr]);
      }
      (void) sm->add_font (tuple ("special"), REWRITE_SPECIAL);
      (void) sm->add_font (tuple ("emu-bracket"), REWRITE_EMULATE);
      (void) sm->add_font (tuple ("other"), REWRITE_NONE);
      (void) sm->add_font (tuple ("regular"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("bold-math"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("italic-math"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("bold-italic-math"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("cal"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("bold-cal"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("frak"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("bold-frak"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("bbb"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("tt"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("ss"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("bold-ss"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("italic-ss"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("bold-italic-ss"), REWRITE_LETTERS);
      (void) sm->add_font (tuple ("italic-roman"), REWRITE_NONE);
    }
  }
}

font
smart_font_rep::sub (int nr) {
  if (N(feat_tags) == 0) return fn[nr];
  while (N(ffn) <= nr) ffn << font ();
  if (is_nil (ffn[nr])) {
    font f= fn[nr];
    for (int i= 0; i < N(feat_tags); i++)
      f= feature_font (f, feat_tags[i], feat_alts[i]);
    ffn[nr]= f;
  }
  return ffn[nr];
}

font
smart_feature_font (font base, string feature, int alt) {
  smart_font_rep* sf= dynamic_cast<smart_font_rep*> (base.rep);
  if (sf == NULL) return font ();
  string name= base->res_name * "#" * feature * as_string (alt);
  if (font::instances->contains (name)) return font (name);
  smart_font_rep* r=
    tm_new<smart_font_rep> (name, sf->base_fn, sf->err_fn, sf->family,
                            sf->variant, sf->series, sf->shape,
                            sf->sz, sf->hdpi, sf->dpi);
  r->plain    = sf->plain;
  r->feat_tags= copy (sf->feat_tags);
  r->feat_alts= copy (sf->feat_alts);
  r->feat_tags << feature;
  r->feat_alts << alt;
  return font (r);
}

font
smart_font_rep::adjust_subfont (font fn) {
  if (hdpi == dpi) return fn;
  double zoomx= ((double) hdpi) / ((double) dpi);
  return fn->magnify (zoomx, 1.0);
}

/******************************************************************************
* Fonts for backward compatibility
******************************************************************************/

font
smart_font_rep::get_math_font (string fam, string var, string ser, string sh) {
  find_closest (fam, var, ser, sh);
  string mvar= "mr";
  if (var == "ss") mvar= "ms";
  if (var == "tt") mvar= "mt";
  return find_font (fam, mvar, ser, "", sz, dpi);
}

font
smart_font_rep::get_cyrillic_font (string fam, string var, string ser, string sh) {
  find_closest (fam, var, ser, sh);
  return find_font ("cyrillic", var, ser, sh, sz, dpi);
}

font
smart_font_rep::get_greek_font (string fam, string var, string ser, string sh) {
  find_closest (fam, var, ser, sh);
  return find_font ("greek", var, ser, sh, sz, dpi);
}

static string
rewrite_math (string s) {
  string r;
  int i= 0, n= N(s);
  while (i < n) {
    int start= i;
    tm_char_forwards (s, i);
    if (s[start] == '<' && start+1 < n && s[start+1] == '#' && s[i-1] == '>')
      r << utf8_to_cork (strict_cork_to_utf8 (s (start, i)));
    else r << s (start, i);
  }
  return r;
}

static string
rewrite_letters (string s) {
  init_unicode_substitution ();
  string r;
  int i= 0, n= N(s);
  while (i < n) {
    int start= i;
    tm_char_forwards (s, i);
    string ss= s (start, i);
    if (substitution_char->contains (ss)) r << substitution_char[ss];
    else r << ss;
  }
  return r;
}

static string
rewrite (string s, int kind) {
  switch (kind) {
  case REWRITE_NONE:
    return s;
  case REWRITE_MATH:
    return rewrite_math (s);
  case REWRITE_CYRILLIC:
    return code_point_to_cyrillic_subset_in_t2a (s);
  case REWRITE_LETTERS:
    return rewrite_letters (s);
  case REWRITE_SPECIAL:
    return special_table [s];
  case REWRITE_EMULATE:
    return (N(s) <= 1? s: string ("<emu-") * s(1, N(s)));
  case REWRITE_POOR_BBB:
    return s (N(s)-2, N(s)-1);
  case REWRITE_ITALIC_GREEK:
    return substitute_italic_greek (s);
  case REWRITE_UPRIGHT_GREEK:
    return substitute_upright_greek (s);
  case REWRITE_UPRIGHT:
    return substitute_upright (s);
  case REWRITE_ITALIC:
    return substitute_italic (s);
  case REWRITE_IGNORE:
    return "";
  case REWRITE_MATH_ITALIC:
    return substitute_math_italic (s);
  case REWRITE_CORK:
    return utf8_to_cork (strict_cork_to_utf8 (s));
  case REWRITE_EMOJI:
    return emoji_to_code_points (s);
  default:
    return s;
  }
}

/******************************************************************************
* Smart font resolution
******************************************************************************/

void
smart_font_rep::advance (string s, int& pos, string& r, int& nr) {
  int* chv= sm->chv;
  hashmap<string,int>& cht (sm->cht);
  int count= 0;
  int start= pos;
  nr= -1;
  while (pos < N(s)) {
    if (s[pos] != '<') {
      int c= (int) (unsigned char) s[pos];
      int next= chv[c];
      if (math_kind != 0 && math_kind != 2 && is_alpha (c) &&
          (pos == 0 || !is_alpha (s[pos-1])) &&
          (pos+1 == N(s) || !is_alpha (s[pos+1])))
        next= italic_nr;
      else if (chv[c] == -1) next= resolve (s (pos, pos+1));
      next= emoji_before_selector (s, pos, pos+1, next); // keycaps
      if (count == 1 && nr != -1 && next == nr) {
        // NOTE: rewrite strings like --- character by character if necessary
        if (sm->fn_rewr[nr] == REWRITE_SPECIAL) break;
      }
      if (next == nr) pos++;
      else if (nr == -1) { pos++; nr= next; }
      else break;
    }
    else {
      int end= pos;
      tm_char_forwards (s, end);
      int next= cht[s (pos, end)];
      if (next == -1) next= resolve (s (pos, end));
      next= emoji_before_selector (s, pos, end, next);
      if (count == 1 && nr != -1 && next == nr &&
          !is_tuple (sm->fn_spec[nr], "shipped-emoji") &&
          !is_tuple (sm->fn_spec[nr], "emoji-name")) {
        // (the emoji font draws the bases of keycaps only with the rest)
        if (N(fn) <= nr || is_nil (fn[nr])) initialize_font (nr);
        if (!fn[nr]->supports (s (start, end))) break;
        pos= end;
      }
      else if (next == nr) pos= end;
      else if (nr == -1) { pos= end; nr= next; }
      else break;
    }
    count++;
  }
  r= s (start, pos);
  if (nr < 0) return;
  if (N(fn) <= nr || is_nil (fn[nr])) initialize_font (nr);
  if (sm->fn_rewr[nr] != REWRITE_NONE)
    r= rewrite (r, sm->fn_rewr[nr]);
  //cout << "Got " << r << " in " << fn[nr]->res_name << "\n";
}

bool
is_italic_font (string master) {
  return contains (string ("italic"), master_features (master));
}

// The math font which comes with TeXmacs and has the most symbols. Taking
// a symbol from it rather than from the fonts found on the system keeps a
// document the same everywhere, as an emulation does.
#define SHIPPED_MATH_FONT "STIXTwoMath-Regular"

// The emoji font which comes with TeXmacs: a color font (COLR), whose emoji
// look the same on every platform, and whose ligatures make one picture of
// a sequence (a family, a flag, a skin tone)
#define SHIPPED_EMOJI_FONT "TwemojiMozilla"

// The emoji font: the shipped one (the preference "emoji font" at
// "default"), the one of the system ("system": Apple Color Emoji, Segoe UI
// Emoji, Noto Color Emoji), or a font by the name of its file; the shipped
// one when the font asked for is not there. It is read when a font is
// made: a change shows in the documents opened afterwards.
static string
emoji_font_name () {
  string pref= get_user_preference ("emoji font", "default");
  if (pref == "system") {
    const char* names[]= { "Apple Color Emoji", "seguiemj",
                           "NotoColorEmoji", "Noto Color Emoji" };
    for (int i= 0; i < 4; i++)
      if (tt_font_exists (names[i])) return names[i];
  }
  else if (pref != "default" && pref != "" && tt_font_exists (pref))
    return pref;
  return SHIPPED_EMOJI_FONT;
}

// The emoji font, for the texts which are not typeset by a smart font (the
// widgets of Vue): it draws code points, not the names of the emoji
font
get_emoji_font (int sz, int dpi) {
  string name= emoji_font_name ();
  if (!tt_font_exists (name)) return font ();
  return unicode_font (name, sz, dpi);
}

// The code point of c when it is one, -1 otherwise
static int
single_code (string c) {
  if (N(c) < 4 || c[0] != '<' || c[1] != '#') return -1;
  string uc= strict_cork_to_utf8 (c);
  if (N(uc) == 0) return -1;
  int pos= 0;
  int code= decode_from_utf8 (uc, pos);
  return (pos == N(uc))? code: -1;
}

// The characters which are emoji by default (the property
// Emoji_Presentation of Unicode); the others (like U+2764, the heart) are
// emoji only when followed by U+FE0F
static bool
is_emoji_presentation (int c) {
  if (c < 0x231a) return false;
  if (c >= 0x1f000) {
    if (c >= 0x1f1e6 && c <= 0x1f1ff) return true;   // regional indicators
    if (c >= 0x1f300 && c <= 0x1f64f) return true;   // pictographs, smileys
    if (c >= 0x1f680 && c <= 0x1f6ff) return true;   // transport and map
    if (c >= 0x1f7e0 && c <= 0x1f7eb) return true;   // colored circles
    if (c >= 0x1f90c && c <= 0x1f9ff) return true;   // supplemental
    if (c >= 0x1fa70 && c <= 0x1faff) return true;   // extended-A
    return c == 0x1f004 || c == 0x1f0cf || c == 0x1f18e ||
           (c >= 0x1f191 && c <= 0x1f19a) || c == 0x1f201 || c == 0x1f21a ||
           c == 0x1f22f || (c >= 0x1f232 && c <= 0x1f236) ||
           (c >= 0x1f238 && c <= 0x1f23a) || (c >= 0x1f250 && c <= 0x1f251);
  }
  if (c > 0x2b55) return false;
  return c == 0x231a || c == 0x231b || (c >= 0x23e9 && c <= 0x23ec) ||
         c == 0x23f0 || c == 0x23f3 || c == 0x25fd || c == 0x25fe ||
         c == 0x2614 || c == 0x2615 || (c >= 0x2648 && c <= 0x2653) ||
         c == 0x267f || c == 0x2693 || c == 0x26a1 || c == 0x26aa ||
         c == 0x26ab || c == 0x26bd || c == 0x26be || c == 0x26c4 ||
         c == 0x26c5 || c == 0x26ce || c == 0x26d4 || c == 0x26ea ||
         c == 0x26f2 || c == 0x26f3 || c == 0x26f5 || c == 0x26fa ||
         c == 0x26fd || c == 0x2705 || c == 0x270a || c == 0x270b ||
         c == 0x2728 || c == 0x274c || c == 0x274e ||
         (c >= 0x2753 && c <= 0x2755) || c == 0x2757 ||
         (c >= 0x2795 && c <= 0x2797) || c == 0x27b0 || c == 0x27bf ||
         c == 0x2b1b || c == 0x2b1c || c == 0x2b50 || c == 0x2b55;
}

// The characters which modify the emoji before them: the variation
// selectors, the zero width joiner, the keycap and the tags (of the flags
// of regions)
static bool
is_emoji_mark (int c) {
  return (c >= 0xfe00 && c <= 0xfe0f) || c == 0x200d || c == 0x20e3 ||
         (c >= 0xe0020 && c <= 0xe007f);
}

static bool
has_math_table (font f) {
  return f->math_type == MATH_TYPE_OPENTYPE ||
         f->math_type == MATH_TYPE_TEX_GYRE;
}

int
smart_font_rep::resolve (string c, string fam, int attempt) {
  //cout << "Resolve " << c << " in " << fam << ", attempt " << attempt << "\n";
  array<string> a= trimmed_tokenize (fam, "=");
  // the variant of a font chosen for the CJK range of a family such as
  // cjk=Hiragino Kaku Gothic ProN,roman: a CJK variant, so that its
  // characters keep their size (see adjusted_dpi)
  string cvar= variant;
  if (N(a) >= 2) {
    array<string> given= logical_font (family, variant, series, rshape);
    fam= a[1];
    array<string> b= tokenize (a[0], " ");
    for (int i=0; i<N(b); i++) {
      if (b[i] == "") continue;
      bool ok= false;
      array<string> v= tokenize (b[i], "|");
      for (int j=0; j<N(v); j++) {
        string wanted= locase_all (v[j]);
        if (wanted == "") ok= true;
        else if (contains (wanted, given)) ok= true;
        else if (in_unicode_range (c, wanted)) {
          ok= true;
          string r= get_unicode_range (c);
          if (r == "hiragana" || r == "katakana") r= "cjk";
          if (wanted == "cjk" || wanted == "hangul" ||
              wanted == "hiragana" || wanted == "katakana")
            if (r == "cjk" || r == "hangul")
              cvar= (variant == "rm"? r: variant * "-" * r);
        }
        else if (wanted == substitute_math_letter (c, 2)) ok= true;
        else if (wanted == c) ok= true;
        else if (in_collection (c, wanted)) ok= true;
        else if (N(wanted) > 1 && wanted[0] == '!' &&
                 !in_collection (c, wanted (1, N(wanted)))) ok= true;
        else {
          array<string> w= tokenize (v[j], ":");
          if (N(w) == 1) w << w[0];
          if (N(w) == 2) {
            int code = get_utf8_code (c);
            int start= get_utf8_code (w[0]);
            int end  = get_utf8_code (w[1]);
            if (code != -1 && code >= start && code <= end) ok= true;
          }
        }
      }
      if (!ok) return -1;
    }
    fam= tex_gyre_fix (fam, series, shape);
    fam= kepler_fix (fam, series, shape);
    //fam= stix_fix (fam, series, shape);

    if (math_kind != 0 && shape == "mathitalic" &&
        (get_unicode_range (c) == "greek" ||
         (starts (c, "<b-") && ends (c, ">")) ||
         c == "<imath>" || c == "<jmath>" || c == "<ell>")) {
      font cfn= smart_font_bis (fam, variant, series, shape, sz, hdpi, dpi);
      if (cfn->supports (c)) {
        tree key= tuple ("subfont", fam);
        int nr= sm->add_font (key, REWRITE_NONE);
        initialize_font (nr);
        return sm->add_char (key, c);
      }
    }
  }

  if (N(c) == 1 && is_alpha (c[0]) && ends (fam, " Math") && shape == "italic")
    if (starts (fam, "TeX Gyre ") || starts (fam, "Stix ")) {
      fam= fam (0, N(fam) - 5);
      if (fam == "Stix Two") fam= "Stix Two Text";
    }
  
  if (attempt == 1) {
    bool ok= true;
    if (fam == "cal" || fam == "cal*" ||
        fam == "Bbb" || fam == "Bbb****")
      ok= ok && is_alpha (c) && upcase_all (c) == c;
    if (fam == "cal**" || fam == "Bbb*")
      ok= ok && is_alpha (c);
    if (!ok) return -1;

    if (fam == mfam) {
      if (fn[SUBFONT_MAIN]->supports (c))
        return sm->add_char (tuple ("main"), c);
    }
    else {
      font cfn= closest_font (fam, cvar, series, rshape, sz, dpi, 1);
      if (cfn->supports (c)) {
        tree key= tuple (fam, cvar, series, rshape, "1");
        int nr= sm->add_font (key, REWRITE_NONE);
        initialize_font (nr);
        return sm->add_char (key, c);
      }
    }

    if (fam == "roman" && get_unicode_range (c) == "greek") {
      tree key= tuple ("greek", fam, variant, series, rshape);
      int nr= sm->add_font (key, REWRITE_NONE);
      initialize_font (nr);
      return sm->add_char (key, c);
    }
    if (is_math_family (fam)) {
      tree key= tuple ("math", fam, variant, series, rshape);
      int nr= sm->add_font (key, REWRITE_MATH);
      initialize_font (nr);
      if (fn[nr]->supports (rewrite (c, REWRITE_MATH)))
        return sm->add_char (key, c);
    }
    if ((fam == "roman" || fam == "cyrillic") && N(c) > 1) {
      tree key= tuple ("cyrillic", fam, variant, series, rshape);
      int nr= sm->add_font (key, REWRITE_CYRILLIC);
      initialize_font (nr);
      if (fn[nr]->supports (rewrite (c, REWRITE_CYRILLIC)))
        return sm->add_char (key, c);
    }
    if (c == "<#3000>") {
      tree key= tuple ("ignore");
      int nr= sm->add_font (key, REWRITE_IGNORE);
      initialize_font (nr);
      return sm->add_char (key, c);
    }
    if (N(c) == 7 && starts (c, "<bbb-") && !occurs ("TeX Gyre", mfam)) {
      font cfn= closest_font (fam, variant, series, rshape, sz, dpi, 1);
      if (cfn->supports (c (N(c)-2, N(c)-1))) {
        array<string> lfn= logical_font (fam, variant, series, rshape);
        lfn= apply_substitutions (lfn);
        array<string> pfn= search_font (lfn, 1);
        array<string> ch = font_database_characteristics (pfn[0], pfn[1]);
        double rat= ((double) cfn->yx) / ((double) cfn->wfn);
        double hw = rat * get_up_pen_width (ch);
        double vw = rat * get_up_pen_height (ch);
        double lw = ((double) cfn->wline) / ((double) cfn->wfn);
        hw= max (hw, 0.25 * lw);
        vw= max (vw, 0.25 * lw);
        tree key= tuple ("poor-bbb", as_string (hw), as_string (vw));
        int nr= sm->add_font (key, REWRITE_POOR_BBB);
        initialize_font (nr);
        return sm->add_char (key, c);
      }
    }
    if (starts (c, "<it-") && ends (c, ">")) {
      tree key= tuple ("it");
      int nr= sm->add_font (key, REWRITE_ITALIC);
      initialize_font (nr);
      return sm->add_char (key, c);
    }
    if (fam == mfam && !is_italic_font (mfam)) {
      array<string> emu_names= emu_font_names ();
      for (int i=0; i<N(emu_names); i++)
        if (virtually_defined (c, emu_names[i])) {
          tree key= tuple ("emulate", emu_names[i]);
          int nr= sm->add_font (key, REWRITE_NONE);
          initialize_font (nr);
          if (fn[nr]->supports (c)) {
            // an emulation which a PDF can only hold as a bitmap gives way
            // to the glyph of the math font shipped with TeXmacs
            if (has_math_table (fn[SUBFONT_MAIN]) &&
                !virtual_font_draws_vectors (fn[nr], c)) {
              int alt= resolve_shipped_math (c);
              if (alt >= 0) return alt;
            }
            // and so does an emulated big operator, to the operator of
            // a font which has it in a MATH table
            if (starts (c, "<big-") && !fn[SUBFONT_MAIN]->ot_math &&
                !virtual_font_draws_vectors (fn[nr], c)) {
              int alt= resolve_math_big (c);
              if (alt >= 0) return alt;
            }
            return sm->add_char (key, c);
          }
        }
    }
  }

  if (attempt > 1) {
    string range= get_unicode_range (c);
    int a= attempt - 1;
    if (range == "hiragana" || range == "katakana") {
      // No font is described by its kana in the font database: kana are
      // searched in the fonts with CJK characters, first in the Japanese
      // font of the system, so that they do not come from a Chinese font
      range= "cjk";
      string jfam= default_japanese_font_name ();
      if (a == 1 && jfam != "roman" && jfam != fam) {
        string v= (variant == "rm"? range: variant * "-" * range);
        font cfn= closest_font (jfam, v, series, rshape, sz, dpi, 1);
        if (cfn->supports (c)) {
          tree key= tuple (jfam, v, series, rshape, "1");
          int nr= sm->add_font (key, REWRITE_NONE);
          initialize_font (nr);
          return sm->add_char (key, c);
        }
      }
    }
    string v;
    if (range == "") v= variant;
    else if (variant == "rm") v= range;
    else v= variant * "-" * range;
    font cfn= closest_font (fam, v, series, rshape, sz, dpi, a);
    //cout << "Trying " << c << " in " << cfn->res_name << "\n";
    if (cfn->supports (c)) {
      tree key= tuple (fam, v, series, rshape, as_string (a));
      int nr= sm->add_font (key, REWRITE_NONE);
      initialize_font (nr);
      return sm->add_char (key, c);
    }
  }

  return -1;
}

int
smart_font_rep::emoji_font () {
  if (!tt_font_exists (emoji_font_name ())) return -1;
  // (its texts may have emoji by their names, which it draws as their code
  // points: a family whose people come by their names and whose joiners
  // come as code points is one ligature)
  tree key= tuple ("shipped-emoji");
  int nr= sm->add_font (key, REWRITE_EMOJI);
  initialize_font (nr);
  return nr;
}

int
smart_font_rep::resolve_emoji (string c) {
  int nr= emoji_font ();
  if (nr < 0) return -1;
  // the marks are not drawn on their own (supports says no to them): the
  // ligatures of the font take them with the emoji before them
  if (is_emoji_mark (single_code (c)) || fn[nr]->supports (c))
    return sm->add_char (tuple ("shipped-emoji"), c);
  // an emoji which the font of the system has not (the regional indicators
  // alone, a newer emoji): from the shipped font
  if (emoji_font_name () == SHIPPED_EMOJI_FONT ||
      !tt_font_exists (SHIPPED_EMOJI_FONT)) return -1;
  tree key= tuple ("shipped-emoji", "shipped");
  int snr= sm->add_font (key, REWRITE_EMOJI);
  initialize_font (snr);
  if (!fn[snr]->supports (c)) return -1;
  return sm->add_char (key, c);
}

// A character followed by U+FE0F (the variation selector which asks for an
// emoji) goes into the emoji font, with the selector, if that font has it
int
smart_font_rep::emoji_before_selector (string s, int pos, int end,
                                       int next) {
  if (end + 7 > N(s) || s[end] != '<' || s[end+1] != '#') return next;
  string sel= locase_all (s (end, end + 7));
  if (sel != "<#fe0f>") return next;
  int nr= emoji_font ();
  if (nr < 0 || nr == next) return next;
  string c= s (pos, end);
  // the bases of the keycaps, which the font only draws as ligatures (and
  // a digit followed by U+FE0F alone stays a digit of the text)
  if (N(c) == 1)
    return ((is_digit (c[0]) || c[0] == '#' || c[0] == '*') &&
            locase_all (s (end + 7, min (N(s), end + 14))) == "<#20e3>")?
           nr: next;
  if (!fn[nr]->supports (c)) return next;
  return nr;
}

int
smart_font_rep::resolve_shipped_math (string c) {
  if (!tt_font_exists (SHIPPED_MATH_FONT)) return -1;
  tree key= tuple ("shipped-math");
  int nr= sm->add_font (key, REWRITE_NONE);
  initialize_font (nr);
  if (fn[nr]->res_name == fn[SUBFONT_MAIN]->res_name ||
      !fn[nr]->supports (c)) return -1;
  return sm->add_char (key, c);
}

// The big operator c in the sizes of a MATH table: the one of the file of
// the nearest font which has the operator, the main font first, also when
// that font is hand tuned and typeset without its table
int
smart_font_rep::resolve_math_big (string c) {
  if (sm->cht->contains (c) && sm->cht [c] >= 0 &&
      is_tuple (sm->fn_spec [sm->cht [c]], "rubber-math"))
    return sm->cht [c];
  int pos= search_backwards ("-", N(c), c);
  if (pos <= 5) return -1;
  string root= c (5, pos);
  if (ends (root, "lim")) root= root (0, N(root) - 3);
  if (starts (root, "up")) root= root (2, N(root));
  string goal= "<" * root * ">";
  array<string> fams= trimmed_tokenize (family, ",");
  for (int a= 1; a <= FONT_ATTEMPTS; a++)
    for (int i= 0; i < N(fams); i++) {
      int onr= resolve (goal, fams[i], a);
      if (onr < 0 || onr >= N(fn) || is_nil (fn[onr])) continue;
      if (is_nil (math_table_rubber_font (fn[onr]))) continue;
      tree key= tuple ("rubber-math", as_string (onr));
      int  nr = sm->add_font (key, REWRITE_NONE);
      initialize_font (nr);
      if (fn[nr]->supports (c)) {
        // whatever font this one had for the operator before
        sm->cht (c)= nr;
        return nr;
      }
    }
  return -1;
}

// Whether a smart font which is not typeset from a MATH table draws the
// big operator s with the glyphs of such a table all the same: the table
// of its file when it is hand tuned, or the one of a font it falls back
// on; an emulation of the operator can then give way to these glyphs. The
// font may be given through the fonts which extend it with emulated
// characters, whose names start with the name of the smart font.
bool
smart_font_has_math_big_operator (font fn, string s) {
  smart_font_rep* sf= dynamic_cast<smart_font_rep*> (fn.rep);
  if (sf == NULL) {
    string nm = fn->res_name;
    int    pos= search_forwards ("-smart", nm);
    if (pos < 0) return false;
    pos += 6;
    if (test (nm, pos, "-untuned")) pos += 8;
    if (!font::instances->contains (nm (0, pos))) return false;
    sf= dynamic_cast<smart_font_rep*> (font (nm (0, pos)).rep);
    if (sf == NULL) return false;
  }
  if (sf->fn[SUBFONT_MAIN]->ot_math || !starts (s, "<big-")) return false;
  return sf->resolve_math_big (s) >= 0;
}

bool
smart_font_rep::is_italic_prime (string c) {
  if (c != "'" && c != "`") return false;
  array<string> a= trimmed_tokenize (family, ",");
  string s= "<#2B9>";
  if (c == "`") s= "<backprime>";
  for (int i= 0; i < N(a); i++)
    if (resolve (s, a[i], 1) >= 0)
      return false;
  return true;
}

extern bool has_poor_rubber;

int
smart_font_rep::resolve_rubber (string c, string fam, int attempt) {
  //cout << "Rubber " << c << ", " << fam << ", " << attempt << LF;
  if (is_italic_font (mfam)) return -1;
  int l= search_forwards ("-", 0, c) + 1;
  int r= search_forwards ("-", l, c);
  if (r == -1) r= N(c) - 1;
  string ss= c (l, r);
  string goal= ss;
  if (N(goal) != 1) goal= "<" * goal * ">";
  if (goal == "." || goal == "<nobracket>") {
    tree key= tuple ("ignore");
    int nr= sm->add_font (key, REWRITE_IGNORE);
    initialize_font (nr);
    return sm->add_char (key, c);
  }
  // An OpenType math font has its accents as the sizes of its combining
  // accents: they are those of the main font, whichever font holds the
  // spacing accent which the name of the rubber character recalls
  if (ot_math && starts (c, "<wide-")) {
    tree key= tuple ("rubber", as_string (SUBFONT_MAIN));
    int nr= sm->add_font (key, REWRITE_NONE);
    initialize_font (nr);
    if (fn[nr]->supports (c)) return sm->add_char (key, c);
  }
  if (has_poor_rubber) {
    if (goal == "<sqrt>") goal= "<mid>"; // FIXME: better goal?
    if (goal == "<||>" || goal == "<interleave>") goal= "<mid>";
    if (goal == "<langle>" || goal == "<rangle>" ||
        goal == "<llangle>" || goal == "<rrangle>") goal= "/";
    if (goal == "<lfloor>" || goal == "<lceil>" ||
        goal == "<llbracket>" || goal == "<dlfloor>" || goal == "<dlceil>" ||
        goal == "<tlbracket>" || goal == "<tlfloor>" || goal == "<tlceil>")
      goal= "[";
    if (goal == "<rfloor>" || goal == "<rceil>" ||
        goal == "<rrbracket>" || goal == "<drfloor>" || goal == "<drceil>" ||
        goal == "<trbracket>" || goal == "<trfloor>" || goal == "<trceil>")
      goal= "]";
  }
  int bnr= resolve (goal, main_family (fam), attempt);
  // long arrows whose long form the font lacks stretch the plain arrow
  if (bnr < 0 && starts (ss, "long") && N(ss) > 4)
    bnr= resolve ("<" * ss (4, N(ss)) * ">", main_family (fam), attempt);
  // Tau: braces and the like have no character of their own in TeXmacs
  // ("<underbrace>" is in no font), but the rubber font of an OpenType math
  // font finds their stretchable glyphs by code point (wide_code_point)
  if (bnr < 0 && ot_math && attempt == 1 &&
      (starts (c, "<wide-") || starts (c, "<rubber-")))
    bnr= SUBFONT_MAIN;
  if (bnr >= 0 && bnr < N(fn) && !is_nil (fn[bnr])) {
    tree key= tuple ("rubber", as_string (bnr));
    int nr= sm->add_font (key, REWRITE_NONE);
    initialize_font (nr);
    //cout << fn[nr]->res_name << " supports " << c
    //     << "? " << fn[nr]->supports (c) << LF;
    if (fn[nr]->supports (c)) {
      // A tall radical which would be built from the pieces of another
      // font, a bitmap in a PDF, gives way to the radical of the nearest
      // font with a MATH table, which has its sizes as glyphs
      if (ss == "sqrt" && poor_rubber_constructs (fn[nr], c))
        for (int a= 1; a <= attempt; a++) {
          int onr= resolve (goal, main_family (fam), a);
          if (onr < 0 || onr >= N(fn) || is_nil (fn[onr])) continue;
          if (is_nil (math_table_rubber_font (fn[onr]))) continue;
          tree okey= tuple ("rubber-own", as_string (onr), as_string (nr));
          int  nr2 = sm->add_font (okey, REWRITE_NONE);
          initialize_font (nr2);
          if (fn[nr2]->supports (c)) return sm->add_char (okey, c);
        }
      return sm->add_char (key, c);
    }
  }
  return -1;
}

// The subfont which will render the numbered sizes <name-N> of a rubber or
// wide character <name>: unnumbered names may resolve elsewhere, so the
// size queries below ask the font of the numbered names
int
smart_font_rep::rubber_subfont (string s) {
  if (N(s) < 2 || s[N(s)-1] != '>') return -1;
  string probe= s (0, N(s)-1) * "-0>";
  int i=0, nr;
  string rr= probe;
  advance (probe, i, rr, nr);
  if (nr < 0 || nr >= N(fn) || is_nil (fn[nr])) return -1;
  return nr;
}

bool
smart_font_rep::get_rubber_variant (string s, SI height, string& r) {
  int nr= rubber_subfont (s);
  if (nr < 0) return false;
  return fn[nr]->get_rubber_variant (s, height, r);
}

bool
smart_font_rep::get_wide_variant (string s, SI width, string& r) {
  int nr= rubber_subfont (s);
  if (nr < 0) return false;
  return fn[nr]->get_wide_variant (s, width, r);
}

bool
smart_font_rep::get_top_accent (string s, SI& x) {
  int i=0, n= N(s), nr;
  if (n == 0) return false;
  string r= s;
  advance (s, i, r, nr);
  if (nr < 0 || nr >= N(fn) || is_nil (fn[nr])) return false;
  return sub (nr)->get_top_accent (r, x);
}

bool
smart_font_rep::get_feature_variant (string s, string feature, int alt,
                                     string& r) {
  int i=0, n= N(s), nr;
  if (n == 0) return false;
  string rr= s;
  advance (s, i, rr, nr);
  if (nr < 0 || nr >= N(fn) || is_nil (fn[nr])) return false;
  // the answer is the number of a glyph of the subfont, which this font
  // can only draw when that subfont is the main font, or the font of the
  // rubber characters of the main font
  if (fn[nr].rep != fn[SUBFONT_MAIN].rep &&
      sm->fn_spec[nr] != tuple ("rubber", as_string (SUBFONT_MAIN)))
    return false;
  return fn[nr]->get_feature_variant (rr, feature, alt, r);
}

bool
smart_font_rep::is_extended_shape (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return false;
  string r= s;
  advance (s, i, r, nr);
  if (nr < 0 || nr >= N(fn) || is_nil (fn[nr])) return false;
  return sub (nr)->is_extended_shape (r);
}

font
smart_font_rep::make_rubber_font (font base) {
  if (occurs ("mathlarge=", res_name) || occurs ("mathrubber=", res_name))
    return this;
  else if (fn[SUBFONT_MAIN]->ot_math)
    return fn[SUBFONT_MAIN]->make_rubber_font (base);
  return font_rep::make_rubber_font (base);
}

// Letters in math mode for OpenType math fonts: the mathematical italic
// alphabet of the font itself (plane 1, with the hole of the Planck
// constant at U+210E), so that its italic corrections and cut-in kerns
// apply to the letters
static hashmap<string,string> math_italic_letters ("");

static string
substitute_math_italic (string s) {
  hashmap<string,string>& h (math_italic_letters);
  if (N (h) == 0) {
    for (int i= 0; i < 26; i++) {
      int lo= (i == 7)? 0x210e: 0x1d44e + i;
      h (string ((char) ('a' + i)))=
        "<#" * upcase_all (as_hexadecimal (lo)) * ">";
      h (string ((char) ('A' + i)))=
        "<#" * upcase_all (as_hexadecimal (0x1d434 + i)) * ">";
    }
  }
  string r;
  int i= 0, n= N(s);
  while (i < n) {
    int start= i;
    tm_char_forwards (s, i);
    string ss= s (start, i);
    if (h->contains (ss)) r << h[ss];
    else r << ss;
  }
  return r;
}

static bool
use_italic_greek (array<string> a) {
  // FIXME: this is a very hacky fix for fonts such as
  // 'math basic-letters=Linux Libertine,math=TeX Gyre Termes,Linux Libertine'
  // which get rewritten as follows in math mode:
  // 'math basic-letters=Linux Libertine,TeX Gyre Termes,Linux Libertine'
  int count= 0;
  for (int i=0; i<N(a); i++)
    if (!occurs ("=", a[i])) count++;
  return count <= 1;
}

int
smart_font_rep::resolve (string c) {
  //cout << "Resolving " << c
  //     << " for " << mfam << ", " << family << ", " << variant
  //     << ", " << series << ", " << shape << ", " << rshape
  //     << "; " << fn[SUBFONT_MAIN]->res_name << "; " << math_kind << "\n";
  array<string> a= trimmed_tokenize (family, ",");

  if (starts (c, "<#") && ends (c, ">")) {
    // a code point with a Cork equivalent in the upper half of the Cork
    // encoding (e.g. <#E9>, the byte for e acute) is drawn with the font
    // and glyph of the typed character; not below 128, where Unicode fonts
    // read the bytes as ASCII (the Cork quotes ` and ' are curly in TeX
    // fonts, grave and straight in Unicode fonts)
    string cc= rewrite (c, REWRITE_CORK);
    if (N(cc) == 1 && ((unsigned char) cc[0]) >= 128 &&
        strict_cork_to_utf8 (cc) == strict_cork_to_utf8 (c)) {
      int cnr= sm->chv[(int) (unsigned char) cc[0]];
      if (cnr == -1) cnr= resolve (cc);
      if (cnr >= 0 && cnr != SUBFONT_ERROR &&
          sm->fn_rewr[cnr] == REWRITE_NONE) {
        tree key= tuple ("cork", as_string (cnr));
        int nr= sm->add_font (key, REWRITE_CORK);
        initialize_font (nr);
        return sm->add_char (key, c);
      }
    }
  }

  // an emoji by its name (<emoji-grinning-face>, see emoji_code_points):
  // in the font of its first code point, as that code point would be (the
  // emoji font, which draws the names as their code points, so that a name
  // and the code points around it make one run and one ligature), else in
  // the font which the code point finds, through a font which draws the
  // name as its code points
  if (starts (c, "<emoji-")) {
    string u= emoji_code_points (c);
    if (u != "") {
      int end= 0;
      tm_char_forwards (u, end);
      string first= u (0, end);
      int enr= -1;
      if (N(first) == 1) enr= emoji_font ();   // a keycap
      else if (is_emoji_presentation (single_code (first)) ||
               N(u) > N(first)) enr= resolve_emoji (first);
      if (enr >= 0 && is_tuple (sm->fn_spec[enr], "shipped-emoji"))
        return sm->add_char (sm->fn_spec[enr], c);
      int cnr= (N(first) == 1? -1: resolve (first));
      if (cnr >= 0) {
        if (sm->fn_rewr[cnr] == REWRITE_EMOJI)
          return sm->add_char (sm->fn_spec[cnr], c);
        tree key= tuple ("emoji-name", as_string (cnr));
        int nr= sm->add_font (key, REWRITE_EMOJI);
        initialize_font (nr);
        return sm->add_char (key, c);
      }
    }
  }

  // the emoji, from the emoji font which comes with TeXmacs, before any
  // other font (some text fonts have a few of them in black and white)
  if (starts (c, "<#")) {
    int code= single_code (c);
    if (is_emoji_presentation (code) || is_emoji_mark (code)) {
      int nr= resolve_emoji (c);
      if (nr >= 0) return nr;
    }
  }

  if (math_kind != 0) {
    string upc= substitute_upright (c);
    if (upc != "" && fn[SUBFONT_MAIN]->supports (upc)) {
      tree key= tuple ("up");
      int nr= sm->add_font (key, REWRITE_UPRIGHT);
      initialize_font (nr);
      return sm->add_char (key, c);
    }
    string ugc= substitute_upright_greek (c);
    if (ugc != "" && fn[SUBFONT_MAIN]->supports (ugc)) {
      tree key= tuple ("upright-greek");
      int nr= sm->add_font (key, REWRITE_UPRIGHT_GREEK);
      initialize_font (nr);
      return sm->add_char (key, c);
    }
    if (is_greek (c) && (use_italic_greek (a) || ot_math) &&
        shape != "mathupright") {
      string gc= substitute_italic_greek (c);
      if (gc != "" && fn[SUBFONT_MAIN]->supports (gc)) {
        tree key= tuple ("italic-greek");
        int nr= sm->add_font (key, REWRITE_ITALIC_GREEK);
        initialize_font (nr);
        return sm->add_char (key, c);
      }
      //cout << "Found " << c << " in greek\n";
      return sm->add_char (tuple ("italic-math"), c);
    }
    if (c == "<imath>" || c == "<jmath>" || c == "<ell>") {
      //cout << "Found " << c << " in dotless\n";
      return sm->add_char (tuple ("italic-math"), c);
    }
    if (is_italic_prime (c)) {
      //cout << "Found " << c << " in italic prime\n";
      return sm->add_char (tuple ("italic-math"), c);      
    }
    if (is_special (c) && (N(c) != 1 || !ends (variant, "-tt")) &&
        (!starts (c, "<big") ||
         !starts (mfam, "TeX Gyre") || !ends (mfam, " Math")) &&
        (!starts (c, "<big") ||
         (!occurs ("mathlarge=", family) &&
          !occurs ("mathbigop=", family)))) {
      //cout << "Found " << c << " in special\n";
      return sm->add_char (tuple ("special"), c);
    }
    if (find_in_emu_bracket (c) && !is_italic_font (mfam)) {
      //cout << "Found " << c << " in virtual emu-bracket\n";
      return sm->add_char (tuple ("virtual", "emu-bracket"), c);
    }
    if (c == "<langle>" || c == "<rangle>")
      if (!is_italic_font (mfam) && fn[SUBFONT_MAIN]->supports ("/")) {
        //cout << "Found " << c << " in emu-bracket\n";
        return sm->add_char (tuple ("emu-bracket"), c);
      }
  }

  if (mfam == "roman" && shape == "mathupright" &&
      (variant == "rm" || variant == "ss" || variant == "tt") &&
      N(c) == 1 && (c[0] < 'A' || c[0] > 'Z') && (c[0] < 'a' || c[0] > 'z'))
    return sm->add_char (tuple ("italic-roman"), c);

  for (int attempt= 1; attempt <= FONT_ATTEMPTS; attempt++) {
    if (attempt > 1 && substitute_math_letter (c, math_kind) != "") break;
    for (int i= 0; i < N(a); i++) {
      // OpenType math fonts stretch their own accents, braces and arrows:
      // try them before the emulated ones
      if (ot_math && is_rubber (c) &&
          (starts (c, "<wide-") || starts (c, "<rubber-"))) {
        int nr= resolve_rubber (c, a[i], attempt);
        if (nr >= 0) return nr;
      }
      int nr= resolve (c, a[i], attempt);
      if (nr >= 0) {
        //initialize_font (nr);
        //cout << "Found " << c << " in " << fn[nr]->res_name << "\n";
        return nr;
      }
      if (is_rubber (c)) {
        nr= resolve_rubber (c, a[i], attempt);
        if (nr >= 0) {
          //cout << "Found " << c << " in poor-rubber\n";
          return nr;
        }
      }
      if (starts (c, "<wide-")) {
        if (fn[SUBFONT_MAIN]->supports (c)) {
          //cout << "Found " << c << " in main\n";
          return sm->add_char (tuple ("main"), c);
        }
        if (series == "bold") {
          //cout << "Found " << c << " in poor-bold\n";
          return sm->add_char (tuple ("poor-bold"), c);
        }
      }
    }
  }
  
  string sf= substitute_math_letter (c, math_kind);
  if (sf != "") {
    //cout << "Found " << c << " in " << sf << " (math-letter)\n";
    return sm->add_char (tuple (sf), c);
  }

  string virt= find_in_virtual (c);
  if (math_kind != 0 && !unicode_provides (c) && virt == "")
    if (!starts (c, "<left-") &&
        !starts (c, "<right-") &&
        !starts (c, "<mid-")) {
      //cout << "Found " << c << " in other\n";
      return sm->add_char (tuple ("other"), c);
    }

  if (virt != "") {
    //cout << "Found " << c << " in " << virt << "\n";
    // an emulated big operator which a PDF can only hold as a bitmap
    // gives way to the operator of a font which has it in a MATH table
    if (starts (c, "<big-") && !fn[SUBFONT_MAIN]->ot_math) {
      tree key= tuple ("virtual", virt);
      int nr= sm->add_font (key, REWRITE_NONE);
      initialize_font (nr);
      if (!virtual_font_draws_vectors (fn[nr], c)) {
        int alt= resolve_math_big (c);
        if (alt >= 0) return alt;
      }
    }
    return sm->add_char (tuple ("virtual", virt), c);
  }

  // a symbol which no other font has, like an emoji which is text by default
  if (starts (c, "<#")) {
    int nr= resolve_emoji (c);
    if (nr >= 0) return nr;
  }

  //cout << "Error " << c << "\n";
  return sm->add_char (tuple ("error"), c);
}

void
smart_font_rep::initialize_font (int nr) {
  if (N(fn) <= nr) fn->resize (nr+1);
  if (!is_nil (fn[nr])) return;
  array<string> a= tuple_as_array (sm->fn_spec[nr]);
  if (a[0] == "math")
    fn[nr]= adjust_subfont (get_math_font (a[1], a[2], a[3], a[4]));
  else if (a[0] == "cyrillic")
    fn[nr]= adjust_subfont (get_cyrillic_font (a[1], a[2], a[3], a[4]));
  else if (a[0] == "cork") {
    int cnr= as_int (a[1]);
    initialize_font (cnr);
    fn[nr]= fn[cnr];
  }
  else if (a[0] == "emoji-name") {
    // the emoji font which draws the code points of the names
    int enr= as_int (a[1]);
    initialize_font (enr);
    fn[nr]= fn[enr];
  }
  else if (a[0] == "greek")
    fn[nr]= adjust_subfont (get_greek_font (a[1], a[2], a[3], a[4]));
  else if (a[0] == "subfont")
    fn[nr]= smart_font_bis (a[1], variant, series, shape, sz, hdpi, dpi);
  else if (a[0] == "special")
    fn[nr]= smart_font_bis (family, variant, series, "right", sz, hdpi, dpi);
  else if (a[0] == "emu-bracket")
    fn[nr]= virtual_font (this, "emu-bracket", sz, hdpi, dpi, false);
  else if (a[0] == "other") {
    int nvdpi= adjusted_dpi ("roman", variant, series, "mathitalic", 1);
    int nhdpi= (hdpi * nvdpi + (dpi>>1)) / dpi;
    fn[nr]= smart_font_bis ("roman", variant, series, "mathitalic", sz,
                            nhdpi, nvdpi);
    // Tau: when "roman" is this very font (see roman_fix) there is no other
    // font to turn to
    if (fn[nr]->res_name == res_name) fn[nr]= fn[SUBFONT_ERROR];
  }
  else if (a[0] == "bold-math")
    fn[nr]= smart_font_bis (family, variant, "bold", "right", sz, hdpi, dpi);
  else if (a[0] == "fast-italic")
    fn[nr]= smart_font_bis (family, variant, series, "italic", sz, hdpi, dpi);
  else if (a[0] == "italic-math")
    fn[nr]= smart_font_bis (family, variant, series, "italic", sz, hdpi, dpi);
  else if (a[0] == "italic-roman")
    fn[nr]= smart_font_bis (family, variant, series, "mathitalic", sz,
                            hdpi, dpi);
  else if (a[0] == "bold-italic-math")
    fn[nr]= smart_font_bis (family, variant, "bold", "italic", sz, hdpi, dpi);
  else if (a[0] == "italic-greek")
    fn[nr]= fn[SUBFONT_MAIN];
  else if (a[0] == "ot-italic")
    fn[nr]= fn[SUBFONT_MAIN];
  else if (a[0] == "upright-greek")
    fn[nr]= fn[SUBFONT_MAIN];
  else if (a[0] == "up")
    fn[nr]= fn[SUBFONT_MAIN];
  else if (a[0] == "it")
    fn[nr]= smart_font_bis (family, variant, series, "italic", sz, hdpi, dpi);
  else if (a[0] == "tt")
    fn[nr]= smart_font_bis (family, "tt", series, "right", sz, hdpi, dpi);
  else if (a[0] == "ss")
    fn[nr]= smart_font_bis (family, "ss", series, "right", sz, hdpi, dpi);
  else if (a[0] == "bold-ss")
    fn[nr]= smart_font_bis (family, "ss", "bold", "right", sz, hdpi, dpi);
  else if (a[0] == "italic-ss")
    fn[nr]= smart_font_bis (family, "ss", series, "italic", sz, hdpi, dpi);
  else if (a[0] == "bold-italic-ss")
    fn[nr]= smart_font_bis (family, "ss", "bold", "italic", sz, hdpi, dpi);
  else if (a[0] == "cal" && N(a) == 1)
    fn[nr]= smart_font_bis (family, "calligraphic", series, "italic", sz,
                            hdpi, dpi);
  else if (a[0] == "bold-cal")
    fn[nr]= smart_font_bis (family, "calligraphic", "bold", "italic", sz,
                            hdpi, dpi);
  else if (a[0] == "frak")
    fn[nr]= smart_font_bis (family, "gothic", series, "right", sz, hdpi, dpi);
  else if (a[0] == "bold-frak")
    fn[nr]= smart_font_bis (family, "gothic", "bold", "right", sz, hdpi, dpi);
  else if (a[0] == "bbb" && N(a) == 1)
    fn[nr]= smart_font_bis (family, "outline", series, "right", sz, hdpi, dpi);
  else if (a[0] == "virtual")
    fn[nr]= virtual_font (this, a[1], sz, hdpi, dpi, false);
  else if (a[0] == "emulate") {
    font vfn= fn[SUBFONT_MAIN];
    if (a[1] != "emu-fundamental")
      vfn= virtual_font (vfn, "emu-fundamental", sz, hdpi, dpi, true);
    fn[nr]= virtual_font (vfn, a[1], sz, hdpi, dpi, true);
  }
  else if (a[0] == "poor-bold" && N(a) == 1) {
    font sfn= smart_font_bis (family, variant, "medium", shape, sz, hdpi, dpi);
    double emb= 5.0/3.0;
    double fat= ((emb - 1.0) * sfn->wline) / sfn->wfn;
    fn[nr]= poor_bold_font (sfn, fat, fat); }
  else if (a[0] == "poor-bbb" && N(a) == 3) {
    double pw= as_double (a[1]);
    double ph= as_double (a[2]);
    font sfn= smart_font_bis (family, variant, series, "right", sz, hdpi, dpi);
    fn[nr]= poor_bbb_font (sfn, pw, ph, 1.5*pw); }
  else if (a[0] == "rubber" && N(a) == 2 && is_int (a[1])) {
    initialize_font (as_int (a[1]));
    font bfn= fn[as_int (a[1])];
    // a subfont stretches its glyphs from its own MATH table only when the
    // main font is typeset from such a table as well
    if (fn[SUBFONT_MAIN]->ot_math) fn[nr]= adjust_subfont (rubber_font (bfn));
    else fn[nr]= adjust_subfont (bfn.rep->font_rep::make_rubber_font (bfn));
    //fn[nr]= adjust_subfont (rubber_unicode_font (fn[as_int (a[1])]));
  }
  else if (a[0] == "rubber-math" && N(a) == 2 && is_int (a[1])) {
    initialize_font (as_int (a[1]));
    fn[nr]= math_table_rubber_font (fn[as_int (a[1])]);
  }
  else if (a[0] == "rubber-own" && N(a) == 3 &&
           is_int (a[1]) && is_int (a[2])) {
    // the radical of the font a[1], in the sizes of the rubber font a[2]
    initialize_font (as_int (a[1]));
    initialize_font (as_int (a[2]));
    fn[nr]= fitted_rubber_font (math_table_rubber_font (fn[as_int (a[1])]),
                                fn[as_int (a[2])]);
  }
  else if (a[0] == "ignore")
    fn[nr]= fn[SUBFONT_MAIN];
  else if (a[0] == "shipped-math")
    fn[nr]= adjust_subfont (unicode_font (SHIPPED_MATH_FONT, sz, dpi));
  else if (a[0] == "shipped-emoji")
    fn[nr]= adjust_subfont (unicode_font (N(a) > 1? string (SHIPPED_EMOJI_FONT):
                                          emoji_font_name (), sz, dpi));
  else {
    int  ndpi= adjusted_dpi (a[0], a[1], a[2], a[3], as_int (a[4]));
    font cfn = closest_font (a[0], a[1], a[2], a[3], sz, ndpi, as_int (a[4]));
    fn[nr]= adjust_subfont (cfn);
  }
  //cout << "Font " << nr << ", " << a << " -> " << fn[nr]->res_name << "\n";
  if (fn[nr]->res_name == res_name || fn[nr]->res_name == plain) {
    failed_error << "Font " << nr << ", " << a
                 << " -> " << fn[nr]->res_name << "\n";
    FAILED ("substitution font loop detected");
  }
}

static int
get_ex (string family, string variant, string series, string shape,
	int attempt) {
  array<string> lfn= logical_font (family, variant, series, shape);
  array<string> pfn= search_font (lfn, attempt);
  array<string> chs= font_database_characteristics (pfn[0], pfn[1]);
  string ex= find_attribute_value (chs, "ex");
  if (ex == "") return 0;
  else return as_int (ex);
}

static bool
is_cjk_variant (string var) {
  // the variants of the fallback fonts for CJK characters (see resolve)
  return var == "cjk" || var == "hangul" ||
         ends (var, "-cjk") || ends (var, "-hangul");
}

int
smart_font_rep::adjusted_dpi (string fam, string var, string ser, string sh,
                              int attempt) {
  // CJK characters fill the em square whatever the x-height of the Latin
  // letters of their font: matching x-heights would shrink them (#196)
  if (is_cjk_variant (var)) return dpi;
  int ex1= get_ex (mfam, variant, series, rshape, 1);
  int ex2= get_ex (fam, var, ser, sh, attempt);
  double zoom= 1.0;
  if (ex1 != 0 && ex2 != 0) zoom= ((double) ex1) / ((double) ex2);
  if (zoom > 0.975 && zoom < 1.025) zoom= 1;
  if (starts (fam, "TeX Gyre Cursor") && starts (mfam, "TeX Gyre Pagella"))
    zoom *= 0.9; // FIXME: temporary hack for new manual
  //cout << mfam << ", " << fam << " -> "
  //     << ex1 << ", " << ex2 << ", " << zoom << "\n";
  return (int) tm_round (dpi * zoom);
}

/******************************************************************************
* Getting extents and drawing strings
******************************************************************************/

static string empty_string ("");

bool
smart_font_rep::supports (string c) {
  (void) c;
  return true;
}

void
smart_font_rep::get_extents (string s, metric& ex) {
  //cout << "Extents of " << s << " for " << res_name << "\n";
  int i=0, n= N(s);
  if (n == 0) fn[0]->get_extents (empty_string, ex);
  else {
    int nr;
    string r= s;
    metric ey;
    while (true) {
      advance (s, i, r, nr);
      if (nr >= 0) {
        //cout << "From " << nr << " -> " << sm->fn_spec[nr] << "\n";
        sub (nr)->get_extents (r, ex);
        break;
      }
      if (i >= n) {
        fn[0]->get_extents (empty_string, ex);
        break;
      }
    }
    while (i < n) {
      advance (s, i, r, nr);
      if (nr >= 0) {
        //cout << "From " << nr << " -> " << sm->fn_spec[nr] << "\n";
        sub (nr)->get_extents (r, ey);
        ex->y1= min (ex->y1, ey->y1);
        ex->y2= max (ex->y2, ey->y2);
        ex->x3= min (ex->x3, ex->x2 + ey->x3);
        ex->y3= min (ex->y3, ey->y3);
        ex->x4= max (ex->x4, ex->x2 + ey->x4);
        ex->y4= max (ex->y4, ey->y4);
        ex->x2 += ey->x2;
      }
    }
  }
}

void
smart_font_rep::get_xpositions (string s, SI* xpos) {
  SI x= 0;
  int i=0, n= N(s);
  xpos[0]= x;
  while (i < n) {
    int nr;
    string r= s;
    int start= i;
    advance (s, i, r, nr);
    if (nr >= 0) {
      if (r == s (start, i)) {
        sub (nr)->get_xpositions (r, xpos+start);
        for (int j=0; j<=N(r); j++) xpos[start+j] += x;
      }
      else {
        STACK_NEW_ARRAY (tmp, SI, N(r)+1);
        sub (nr)->get_xpositions (r, tmp);
        for (int j=start; j<i; j++) xpos[j]= x;
        xpos[i]= x + tmp[N(r)];
        STACK_DELETE_ARRAY (tmp);
      }
      x= xpos[i];
    }
    else
      for (int j=start; j<=i; j++) xpos[j]= x;
  }
}

void
smart_font_rep::get_xpositions (string s, SI* xpos, SI xk) {
  SI x= 0;
  int i=0, n= N(s);
  xpos[0]= x;
  while (i < n) {
    int nr;
    string r= s;
    int start= i;
    advance (s, i, r, nr);
    if (nr >= 0) {
      if (r == s (start, i)) {
        sub (nr)->get_xpositions (r, xpos+start, xk);
        for (int j=0; j<=N(r); j++) xpos[start+j] += x;
      }
      else {
        STACK_NEW_ARRAY (tmp, SI, N(r)+1);
        sub (nr)->get_xpositions (r, tmp, xk);
        for (int j=start; j<i; j++) xpos[j]= x;
        xpos[i]= x + tmp[N(r)];
        STACK_DELETE_ARRAY (tmp);
      }
      x= xpos[i];
    }
    else
      for (int j=start; j<=i; j++) xpos[j]= x;
  }
}

void
smart_font_rep::draw_fixed (renderer ren, string s, SI x, SI y) {
  int i=0, n= N(s);
  bool dbg= DEBUG_FONTS;
  while (i < n) {
    int nr;
    string r= s;
    metric ey;
    advance (s, i, r, nr);
    if (nr >= 0) {
      if (dbg) debug_draw (ren, nr, r, x, y, 0);
      else sub (nr)->draw_fixed (ren, r, x, y);
      if (i < n) {
	sub (nr)->get_extents (r, ey);
	x += ey->x2;
      }
    }
  }
}

void
smart_font_rep::draw_fixed (renderer ren, string s, SI x, SI y, SI xk) {
  int i=0, n= N(s);
  bool dbg= DEBUG_FONTS;
  while (i < n) {
    int nr;
    string r= s;
    metric ey;
    advance (s, i, r, nr);
    if (nr >= 0) {
      if (dbg) debug_draw (ren, nr, r, x, y, xk);
      else sub (nr)->draw_fixed (ren, r, x, y, xk);
      if (i < n) {
	sub (nr)->get_extents (r, ey, xk);
	x += ey->x2;
      }
    }
  }
}

/******************************************************************************
* Font debugging (debug switch "fonts")
*
* Nothing here is reached while the switch is off: drawing tests the switch
* once per string, and the origin of a subfont is worked out, from the
* specification the resolver recorded for it, only when it is first drawn
* in debug mode. Metrics, routing and the font caches are untouched, so
* turning the switch on or off needs a repaint, not a new typesetting.
******************************************************************************/

enum { ORIGIN_FONT, ORIGIN_RULE, ORIGIN_FALLBACK, ORIGIN_EMULATED,
       ORIGIN_ERROR };

static string
origin_name (int o) {
  switch (o) {
  case ORIGIN_RULE: return "rule";
  case ORIGIN_FALLBACK: return "fallback";
  case ORIGIN_EMULATED: return "emulated";
  case ORIGIN_ERROR: return "error";
  default: return "font";
  }
}

int
smart_font_rep::debug_origin (int nr) {
  if (nr < N(origins) && origins[nr] >= 0) return origins[nr];
  while (N(origins) <= nr) origins << -1;
  tree spec= sm->fn_spec[nr];
  string kind= (is_tuple (spec) && N(spec) > 0 && is_atomic (spec[0]))?
               spec[0]->label: string ("");
  string rn= (nr < N(fn) && !is_nil (fn[nr]))? fn[nr]->res_name: string ("");
  int o= ORIGIN_FONT;
  if (kind == "error") o= ORIGIN_ERROR;
  else if (kind == "virtual" || kind == "emulate" || kind == "emu-bracket" ||
           starts (kind, "poor-") || occurs ("#virtual-", rn))
    o= ORIGIN_EMULATED;
  else if (kind == "other" || kind == "shipped-math") o= ORIGIN_FALLBACK;
  else if (kind == "subfont") o= ORIGIN_RULE;
  else if (N(spec) == 5 && is_atomic (spec[4]))
    o= (spec[4]->label == "1")? ORIGIN_RULE: ORIGIN_FALLBACK;
  origins[nr]= o;
  return o;
}

static void
draw_in_origin_colour (renderer ren, font f, string r, SI x, SI y, SI xk,
                       int o) {
  if (o == ORIGIN_FONT || o == ORIGIN_ERROR) {
    // the requested font is drawn as it is, and the error font is red
    f->draw_fixed (ren, r, x, y, xk);
    return;
  }
  color c= (o == ORIGIN_RULE)? rgb_color (0, 90, 200):
           (o == ORIGIN_FALLBACK)? rgb_color (225, 110, 0):
           rgb_color (0, 150, 60);
  pencil old= ren->get_pencil ();
  ren->set_pencil (pencil (c, old->get_width ()));
  f->draw_fixed (ren, r, x, y, xk);
  ren->set_pencil (old);
}

void
smart_font_rep::debug_draw (renderer ren, int nr, string r,
                            SI x, SI y, SI xk) {
  font f= sub (nr);
  int  o= debug_origin (nr);
  if (o == ORIGIN_FONT && occurs ("#enhance-", f->res_name)) {
    // a font extended by constructions of a virtual font: the characters
    // it lacks are emulated, glyph by glyph
    int i= 0;
    while (i < N(r)) {
      int j= i;
      tm_char_forwards (r, j);
      string c= r (i, j);
      int oc= virtual_font_constructs (f, c)? ORIGIN_EMULATED: ORIGIN_FONT;
      draw_in_origin_colour (ren, f, c, x, y, xk, oc);
      metric ey;
      f->get_extents (c, ey, xk);
      x += ey->x2;
      i= j;
    }
    return;
  }
  draw_in_origin_colour (ren, f, r, x, y, xk, o);
}

// What the smart font does with the character at pos in s, read from its
// routing tables without resolving anything: a character not yet routed is
// reported as such, and inspecting leaves no trace in the caches
tree
smart_font_rep::debug_info (string s, int pos) {
  if (pos < 0 || pos >= N(s)) return tuple ();
  int end= pos;
  if (s[pos] == '<') tm_char_forwards (s, end); else end= pos + 1;
  string c= s (pos, end);
  int nr= -1;
  if (N(c) == 1) {
    int ch= (int) (unsigned char) c[0];
    nr= sm->chv[ch];
    if (math_kind != 0 && math_kind != 2 && is_alpha (ch) &&
        (pos == 0 || !is_alpha (s[pos-1])) &&
        (end == N(s) || !is_alpha (s[end])))
      nr= italic_nr;
  }
  else nr= sm->cht[c];
  tree r (TUPLE);
  r << tuple ("char", c) << tuple ("font", res_name)
    << tuple ("family", family) << tuple ("variant", variant)
    << tuple ("series", series) << tuple ("shape", shape);
  if (nr < 0) {
    r << tuple ("origin", "unresolved");
    return r;
  }
  r << tuple ("subfont", as_string (nr));
  if (nr < N(sm->fn_spec)) r << tuple ("spec", sm->fn_spec[nr]);
  if (nr < N(fn) && !is_nil (fn[nr])) {
    font f= fn[nr];
    int  o= debug_origin (nr);
    if (o == ORIGIN_FONT && occurs ("#enhance-", f->res_name) &&
        virtual_font_constructs (f, c))
      o= ORIGIN_EMULATED;
    r << tuple ("origin", origin_name (o));
    r << tuple ("subfont-name", f->res_name);
    string mt= (f->math_type == MATH_TYPE_OPENTYPE)? string ("OpenType"):
               (f->math_type == MATH_TYPE_TEX_GYRE)? string ("TeX Gyre, hand tuned"):
               (f->math_type == MATH_TYPE_STIX)? string ("STIX, hand tuned"):
               string ("traditional");
    r << tuple ("math-type", mt);
    r << tuple ("opentype-math", f->ot_math? string ("yes"): string ("no"));
    string rc= c;
    if (sm->fn_rewr[nr] != REWRITE_NONE) {
      rc= rewrite (c, sm->fn_rewr[nr]);
      r << tuple ("rewritten", rc);
    }
    if (o == ORIGIN_EMULATED && occurs ("#", f->res_name))
      r << tuple ("pdf", virtual_font_draws_vectors (f, rc)?
                         string ("vector"): string ("bitmap"));
  }
  else r << tuple ("origin", "not loaded");
  return r;
}

tree
smart_font_debug_info (font fn, string s, int pos) {
  smart_font_rep* sf= dynamic_cast<smart_font_rep*> (fn.rep);
  if (sf == NULL) {
    tree r (TUPLE);
    r << tuple ("font", fn->res_name) << tuple ("origin", "not a smart font");
    return r;
  }
  return sf->debug_info (s, pos);
}

font
smart_font_rep::magnify (double zoomx, double zoomy) {
  //if (zoomx != zoomy) return poor_magnify (zoomx, zoomy);
  // (never a resolution of 0, which the fonts divide by)
  font f= smart_font_bis (family, variant, series, shape, sz,
                          max (1, (int) tm_round (hdpi * zoomx)),
                          max (1, (int) tm_round (dpi * zoomy)));
  for (int i= 0; i < N(feat_tags); i++)
    f= feature_font (f, feat_tags[i], feat_alts[i]);
  return f;
}

/******************************************************************************
* Other routines for fonts
******************************************************************************/

void
smart_font_rep::advance_glyph (string s, int& pos, bool ligf) {
  if (pos >= N(s)) return;
  int i= pos, nr;
  string r= s;
  advance (s, i, r, nr);
  if (nr < 0) { tm_char_forwards (s, pos); return; }
  int pos2= 0;
  sub (nr)->advance_glyph (r, pos2, ligf);
  if (pos + pos2 <= N(s) && r (0, pos2) == s (pos, pos+pos2) && pos2 > 0)
    pos += pos2;
  else tm_char_forwards (s, pos);
}

glyph
smart_font_rep::get_glyph (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_glyph (s);
  string r= s;
  advance (s, i, r, nr);
  if (nr < 0) return glyph ();
  return sub (nr)->get_glyph (r);
}

int
smart_font_rep::index_glyph (string s, font_metric& fnm, font_glyphs& fng) {
  int i=0, n= N(s), nr;
  if (n == 0) return -1;
  string r= s;
  advance (s, i, r, nr);
  if (nr < 0 || N(r) == 0) return -1;
  return sub (nr)->index_glyph (r, fnm, fng);
}

double
smart_font_rep::get_left_slope  (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_left_slope (s);
  string r= s;
  advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_left_slope (r);
}

double
smart_font_rep::get_right_slope (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_right_slope (s);
  string r= s;
  while (i<n) advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_right_slope (r);
}

SI
smart_font_rep::get_left_correction  (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_left_correction (s);
  string r= s;
  advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_left_correction (r);
}

SI
smart_font_rep::get_right_correction (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_right_correction (s);
  string r= s;
  while (i<n) advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_right_correction (r);
}

SI
smart_font_rep::get_lsub_correction  (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_lsub_correction (s);
  string r= s;
  advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_lsub_correction (r);
}

SI
smart_font_rep::get_lsup_correction  (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_lsup_correction (s);
  string r= s;
  advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_lsup_correction (r);
}

SI
smart_font_rep::get_rsub_correction (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_rsub_correction (s);
  string r= s;
  while (i<n) advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_rsub_correction (r);
}

SI
smart_font_rep::get_rsup_correction (string s) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_rsup_correction (s);
  string r= s;
  while (i<n) advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_rsup_correction (r);
}

SI
smart_font_rep::get_lsub_correction_at (string s, SI h) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_lsub_correction_at (s, h);
  string r= s;
  advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_lsub_correction_at (r, h);
}

SI
smart_font_rep::get_lsup_correction_at (string s, SI h) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_lsup_correction_at (s, h);
  string r= s;
  advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_lsup_correction_at (r, h);
}

SI
smart_font_rep::get_rsub_correction_at (string s, SI h) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_rsub_correction_at (s, h);
  string r= s;
  while (i<n) advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_rsub_correction_at (r, h);
}

SI
smart_font_rep::get_rsup_correction_at (string s, SI h) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_rsup_correction_at (s, h);
  string r= s;
  while (i<n) advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_rsup_correction_at (r, h);
}

SI
smart_font_rep::get_wide_correction (string s, int mode) {
  int i=0, n= N(s), nr;
  if (n == 0) return fn[0]->get_wide_correction (s, mode);
  string r= s;
  while (i<n) advance (s, i, r, nr);
  nr= max (nr, 0);
  return sub (nr)->get_wide_correction (r, mode);
}

/******************************************************************************
* User interface
******************************************************************************/

// Tau: the family "roman", the default of TeXmacs, stood for the TeX fonts
// (Computer Modern and its relatives, through the Metafont plugin). Tau has
// no TeX fonts: "roman" is Latin Modern, their OpenType version, with Latin
// Modern Math for the formulas (see fonts-opentype.scm), and Latin Modern
// Sans and Mono for its sans serif and typewriter variants in the text.

static string
roman_fix (string family, string variant= "rm", string shape= "right") {
  if (!occurs ("roman", family)) return family;
  array<string> a= trimmed_tokenize (family, ","), r;
  for (int i= 0; i < N(a); i++) {
    string item= a[i];
    int pos= search_forwards ("=", item);
    string head= pos < 0? string (""): item (0, pos+1);
    string tail= pos < 0? item: item (pos+1, N(item));
    if (tail == "roman") {
      if (starts (shape, "math")) tail= "Latin Modern Roman";
      else if (variant == "ss") tail= "Latin Modern Sans";
      else if (variant == "tt") tail= "Latin Modern Mono";
      else tail= "Latin Modern Roman";
    }
    r << (head * tail);
  }
  return recompose (r, ",");
}

font
smart_font_bis (string family, string variant, string series, string shape,
                int sz, int hdpi, int vdpi) {
  if (!new_fonts) {
    font fn= find_font (family, variant, series, shape, sz, vdpi);
    if (hdpi == vdpi) return fn;
    return fn->magnify (((double) hdpi) / ((double) vdpi), 1.0);
  }
  string name=
    family * "-" * variant * "-" *
    series * "-" * shape * "-" *
    as_string (sz) * "-" * as_string (vdpi) * "-smart" *
    hand_tuned_suffix ();
  if (hdpi != vdpi)
    name=
      family * "-" * variant * "-" *
      series * "-" * shape * "-" * as_string (sz) * "-" *
      as_string (hdpi) * "-" * as_string (vdpi) * "-smart" *
      hand_tuned_suffix ();
  if (font::instances->contains (name)) return font (name);
  if (family == "Euler" || starts (family, "cal") || starts (family, "Bbb")) {
    // Tau: the families whose letters are those of another alphabet of
    // Latin Modern Math (fonts/fonts-alphabets.scm). They are found by their
    // rules, not in the database of the fonts, where "Euler" is the name
    // of another font
    if (family == "Euler" || family == "cal" || family == "Bbb" ||
        ends (family, "*")) {
      font fn= find_font (family, "rm", "medium", "right", sz, vdpi);
      if (!is_nil (fn)) {
        if (hdpi == vdpi) return fn;
        return fn->magnify (((double) hdpi) / ((double) vdpi), 1.0);
      }
    }
  }
  if (starts (family, "tc")) {
    // FIXME: temporary hack for symbols from std-symbol.ts
    font fn= find_font (family, variant, series, shape, sz, vdpi);
    if (hdpi == vdpi) return fn;
    return fn->magnify (((double) hdpi) / ((double) vdpi), 1.0);
  }
  if (starts (family, "sys-")) {
    if (family == "sys-chinese") {
      string name= default_chinese_font_name ();
      family= "cjk=" * name * ",roman";
    }
    if (family == "sys-japanese") {
      string name= default_japanese_font_name ();
      family= "cjk=" * name * ",roman";
    }
    if (family == "sys-korean") {
      string name= default_korean_font_name ();
      family= "cjk=" * name * ",roman";
    }
  }
  family= roman_fix (family, variant, shape);
  family= tex_gyre_fix (family, series, shape);
  family= kepler_fix (family, series, shape);
  //family= stix_fix (family, series, shape);
  family= math_fix (family, series, shape);
  family= profile_fix (family, variant, series, shape);
  string sh= shape;
  if (shape == "mathitalic" || shape == "mathshape") sh= "right";
  string mfam= main_family (family);
  font base_fn= closest_font (mfam, variant, series, sh, sz, vdpi);
  if (is_nil (base_fn)) return font ();
  font sec_fn= closest_font (roman_fix ("roman", "ss"), "ss", "medium",
                             "right", sz, vdpi);
  font err_fn= error_font (sec_fn);
  return make (font, name,
               tm_new<smart_font_rep> (name, base_fn, err_fn, family, variant,
                                       series, shape, sz, hdpi, vdpi));
}

font
smart_font (string family, string variant, string series, string shape,
            int sz, int dpi) {
  if (variant == "rm")
    return smart_font_bis (family, variant, series, shape, sz, dpi, dpi);
  array<string> lfn1= logical_font (family, "rm", series, shape);
  array<string> lfn2= logical_font (family, variant, series, shape);
  array<string> pfn1= search_font (lfn1, 1);
  array<string> pfn2= search_font (lfn2, 1);
  if (N(pfn1) > 0 && N(pfn2) > 0 && pfn1[0] == pfn2[0])
    return smart_font_bis (family, variant, series, shape, sz, dpi, dpi);
  font fn1= smart_font_bis (family, "rm", series, shape, sz, dpi, dpi);
  font fn2= smart_font_bis (family, variant, series, shape, sz, dpi, dpi);
  double zoom= ((double) fn1->yx) / max (((double) fn2->yx), 1.0);
  if (fn1->yx < PIXEL || fn2->yx < PIXEL) zoom= 1.0;
  // (the x-heights of a variant and of the roman font are close: a zoom far
  // from 1 is a font which was not measured right, and made the variant at
  // a resolution of 0, which ended the program)
  if (zoom < 0.2 || zoom > 5.0) {
    std_error << "Font " << fn2->res_name << " (x-height " << fn2->yx
              << ") is not scaled to " << fn1->res_name << " (x-height "
              << fn1->yx << ")\n";
    zoom= 1.0;
  }
  if (zoom > 0.975 && zoom < 1.025) return fn2;
  return fn2->magnify (zoom);
}

font
smart_font (string family, string variant, string series, string shape,
            string tfam, string tvar, string tser, string tsh,
            int sz, int dpi) {
  if (!new_fonts) return find_font (family, variant, series, shape, sz, dpi);
  if (tfam == "roman") {
    tfam= family;
    // math-stix and the math fonts of TeX Gyre are those of the text fonts
    // stix, bonum..., which their hand-tuned code recognizes by the names
    // stix-..., bonum-... (#196): as when these are the text fonts too
    if (tfam == "math-stix" || tfam == "math-bonum" ||
        tfam == "math-pagella" || tfam == "math-schola" ||
        tfam == "math-termes")
      tfam= tfam (5, N(tfam));
  }
  if (variant != "mr") {
    if (variant == "ms") tvar= "ss";
    if (variant == "mt") tvar= "tt";
  }
  // a math series other than the default overrides the text series, so
  // that math-font-series reaches the math font: a family with a real bold
  // math face (New Computer Modern Math, KpMath, XITS Math) then uses it
  // and the others are emulated as usual
  if (series != "medium") tser= series;
  if (shape == "right") tsh= "mathupright";
  return smart_font (tfam, tvar, tser, tsh, sz, dpi);
}

static string
get_string_parameter (string val, int i, string def) {
  array<string> a= trimmed_tokenize (val, ";");
  if (i < N(a)) return a[i];
  return def;
}
  
static double
get_double_parameter (string val, int i, double def) {
  array<string> a= trimmed_tokenize (val, ";");
  if (i < N(a) && is_double (a[i])) return as_double (a[i]);
  return def;
}

static void
get_length_parameter (string val, int i, double& quan, string& unit) {
  array<string> a= trimmed_tokenize (val, ";");
  if (i < N(a)) {
    string s= a[i];
    int k= N(s);
    while (k>0 && is_alpha (s[k-1])) k--;
    unit= s (k, N(s));
    quan= 0.0;
    if (is_double (s (0, k))) quan= as_double (s (0, k));
  }
}

font
apply_effects (font fn, string effects) {
  if (N(effects) == 0) return fn;
  array<string> a= trimmed_tokenize (effects, ",");
  for (int i=0; i<N(a); i++) {
    array<string> b= trimmed_tokenize (a[i], "=");
    if (N(b) == 2) {
      if (b[0] == "bold" && is_double (b[1])) {
        double emb= as_double (b[1]);
        if (emb < 1.0) emb= 1.0;
        if (emb > 5.0) emb= 5.0;
        double fat= ((emb - 1.0) * fn->wline) / fn->wfn;
        fn= poor_bold_font (fn, fat, fat);
      }
      else if (b[0] == "bbb" && is_double (b[1])) {
        double emb= as_double (b[1]);
        if (emb < 1.0) emb= 1.0;
        if (emb > 5.0) emb= 5.0;
        double penw= ((double) fn->wline) / ((double) fn->wfn);
        double penh= ((double) fn->wline) / ((double) fn->wfn);
        double fat = ((emb - 1.0) * fn->wline) / fn->wfn;
        fn= poor_bbb_font (fn, penw, penh, fat);
      }
      else if (b[0] == "slant" && is_double (b[1])) {
        double slant= as_double (b[1]);
        if (slant < -2.0) slant= -2.0;
        if (slant >  2.0) slant=  2.0;
        fn= poor_italic_font (fn, slant);
      }
      else if (b[0] == "hmagnify" && is_double (b[1])) {
        double xmag= as_double (b[1]);
        if (xmag < 0.1) xmag= 0.1;
        if (xmag > 10.0) xmag= 10.0;
        fn= poor_stretched_font (fn, xmag, 1.0);
      }
      else if (b[0] == "vmagnify" && is_double (b[1])) {
        double ymag= as_double (b[1]);
        if (ymag < 0.1) ymag= 0.1;
        if (ymag > 10.0) ymag= 10.0;
        fn= poor_stretched_font (fn, 1.0, ymag);
      }
      else if (b[0] == "hextended" && is_double (b[1])) {
        double xf= as_double (b[1]);
        if (xf < 0.1) xf= 0.1;
        if (xf > 10.0) xf= 10.0;
        fn= poor_extended_font (fn, xf);
      }
      /*
      else if (b[0] == "vextended" && is_double (b[1])) {
        double yf= as_double (b[1]);
        if (yf < 0.1) yf= 0.1;
        if (yf > 10.0) yf= 10.0;
        fn= poor_vextended_font (fn, yf);
      }
      */
      else if (b[0] == "mono" && is_double (b[1])) {
        double Mmag= as_double (b[1]);
        if (Mmag < 0.1) Mmag= 0.1;
        if (Mmag > 10.0) Mmag= 10.0;
        fn= poor_mono_font (fn, Mmag, Mmag);
      }
      else if (b[0] == "degraded") {
        double threshold= get_double_parameter (b[1], 0, 0.666);
        double freq     = get_double_parameter (b[1], 1, 1.0);
        if (threshold < 0.01) threshold= 0.01;
        if (threshold > 0.99) threshold= 0.99;
        if (freq < 0.10) freq= 0.10;
        if (freq > 10.0) freq= 10.0;
        tree kind= tuple ("degraded", as_string (threshold), as_string (freq));
        fn= poor_distorted_font (fn, kind);
      }
      else if (b[0] == "distorted") {
        double strength= get_double_parameter (b[1], 0, 1.0);
        double freq    = get_double_parameter (b[1], 1, 1.0);
        if (strength < 0.1) strength= 0.1;
        if (strength > 9.9) strength= 9.9;
        if (freq < 0.10) freq= 0.10;
        if (freq > 10.0) freq= 10.0;
        tree kind= tuple ("distorted", as_string (strength), as_string (freq));
        fn= poor_distorted_font (fn, kind);
      }
      else if (b[0] == "gnawed") {
        double strength= get_double_parameter (b[1], 0, 1.0);
        double freq    = get_double_parameter (b[1], 1, 1.0);
        if (strength < 0.1) strength= 0.1;
        if (strength > 9.9) strength= 9.9;
        if (freq < 0.10) freq= 0.10;
        if (freq > 10.0) freq= 10.0;
        tree kind= tuple ("gnawed", as_string (strength), as_string (freq));
        fn= poor_distorted_font (fn, kind);
      }
      else if (b[0] == "blurred") {
        double rad_val = 1.0;
        string rad_unit= "pt";
        get_length_parameter (b[1], 0, rad_val, rad_unit);
        if (rad_unit == "pt") rad_val= rad_val / fn->size;
        if (rad_val < 0.01) rad_val= 0.01;
        if (rad_val > 1.00) rad_val= 1.00;
        tree kind= tuple ("blurred", as_string (rad_val));
        fn= poor_effected_font (fn, kind);
      }
      else if (b[0] == "enhanced") {
        double rad_val = 1.0;
        string rad_unit= "pt";
        get_length_parameter (b[1], 0, rad_val, rad_unit);
        string shadow  = get_string_parameter (b[1], 1, "black");
        string sunny   = get_string_parameter (b[1], 2, "white");
        if (rad_unit == "pt") rad_val= rad_val / fn->size;
        if (rad_val < 0.01) rad_val= 0.01;
        if (rad_val > 1.00) rad_val= 1.00;
        double m= sqrt (0.5);
        tree kind1= tuple ("blurred", as_string (rad_val),
                           as_string (m*rad_val), as_string (-m*rad_val));
        font blurred1= poor_effected_font (fn, kind1);
        font fn1= recolored_font (blurred1, shadow);
        tree kind2= tuple ("blurred", as_string (rad_val),
                           as_string (-m*rad_val), as_string (m*rad_val));
        font blurred2= poor_effected_font (fn, kind2);
        font fn2= recolored_font (blurred2, sunny);
        array<font> a; a << fn1 << fn2 << fn;
        fn= superposed_font (a, 2);
      }
    }
  }
  return fn;
}
