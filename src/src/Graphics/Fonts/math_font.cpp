
/******************************************************************************
* MODULE     : math_font.cpp
* DESCRIPTION: the font used for mathematical typesetting is actually a list
*              of several fonts, which may be specified by the user.
*              If a symbol needs to printed, we search in the list
*              for a font which is capable of printing it.
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "font.hpp"
#include "translator.hpp"
#include "convert.hpp"
#include "file.hpp"

bool operator == (font fn1, font fn2) { return fn1.rep == fn2.rep; }
bool operator != (font fn1, font fn2) { return fn1.rep != fn2.rep; }

/******************************************************************************
* The compound font class
******************************************************************************/

struct math_font_rep: font_rep {
  tree         def;
  font         base_fn;
  font         error_fn;
  translator   math;
  translator   rubber;
  translator   italic;
  array<tree>  font_name;
  array<font>  font_table;
  array<tree>  rubber_name;
  array<font>  rubber_table;
  double       hzf;
  double       vzf;

  math_font_rep (string name, scheme_tree t, font base, font error,
                 double hzf, double vzf);
  void   init_font (int fn_nr, font& fn);
  void   search_font (string& s, font& fn);
  bool   supports (string c);
  void   get_extents (string s, metric& ex);
  void   get_xpositions (string s, SI* xpos);
  void   draw_fixed (renderer ren, string s, SI x, SI y);
  void   draw_fixed (renderer ren, string s, SI x, SI y, SI xk);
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
  SI     get_wide_correction  (string s, int mode);
};

math_font_rep::math_font_rep (
  string name, scheme_tree t, font base, font error, double hzf2, double vzf2):
    font_rep (name, base), def (t), base_fn (base), error_fn (error),
    math (load_translator (as_string (t[1][0]))),
    rubber (load_translator (as_string (t[2][0]))),
    italic (load_translator ("italic")),
    font_name (N(t[1])-1), font_table (N(t[1])-1),
    rubber_name (N(t[2])-1), rubber_table (N(t[2])-1),
    hzf (hzf2), vzf (vzf2)
{
  int i;
  for (i=1; i<N(t[1]); i++)
    font_name[i-1]= t[1][i];
  for (i=1; i<N(t[2]); i++)
    rubber_name[i-1]= t[2][i];
}

/******************************************************************************
* Find the font and the corresponding character
******************************************************************************/

// The name of section k of a translator made of sections ([cmr] [cmmi]...,
// each one a font of 256 codes); "" for another translator
static string
translator_section (string name, int k) {
  static hashmap<string,tree> sections ((tree (TUPLE)));
  if (!sections->contains (name)) {
    tree r (TUPLE);
    string s;
    url u ("$TEXMACS_HOME_PATH/fonts/enc:$TEXMACS_PATH/fonts/enc",
           name * ".enc");
    if (!load_string (u, s, false)) {
      int i= 0, n= N(s);
      while (i < n) {
        if (s[i] == '[') {
          int j= ++i;
          while (i < n && s[i] != ']') i++;
          r << tree (s (j, i));
          i++;
        }
        else if (s[i] == ' ' || s[i] == '\n' || s[i] == '\t' ||
                 s[i] == '\r') i++;
        else { r= tree (TUPLE); break; }
      }
    }
    sections (name)= r;
  }
  tree r= sections [name];
  return (k >= 0 && k < N(r))? as_string (r[k]): string ("");
}

void
math_font_rep::init_font (int fn_nr, font& fn) {
  tree t= font_name [fn_nr];
  if (is_tuple (t, "virtual", 3))
    fn= virtual_font (this, as_string (t[1]), as_int (t[2]),
		      (int) tm_round (as_int (t[3]) * hzf),
                      (int) tm_round (as_int (t[3]) * vzf), false);
  else
    fn= find_magnified_font (t, hzf, vzf);
  ASSERT (!is_nil (fn), "font not found");
  // (the codes drawn, for the text of a PDF: those of the section of the
  // translator for this font, [cmmi] in math.enc)
  if (!is_tuple (t, "virtual", 3))
    fn->add_glyph_encoding (translator_section (as_string (def[1][0]),
                                                fn_nr));
  fn->copy_math_pars (base_fn);
  font_table [fn_nr]= fn;
}

void
math_font_rep::search_font (string& s, font& fn) {
  // FIXME: the commented code is not efficient enough
  //if (N(s) >= 4 && s[0] == '<' && s[1] == 'n' && s[2] == 'o')
  //  if (s == "<noplus>" || s == "<nocomma>" || s == "<nospace>" ||
  //      s == "<nobracket>" || s == "<nosymbol>")
  //    s = "";
  if ((N(s)>=9) && is_digit (s[N(s)-2])) {
    int i;
    for (i=N(s)-1; i>0; i--)
      if (s[i]=='-') break;
    if (i>0 && s[i-1] == '-') i--;
    if (i>0) {
      string root= s(0,i) * ">";
      int c= rubber->dict [root];
      if ((c!=-1) && (s (N(s)-3, N(s)) != "-0>")) {
        int fn_nr= c/256;
        if (is_nil (rubber_table [fn_nr])) {
          fn= find_magnified_font (rubber_name [fn_nr], hzf, vzf);
          ASSERT (!is_nil (fn), "font not found");
          fn->yfrac= base_fn->yfrac;
          // fn->copy_math_pars (base_fn);
          rubber_table [fn_nr]= fn;
        }
        else fn= rubber_table [fn_nr];
        return;
      }
      c= math->dict [s(0,i) * "-#>"];
      if (c != -1) {
        int fn_nr= c/256;
        fn= font_table [fn_nr];
        if (is_nil (fn)) init_font (fn_nr, fn);
        s= string ((char) (c&255)) * s (i+1, N(s));
        return;
      }
    }
  }
  
  int c= math->dict [s];
  if (c != -1) { 
    int fn_nr= c/256;
    fn= font_table [fn_nr];
    if (is_nil (fn)) init_font (fn_nr, fn);
    s= string ((char) (c&255));
  }
  else {
    int i, n= N(s);
    for (i=0; i<n; i++)
      if ((!is_digit (s[i])) &&
          (!is_alpha (s[i])) &&
          (s[i] != '.') && (s[i] != '\\') && (s[i] != '_'))
      {
        fn= error_fn;
        return;
      }
    fn= base_fn;
  }
}

/******************************************************************************
* Getting extents and drawing strings
******************************************************************************/

bool
math_font_rep::supports (string c) {
  font fn;
  search_font (c, fn);
  return fn.operator -> () != error_fn.operator -> ();
}

void
math_font_rep::get_extents (string s, metric& ex) {
  font fn;
  search_font (s, fn);
  fn->get_extents (s, ex);
}

void
math_font_rep::get_xpositions (string s, SI* xpos) {
  if (s == "") return;
  font fn;
  string r= s;
  search_font (r, fn);
  if (r == s) fn->get_xpositions (s, xpos);
  else if (N(r) != 1) font_rep::get_xpositions (s, xpos);
  else {
    int i, n=N(s);
    for (i=1; i<n; i++) xpos[i]= 0;
    fn->get_xpositions (r, xpos+n-1);
  }
}

// A symbol or a letter drawn with one glyph stands for itself, for the
// text of a PDF: x of cmmib is x in the bold math font and <b-x> in the
// math font (#950; see renderer_rep::begin_glyph_source), and the TeX
// fonts of a math font, of any kind, do not say their letters themselves.
// (A sign is not what it is in a text: - is a minus, ' a prime; the map
// of the font which draws it says that.)
static bool
says_symbol (renderer ren, string orig, string s) {
  if (N(s) != 1) return false;
  bool sym= N(orig) > 2 && orig[0] == '<' && orig[N(orig)-1] == '>';
  bool alnum= N(orig) == 1 && (is_alpha (orig[0]) || is_digit (orig[0]));
  return (sym || alnum) && ren->is_printer ();
}

// A wide character drawn by a font of the math font as a size of its own
// (<wide-overbrace-5> as the 5th size of rubber-overbrace-# of a virtual
// font): its name, which that font no longer has, for the text of a PDF
// (#1082, virtual_font_rep::draw_fixed)
static bool
says_rubber (renderer ren, string orig, string s) {
  return N(s) > 1 && s != orig && ren->is_printer () &&
         (starts (orig, "<wide-") || starts (orig, "<rubber-"));
}

void
math_font_rep::draw_fixed (renderer ren, string s, SI x, SI y) {
  font fn;
  string orig= s;
  search_font (s, fn);
  bool say= says_symbol (ren, orig, s) || says_rubber (ren, orig, s);
  if (say) ren->begin_glyph_source (orig);
  fn->draw_fixed (ren, s, x, y);
  if (say) ren->end_glyph_source ();
}

void
math_font_rep::draw_fixed (renderer ren, string s, SI x, SI y, SI xk) {
  font fn;
  string orig= s;
  search_font (s, fn);
  bool say= says_symbol (ren, orig, s) || says_rubber (ren, orig, s);
  if (say) ren->begin_glyph_source (orig);
  fn->draw_fixed (ren, s, x, y, xk);
  if (say) ren->end_glyph_source ();
}

font
math_font_rep::magnify (double zoomx, double zoomy) {
  return math_font (def, base_fn->magnify (zoomx, zoomy),
                    error_fn->magnify (zoomx, zoomy),
                    hzf * zoomx, vzf * zoomy);
}

void
math_font_rep::advance_glyph (string s, int& pos, bool ligf) {
  if (pos >= N(s)) return;
  int i= pos;
  tm_char_forwards (s, i);
  string ss= s (pos, i);
  font fn;
  search_font (ss, fn);
  return fn->advance_glyph (s, pos, ligf);
}

glyph
math_font_rep::get_glyph (string s) {
  font fn;
  search_font (s, fn);
  return fn->get_glyph (s);
}

int
math_font_rep::index_glyph (string s, font_metric& fnm, font_glyphs& fng) {
  font fn;
  search_font (s, fn);
  return fn->index_glyph (s, fnm, fng);
}

/******************************************************************************
* Metric properties
******************************************************************************/

double
math_font_rep::get_left_slope  (string s) {
  if (italic->dict->contains (s) || ((N(s) >= 2) && (s[0] != '<'))) {
    font fn;
    search_font (s, fn);
    return fn->get_left_slope (s);
  }
  else return 0;
}

double
math_font_rep::get_right_slope (string s) {
  if (italic->dict->contains (s) || ((N(s) >= 2) && (s[0] != '<'))) {
    font fn;
    search_font (s, fn);
    return fn->get_right_slope (s);
  }
  else return 0;
}

SI
math_font_rep::get_left_correction  (string s) {
  font fn;
  search_font (s, fn);
  return fn->get_left_correction (s);
}

SI
math_font_rep::get_right_correction (string s) {
  font fn;
  search_font (s, fn);
  return fn->get_right_correction (s);
}

SI
math_font_rep::get_lsub_correction  (string s) {
  font fn;
  search_font (s, fn);
  return fn->get_lsub_correction (s);
}

SI
math_font_rep::get_lsup_correction  (string s) {
  font fn;
  search_font (s, fn);
  return fn->get_lsup_correction (s);
}

SI
math_font_rep::get_rsub_correction (string s) {
  font fn;
  search_font (s, fn);
  return fn->get_rsub_correction (s);
}

SI
math_font_rep::get_rsup_correction (string s) {
  font fn;
  search_font (s, fn);
  return fn->get_rsup_correction (s);
}

SI
math_font_rep::get_wide_correction (string s, int mode) {
  font fn;
  search_font (s, fn);
  return fn->get_wide_correction (s, mode);
}

/******************************************************************************
* User interface
******************************************************************************/

font
math_font (scheme_tree t, font base_fn, font error_fn,
           double hzf, double vzf)
{
  string full_name= "compound-" * scheme_tree_to_string (t);
  if (hzf != 1.0) full_name= full_name * "-hzoom=" * as_string (hzf);
  if (vzf != hzf) full_name= full_name * "-vzoom=" * as_string (vzf);
  return make (font, full_name,
	       tm_new<math_font_rep> (full_name, t, base_fn, error_fn,
                                      hzf, vzf));
}
