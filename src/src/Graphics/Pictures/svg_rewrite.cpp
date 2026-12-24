
/******************************************************************************
* MODULE     : svg_rewrite.cpp
* DESCRIPTION: rewriting SVG for the renderers which miss some of its features
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "svg_rewrite.hpp"
#include "analyze.hpp"
#include "hashmap.hpp"
#include "tree.hpp"
#include "iterator.hpp"
#include "math_util.hpp"
#include "tm_timer.hpp"
#include <algorithm>
#include <vector>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/******************************************************************************
* The cost of a rewriting
*
* Every pass charges the work it does (elements visited, pieces made) and
* the text it makes to one meter, whose capacity grows with the size of the
* file. When the meter runs out, the passes stop and the file is left
* exactly as it was: what would cost more than its size warrants is drawn
* as the renderer drew it before. The meter also stops after a second
* (SVG_MAX_TIME), whatever was charged. The recursions are bounded by the depth
* of the file (SVG_MAX_DEPTH) and by svg_frames.
******************************************************************************/

static double svg_work_left= 0;    // units of work (an element, a piece...)
static double svg_bytes_left= 0;   // bytes of text which may still be made
static time_t svg_deadline= 0;     // and a time limit, whatever was charged
static double svg_since= 0;        // work charged since the clock was read

static inline bool
svg_charge (double work) {
  if (svg_work_left < 0) return false;
  svg_work_left -= work;
  // the charges estimate the work; the clock bounds it, so that work which
  // an estimate misses cannot run away (every loop charges something). It
  // is read after so much work, a big charge reading it at once
  svg_since += work + 1;
  if (svg_since >= 50000) {
    svg_since= 0;
    if (texmacs_time () > svg_deadline) svg_work_left= -1;
  }
  return svg_work_left >= 0;
}

static inline bool
svg_out () {
  return svg_work_left < 0 || svg_bytes_left < 0;
}

// the time a rewriting may take at most, in milliseconds
#define SVG_MAX_TIME 1000

// the biggest file rewritten, in bytes: the parse alone of a bigger one
// takes much of the time and of the memory (the tree is not metered)
#define SVG_MAX_SIZE 16000000

// the deepest recursion of a pass through <use>s (each hop goes on with the
// elements of what it refers to)
#define SVG_MAX_FRAMES 2000

/******************************************************************************
* A light tree of the XML of an SVG file
*
* An element is (tuple name (tuple key1 val1 ...) child1 ...), everything
* else (text, comments, processing instructions, CDATA, the doctype) is an
* atomic tree holding its text as it was. The values of the attributes are
* kept as they are written (entities included), so that printing the tree
* gives back the file, but for the quotes and the spaces between attributes.
******************************************************************************/

static bool
svg_name_char (char c) {
  return is_alpha (c) || is_digit (c) || c == ':' || c == '-' ||
         c == '_' || c == '.' || ((unsigned char) c) >= 128;
}

static bool
svg_space (char c) {
  return c == ' ' || c == '\t' || c == '\n' || c == '\r';
}

static bool
svg_starts (string s, int i, const char* what) {
  int n= strlen (what);
  if (i + n > N(s)) return false;
  for (int k= 0; k < n; k++)
    if (s[i+k] != what[k]) return false;
  return true;
}

// the most attributes an element of a file rewritten may have (the passes
// look at them often; files with more are left as they are)
#define SVG_MAX_ATTRS 1000

// the deepest nesting of elements rewritten (the passes recurse; MuPDF
// itself refuses more than 4096 levels)
#define SVG_MAX_DEPTH 1000

// false when s is not well formed enough to be printed back, or too deep
static bool
svg_parse (string s, tree& doc) {
  doc= tree (TUPLE, tree ("#document"), tree (TUPLE));
  array<tree> st (SVG_MAX_DEPTH + 1);
  int d= 0;  // the stack is st[0..d]
  st[0]= doc;
  int i= 0, n= N(s);
  while (i < n) {
    tree& top= st[d];
    if (s[i] != '<') {
      int j= i;
      while (j < n && s[j] != '<') j++;
      top << tree (s (i, j));
      i= j;
      continue;
    }
    const char* close= NULL;
    if (svg_starts (s, i, "<!--")) close= "-->";
    else if (svg_starts (s, i, "<![CDATA[")) close= "]]>";
    else if (svg_starts (s, i, "<?")) close= "?>";
    if (close != NULL) {
      int j= search_forwards (close, i + 2, s);
      if (j < 0) return false;
      j += strlen (close);
      top << tree (s (i, j));
      i= j;
      continue;
    }
    if (svg_starts (s, i, "<!")) {
      // a doctype, maybe with an internal subset in brackets
      int j= i + 2, depth= 0;
      while (j < n && (s[j] != '>' || depth > 0)) {
        if (s[j] == '[') depth++;
        else if (s[j] == ']') depth--;
        else if (s[j] == '"' || s[j] == '\'') {
          char q= s[j++];
          while (j < n && s[j] != q) j++;
        }
        j++;
      }
      if (j >= n) return false;
      top << tree (s (i, j + 1));
      i= j + 1;
      continue;
    }
    if (svg_starts (s, i, "</")) {
      int j= search_forwards (">", i, s);
      if (j < 0 || d == 0) return false;
      string name= trim_spaces (s (i + 2, j));
      if (name != top[0]->label) return false;
      st[d]= tree ();
      d--;
      i= j + 1;
      continue;
    }
    int j= i + 1;
    while (j < n && svg_name_char (s[j])) j++;
    if (j == i + 1) return false;
    tree el (TUPLE, tree (s (i + 1, j)), tree (TUPLE));
    bool empty= false;
    while (true) {
      while (j < n && svg_space (s[j])) j++;
      if (j >= n) return false;
      if (s[j] == '>') { j++; break; }
      if (s[j] == '/' && j + 1 < n && s[j+1] == '>') { j += 2; empty= true; break; }
      int k= j;
      while (k < n && svg_name_char (s[k])) k++;
      if (k == j) return false;
      string key= s (j, k);
      while (k < n && svg_space (s[k])) k++;
      if (k >= n || s[k] != '=') return false;
      k++;
      while (k < n && svg_space (s[k])) k++;
      if (k >= n || (s[k] != '"' && s[k] != '\'')) return false;
      char q= s[k];
      int e= k + 1;
      while (e < n && s[e] != q) e++;
      if (e >= n) return false;
      if (N(el[1]) >= 2 * SVG_MAX_ATTRS) return false;
      el[1] << tree (key) << tree (s (k + 1, e));
      j= e + 1;
    }
    top << el;
    if (!empty) {
      if (d >= SVG_MAX_DEPTH) return false;
      st[++d]= el;
    }
    i= j;
  }
  return d == 0;
}

static void
svg_print (tree t, string& r, int limit) {
  if (N(r) > limit) return; // too big: the caller gives up
  if (is_atomic (t)) { r << t->label; return; }
  bool doc= (t[0]->label == "#document");
  if (!doc) {
    r << "<" << t[0]->label;
    tree a= t[1];
    for (int i= 0; i+1 < N(a); i += 2) {
      string v= a[i+1]->label;
      string q= (search_forwards ("\"", 0, v) >= 0? string ("'"): string ("\""));
      r << " " << a[i]->label << "=" << q << v << q;
    }
    if (N(t) == 2) { r << "/>"; return; }
    r << ">";
  }
  for (int k= 2; k < N(t); k++) svg_print (t[k], r, limit);
  if (!doc) r << "</" << t[0]->label << ">";
}

static inline bool
is_element (tree t) {
  return is_compound (t);
}

static inline string
el_name (tree t) {
  return t[0]->label;
}

static bool
has_attr (tree t, string k) {
  tree a= t[1];
  for (int i= 0; i+1 < N(a); i += 2)
    if (a[i]->label == k) return true;
  return false;
}

static string
get_attr (tree t, string k) {
  tree a= t[1];
  for (int i= 0; i+1 < N(a); i += 2)
    if (a[i]->label == k) return a[i+1]->label;
  return "";
}

static void
set_attr (tree t, string k, string v) {
  tree& a= t[1];
  for (int i= 0; i+1 < N(a); i += 2)
    if (a[i]->label == k) { a[i+1]= tree (v); return; }
  a << tree (k) << tree (v);
}

static void
remove_attr (tree t, string k) {
  tree a= t[1], r (TUPLE);
  for (int i= 0; i+1 < N(a); i += 2)
    if (a[i]->label != k) r << a[i] << a[i+1];
  t[1]= r;
}

// the declarations of a style attribute: split at the semicolons which are
// neither in quotes nor the end of an entity (&quot;)
static array<string>
style_split (string style) {
  // (every look at a style goes through here: charged by its size, and
  // not split when the meter cannot pay)
  array<string> r;
  if (!svg_charge (1 + N(style) / 16)) return r;
  int i= 0, b= 0, n= N(style), amp= -1;
  char q= 0;
  for (i= 0; i < n; i++) {
    char c= style[i];
    if (q != 0) { if (c == q) q= 0; continue; }
    if (c == '"' || c == '\'') { q= c; continue; }
    if (c == '&') { amp= i; continue; }
    if (c == ';') {
      if (amp >= 0) {
        bool entity= (i > amp + 1);
        for (int k= amp + 1; k < i; k++)
          if (!is_alpha (style[k]) && !is_digit (style[k]) && style[k] != '#')
            entity= false;
        amp= -1;
        if (entity) continue;
      }
      r << style (b, i);
      b= i + 1;
    }
    else if (!is_alpha (c) && !is_digit (c) && c != '#') amp= -1;
  }
  if (b < n) r << style (b, n);
  return r;
}

// the value of the property p in a style attribute ("" when absent)
// (the last declaration of p, as QtSvg reads it; with @raw, without the
// spaces before the value only, as QtSvg keeps it)
static string
style_property (string style, string p, bool raw= false) {
  array<string> l= style_split (style);
  for (int i= N(l) - 1; i >= 0; i--) {
    int c= search_forwards (":", 0, l[i]);
    if (c < 0) continue;
    if (trim_spaces (l[i] (0, c)) == p) {
      string v= l[i] (c + 1, N(l[i]));
      // (an empty declaration at the end of the style is dropped, as QtSvg
      // does; followed by a semicolon, QtSvg takes the rest for its value:
      // with @raw, the semicolon is given, which is not read)
      if (trim_spaces (v) == "") {
        if (raw && (i < N(l) - 1 ||
                    trim_spaces (style) [N(trim_spaces (style)) - 1] == ';'))
          return ";";
        continue;
      }
      if (!raw) return trim_spaces (v);
      int j= 0;
      while (j < N(v) && (v[j] == ' ' || v[j] == '\t' || v[j] == '\n' ||
                          v[j] == '\r')) j++;
      return v (j, N(v));
    }
  }
  return "";
}

// the property p of an element, from its attribute or from its style
static string
get_property (tree t, string p) {
  string v= style_property (get_attr (t, "style"), p);
  if (v != "") return v;
  return trim_spaces (get_attr (t, p));
}

static string
href_of (tree t) {
  string h= get_attr (t, "href"); // SVG 2: href wins over xlink:href
  if (h == "") h= get_attr (t, "xlink:href");
  return trim_spaces (h);
}

static void
collect_ids (tree t, hashmap<string,tree>& ids) {
  if (!is_element (t)) return;
  string id= get_attr (t, "id");
  if (id != "" && !ids->contains (id)) ids (id)= t;
  for (int k= 2; k < N(t); k++) collect_ids (t[k], ids);
}

// the size of t once printed (about), charged as work
static double
tree_bytes (tree t) {
  if (!is_element (t)) { svg_charge (1); return N(t->label); }
  svg_charge (1 + N(t[1]) / 2);
  double r= 2 * N(t[0]->label) + 5;
  tree a= t[1];
  for (int i= 0; i+1 < N(a); i += 2) r += N(a[i]->label) + N(a[i+1]->label) + 4;
  for (int k= 2; k < N(t); k++) r += tree_bytes (t[k]);
  return r;
}

// bytes which a pass is about to make: false when the meter cannot pay
static bool
svg_take_bytes (double bytes) {
  svg_bytes_left -= bytes;
  return svg_bytes_left >= 0;
}

/******************************************************************************
* Numbers
******************************************************************************/

// reads a number at i (after spaces and commas); false when there is none
static bool
read_number (string s, int& i, double& x) {
  int n= N(s);
  while (i < n && (svg_space (s[i]) || s[i] == ',')) i++;
  int b= i, j= i;
  if (j < n && (s[j] == '+' || s[j] == '-')) j++;
  bool digits= false;
  while (j < n && is_digit (s[j])) { j++; digits= true; }
  if (j < n && s[j] == '.') {
    j++;
    while (j < n && is_digit (s[j])) { j++; digits= true; }
  }
  if (!digits) return false;
  if (j < n && (s[j] == 'e' || s[j] == 'E')) {
    int k= j + 1;
    if (k < n && (s[k] == '+' || s[k] == '-')) k++;
    if (k < n && is_digit (s[k])) {
      while (k < n && is_digit (s[k])) k++;
      j= k;
    }
  }
  c_string cs (s (b, j));
  x= strtod ((char*) cs, NULL);
  i= j;
  return true;
}

// The units of lengths as the renderer converts them into user units: the
// rewritten file must be drawn as the renderer draws the parts which are
// left as they are (#1081). QtSvg (qsvghandler.cpp, parseLength and
// convertToPixels) reads the font-size and the x and y of a <text>: from
// 6.2.1 on, 1pt as 1.25, 1in as 90, 1mm as 3.543307, 1cm as 35.43307, pc,
// px and % as the number; before, every unit as the number. It reads em
// and ex as 0 (the "e" is taken for an exponent).
struct svg_units {
  double pt, pc, mm, cm, in;
};
static const svg_units qtsvg_units= { 1.25, 1.0, 3.543307, 35.43307, 90.0 };
static const svg_units qtsvg_old_units= { 1.0, 1.0, 1.0, 1.0, 1.0 };
// those of the text (SVG_TEXT_RUNS), set by svg_rewrite
static svg_units text_units= qtsvg_units;

// a length in user units: a number, maybe with px or a unit of @u, or (when
// @em, the font size, is positive) em; false for anything else (lists,
// percentages, ex...)
static bool
read_length (string s, double& x, const svg_units& u, double em= -1.0) {
  s= trim_spaces (s);
  int i= 0;
  if (!read_number (s, i, x)) return false;
  string un= s (i, N(s));
  if (un == "" || un == "px") return true;
  if (un == "pt") { x *= u.pt; return true; }
  if (un == "pc") { x *= u.pc; return true; }
  if (un == "mm") { x *= u.mm; return true; }
  if (un == "cm") { x *= u.cm; return true; }
  if (un == "in") { x *= u.in; return true; }
  if (un == "em" && em > 0) { x *= em; return true; }
  return false;
}

// a length of text, as the renderer of the text reads it
static bool
read_length (string s, double& x, double em= -1.0) {
  return read_length (s, x, text_units, em);
}

// MuPDF (svg-parse.c, svg_parse_length) reads 1pt as 1 user unit, 1pc as
// 12, 1in as 72, 1mm as 2.83464567, 1cm as 28.3464567, em and ex relative
// to its font size (not read here)
static const svg_units mupdf_units= { 1.0, 12.0, 2.83464567, 28.3464567,
                                      72.0 };

// a length of a shape, a dash or a pattern (SVG_DASHES, SVG_PATTERNS, which
// are for MuPDF), as MuPDF reads it
static bool
read_shape_length (string s, double& x, bool strict= true) {
  // (MuPDF reads nothing after the unit, not even a space: such a length
  // is 0 there, and the shape is left to it; not @strict, in the content
  // of a <pattern>, which MuPDF does not read)
  int n= N(s);
  if (strict && n > 0 && (s[n-1] == ' ' || s[n-1] == '\t' || s[n-1] == '\n' ||
                s[n-1] == '\r')) return false;
  return read_length (s, x, mupdf_units);
}

static string
as_svg_number (double x) {
  char buf[64];
  if (x != x) x= 0.0;
  snprintf (buf, sizeof (buf), "%.10g", x);
  string r (buf);
  if (search_forwards ("e", 0, r) < 0 && search_forwards (".", 0, r) >= 0) {
    int n= N(r);
    while (n > 0 && r[n-1] == '0') n--;
    if (n > 0 && r[n-1] == '.') n--;
    r= r (0, n);
  }
  if (r == "-0") r= "0";
  return r;
}

/******************************************************************************
* currentColor
******************************************************************************/

static bool
has_current_color (string v) {
  return search_forwards ("currentcolor", 0, locase_all (v)) >= 0;
}

// the attributes in which currentColor stands for a colour (not a class or
// an id which happens to contain the word)
static bool
is_paint_attr (string k) {
  return k == "fill" || k == "stroke" || k == "stop-color" ||
         k == "flood-color" || k == "lighting-color" || k == "style" ||
         k == "color";
}

static string
replace_current_color (string v, string col) {
  string l= locase_all (v), r;
  int i= 0;
  while (true) {
    int j= search_forwards ("currentcolor", i, l);
    if (j < 0) break;
    r << v (i, j) << col;
    i= j + 12;
  }
  r << v (i, N(v));
  return r;
}

// does t, or what its <use>s refer to, paint in currentColor? The answer
// for each element referred to is remembered (memo: 1 yes, 0 no or being
// computed), so that each is looked at once
static bool
uses_current_color (tree t, hashmap<string,tree>& ids,
                    hashmap<string,int>& memo, int frames= 0);

// the same for the element of id (remembered)
static bool
id_uses_current_color (string id, hashmap<string,tree>& ids,
                       hashmap<string,int>& memo, int frames) {
  if (!ids->contains (id)) return false;
  if (!memo->contains (id)) {
    memo (id)= 0;
    memo (id)= uses_current_color (ids[id], ids, memo, frames + 1)? 1: 0;
  }
  return memo[id] == 1;
}

static bool
uses_current_color (tree t, hashmap<string,tree>& ids,
                    hashmap<string,int>& memo, int frames) {
  // too deep (a chain of <use>s): counted as no, the <use> stays as it is
  if (!is_element (t) || frames > SVG_MAX_FRAMES || !svg_charge (1))
    return false;
  tree a= t[1];
  for (int i= 0; i+1 < N(a); i += 2)
    if (is_paint_attr (a[i]->label)) {
      if (!svg_charge (1 + N(a[i+1]->label) / 32)) return false;
      if (has_current_color (a[i+1]->label)) return true;
    }
  if (el_name (t) == "use") {
    string h= href_of (t);
    if (N(h) > 1 && h[0] == '#' &&
        id_uses_current_color (h (1, N(h)), ids, memo, frames)) return true;
  }
  for (int k= 2; k < N(t); k++)
    if (uses_current_color (t[k], ids, memo, frames + 1)) return true;
  return false;
}

static void
strip_ids (tree t) {
  if (!is_element (t)) return;
  if (has_attr (t, "id")) remove_attr (t, "id");
  for (int k= 2; k < N(t); k++) strip_ids (t[k]);
}

// currentColor is the colour inherited where an element is drawn: through a
// <use>, the colour of the <use>. Each element painted in it and drawn by
// <use>s is cloned once per colour it is drawn in (one marker of gnuplot
// per colour of a curve), currentColor resolved in the clone, and the <use>s
// refer to their clone; the clones go in a <defs> at the start of the file.
// Elsewhere currentColor is replaced by the inherited colour, where known.
struct svg_cc {
  hashmap<string,tree> ids;
  hashmap<string,int> memo;        // see uses_current_color
  hashmap<string,string> clones;   // "id|colour" -> id of the clone
  tree defs;                       // the clones
  int serial;
  bool changed;
};

// t refers to the element of id nid instead
static void
retarget (tree t, string nid) {
  if (has_attr (t, "href")) set_attr (t, "href", "#" * nid);
  if (has_attr (t, "xlink:href")) set_attr (t, "xlink:href", "#" * nid);
}

// hops: the clones being made around t; frames: the depth of the recursion
static void
resolve_current_color (tree t, string col, svg_cc& C, int hops, int frames) {
  if (!is_element (t) || frames > SVG_MAX_FRAMES || !svg_charge (1)) return;
  string c= get_property (t, "color");
  if (c != "" && c != "inherit" && !has_current_color (c)) col= c;
  if (col != "") {
    tree& a= t[1];
    for (int i= 1; i < N(a); i += 2)
      if (is_paint_attr (a[i-1]->label) && has_current_color (a[i]->label)) {
        if (!svg_take_bytes (N(a[i]->label) + N(col)) ||
            !svg_charge (1 + N(a[i]->label) / 32)) return;
        a[i]= tree (replace_current_color (a[i]->label, col));
        C.changed= true;
      }
  }
  if (el_name (t) == "use" && col != "" && hops < 16) {
    string h= href_of (t);
    if (N(h) > 1 && h[0] == '#' && C.ids->contains (h (1, N(h)))) {
      string id= h (1, N(h));
      tree target= C.ids[id];
      string tn= el_name (target);
      string key= id * "|" * col;
      if (C.clones->contains (key)) {
        retarget (t, C.clones[key]);
        C.changed= true;
      }
      else if (tn != "svg" && tn != "symbol" &&
               id_uses_current_color (id, C.ids, C.memo, frames) &&
               !svg_out () && svg_take_bytes (tree_bytes (target)) &&
               !svg_out ()) {
        tree cl= copy (target);
        strip_ids (cl);
        string nid;
        do nid= "tm-cc-" * as_string (C.serial++);
        while (C.ids->contains (nid));
        set_attr (cl, "id", nid);
        C.clones (key)= nid; // before the clone itself: cycles end here
        resolve_current_color (cl, col, C, hops + 1, frames + 1);
        C.defs << cl;
        retarget (t, nid);
        C.changed= true;
      }
    }
  }
  for (int k= 2; k < N(t); k++)
    resolve_current_color (t[k], col, C, hops, frames + 1);
}

static void
current_color (tree doc, bool& changed) {
  // the root <svg>
  int rk= -1;
  for (int k= 2; k < N(doc); k++)
    if (is_element (doc[k])) { rk= k; break; }
  if (rk < 0 || el_name (doc[rk]) != "svg") return;
  tree root= doc[rk];
  svg_cc C;
  C.memo= hashmap<string,int> (0);
  collect_ids (doc, C.ids);
  C.defs= tree (TUPLE, tree ("defs"), tree (TUPLE));
  C.serial= 0;
  C.changed= false;
  // whether each element paints in currentColor, known before any of them
  // is changed (a <use> after its target, in a coloured group, would see
  // it resolved already)
  iterator<string> it= iterate (C.ids);
  while (it->busy () && !svg_out ())
    (void) id_uses_current_color (it->next (), C.ids, C.memo, 0);
  // and the clones are made from the elements as they were
  array<string> painted;
  it= iterate (C.ids);
  while (it->busy ()) {
    string id= it->next ();
    if (C.memo[id] == 1) painted << id;
  }
  for (int i= 0; i < N(painted) && !svg_out (); i++)
    if (svg_take_bytes (tree_bytes (C.ids[painted[i]])))
      C.ids (painted[i])= copy (C.ids[painted[i]]);
  resolve_current_color (doc, "", C, 0, 0);
  if (N(C.defs) > 2) {
    tree r (TUPLE, root[0], root[1]);
    r << C.defs;
    for (int k= 2; k < N(root); k++) r << root[k];
    doc[rk]= r;
  }
  if (C.changed) changed= true;
}

/******************************************************************************
* Text in runs
******************************************************************************/

static string
utf8_char (int c) {
  string r;
  if (c < 0x80) r << ((char) c);
  else if (c < 0x800) {
    r << ((char) (0xC0 | (c >> 6)));
    r << ((char) (0x80 | (c & 0x3F)));
  }
  else if (c < 0x10000) {
    r << ((char) (0xE0 | (c >> 12)));
    r << ((char) (0x80 | ((c >> 6) & 0x3F)));
    r << ((char) (0x80 | (c & 0x3F)));
  }
  else {
    r << ((char) (0xF0 | (c >> 18)));
    r << ((char) (0x80 | ((c >> 12) & 0x3F)));
    r << ((char) (0x80 | ((c >> 6) & 0x3F)));
    r << ((char) (0x80 | (c & 0x3F)));
  }
  return r;
}

// the entities of XML decoded (for measuring)
static string
xml_decode (string s) {
  if (search_forwards ("&", 0, s) < 0) return s;
  string r;
  int i= 0, n= N(s);
  while (i < n) {
    if (s[i] == '&') {
      int j= search_forwards (";", i, s);
      if (j > i && j - i < 12) {
        string e= s (i + 1, j);
        bool done= true;
        if (e == "amp") r << "&";
        else if (e == "lt") r << "<";
        else if (e == "gt") r << ">";
        else if (e == "quot") r << "\"";
        else if (e == "apos") r << "'";
        else if (N(e) > 1 && e[0] == '#') {
          int c= 0;
          if (e[1] == 'x' || e[1] == 'X') {
            string h= e (2, N(e));
            for (int k= 0; k < N(h); k++)
              if (!is_hex_digit (h[k])) { done= false; break; }
            if (done && N(h) > 0 && N(h) <= 6) c= from_hexadecimal (h);
            else done= false;
          }
          else {
            string d= e (1, N(e));
            if (N(d) > 7 || !is_int (d)) done= false;
            else c= as_int (d);
          }
          if (done && c > 0 && c < 0x110000) r << utf8_char (c);
          else done= false;
        }
        else done= false;
        if (done) { i= j + 1; continue; }
      }
    }
    r << s[i++];
  }
  return r;
}

struct svg_font_state {
  string family, weight, style, anchor;
  double size;
  bool unknown;    // a font given in a way which is not read (shorthand)
  bool size_unknown; // a size which is not read (one below may replace it)
};

// a font-weight as a number (normal 400, bold 700), as QtSvg keeps it
// a number as QtSvg reads a weight (an optional +, digits); -1 if none
static int
weight_digits (string w) {
  int i= (N(w) > 0 && w[0] == '+'? 1: 0);
  if (i >= N(w) || N(w) - i > 6) return -1;
  for (int k= i; k < N(w); k++)
    if (!is_digit (w[k])) return -1;
  return as_int (w (i, N(w)));
}

static int
weight_number (string w) {
  if (w == "bold") return 700;
  int d= weight_digits (w);
  return d >= 0? d: 400;
}

static svg_font_state
font_state (tree t, svg_font_state f) {
  string v= get_property (t, "font-family");
  // decoded, as the renderer reads it (font-family="&quot;Courier&quot;")
  if (v != "" && v != "inherit") f.family= xml_decode (v);
  v= get_property (t, "font-weight");
  if (v != "" && v != "inherit") {
    // bolder and lighter are relative to the inherited weight (QtSvg adds
    // or takes 100, between 100 and 900): resolved here, as a number
    // (a value which is not a weight is ignored, as QtSvg does)
    int w= weight_number (f.weight);
    if (v == "bolder") w= min (w + 100, 900);
    else if (v == "lighter") w= max (w - 100, 100);
    else if (v == "normal" || v == "bold" || weight_digits (v) >= 0)
      w= weight_number (v);
    f.weight= as_string (w);
  }
  v= get_property (t, "font-style");
  if (v == "normal" || v == "italic" || v == "oblique") f.style= v;
  v= get_property (t, "text-anchor");
  if (v != "" && v != "inherit") f.anchor= v;
  // the font-size as QtSvg reads it (#1081): the value of the attribute as
  // written, or that of the last declaration of the style without the
  // spaces before it (QtSvg keeps those after it); a keyword, none and
  // inherit only as written exactly (with spaces, QtSvg reads 0); its
  // keywords; a number with a unit of text_units; a percentage, without a
  // unit, relative to the inherited size (not as QtSvg). A size in em or ex (read as 0 by
  // QtSvg), or not read, leaves the text to QtSvg, unless a size below
  // replaces it.
  v= style_property (get_attr (t, "style"), "font-size", true);
  if (v == "") v= get_attr (t, "font-size");
  string tv= trim_spaces (v);
  double sz;
  if (tv != "") {
    static const char* keys[]= { "xx-small", "x-small", "small", "medium",
                                 "large", "x-large", "xx-large", NULL };
    static const double sizes[]= { 6.9, 8.3, 10.0, 12.0, 14.4, 17.3, 20.7 };
    int k= 0;
    while (keys[k] != NULL && tv != keys[k]) k++;
    int n= N(tv), i= 0;
    if (keys[k] != NULL || tv == "none" || tv == "inherit") {
      if (v != tv) f.size_unknown= true;
      else if (keys[k] != NULL) { f.size= sizes[k]; f.size_unknown= false; }
    }
    else if (n > 1 && tv[n-1] == '%') {
      // (QtSvg takes a percentage for pixels: 65%, Inkscape's superscripts,
      // would be 65 pixels; the text which is rewritten keeps the size of
      // SVG, relative to the inherited one, as before)
      if (read_number (tv, i, sz) && i == n - 1 && sz > 0) {
        if (!f.size_unknown) f.size= f.size * sz / 100.0; }
      else f.size_unknown= true;
    }
    else if (read_length (tv, sz) && sz > 0) {
      f.size= sz; f.size_unknown= false; }
    else f.size_unknown= true;
  }
  if (get_property (t, "font") != "") f.unknown= true;
  return f;
}

struct svg_run {
  tree attrs;      // of the <text> and its <tspan>s, the last one winning
  string text;     // as written (entities kept)
  double x, y, w;  // place and width
  int chunk;       // runs placed by an absolute x are anchored apart
  svg_font_state f;
  bool preserve;   // xml:space="preserve"
};

static const char* svg_positional[]= {
  "x", "y", "dx", "dy", "rotate", "textLength", "lengthAdjust",
  "text-anchor", "transform", "id", NULL };

static bool
is_positional (string k) {
  for (int i= 0; svg_positional[i] != NULL; i++)
    if (k == svg_positional[i]) return true;
  return false;
}

static void
put_attr (tree& r, string k, string v) {
  for (int j= 0; j+1 < N(r); j += 2)
    if (r[j]->label == k) { r[j+1]= tree (v); return; }
  r << tree (k) << tree (v);
}

// the properties of a run: those inherited, then the attributes of t, then
// the properties of its style (which win over its attributes), all as
// attributes (the style of a <tspan> would otherwise replace the whole
// style of its <text>, and a style would win over an attribute of a
// <tspan> inside it)
// the properties which are not inherited and apply to the <text> as a whole
static bool
is_group_property (string k) {
  return k == "filter" || k == "clip-path" || k == "mask" || k == "opacity" ||
         k == "display" || k == "class" || k == "requiredFeatures" ||
         k == "systemLanguage" || k == "requiredExtensions";
}

static tree
merge_attrs (tree base, tree t, tree* group= NULL) {
  // (put_attr is linear: the merging is charged by the product, and not
  // done when the meter cannot pay)
  double n= N(base) + N(t[1]);
  if (!svg_charge (n * (1 + n / 4) + N(get_attr (t, "style")) / 4))
    return base;
  tree r= copy (base);
  tree a= t[1];
  for (int i= 0; i+1 < N(a); i += 2) {
    string k= a[i]->label;
    if (is_positional (k) || k == "style") continue;
    if (group != NULL && is_group_property (k)) put_attr (*group, k, a[i+1]->label);
    else put_attr (r, k, a[i+1]->label);
  }
  array<string> l= style_split (get_attr (t, "style"));
  for (int i= 0; i < N(l); i++) {
    int c= search_forwards (":", 0, l[i]);
    if (c < 0) continue;
    string k= trim_spaces (l[i] (0, c)), v= trim_spaces (l[i] (c + 1, N(l[i])));
    if (k == "" || v == "" || is_positional (k)) continue;
    // a value written for CSS may hold quotes of both kinds
    if (search_forwards ("\"", 0, v) >= 0 &&
        search_forwards ("'", 0, v) >= 0) v= replace (v, "\"", "'");
    // only the names which are names of XML attributes (not -inkscape-...)
    bool name= is_alpha (k[0]) || k[0] == '_';
    for (int j= 0; j < N(k); j++)
      if (!svg_name_char (k[j]) || k[j] == ':') name= false;
    if (!name) continue;
    if (group != NULL && is_group_property (k)) put_attr (*group, k, v);
    else put_attr (r, k, v);
  }
  return r;
}

struct svg_layout {
  svg_text_measure measure;
  array<svg_run> runs;
  double x, y;
  int chunk;
  bool space;      // the text so far ends with a space
  tree group;      // the properties of the <text> as a whole
  bool ok;
};

// a position attribute: its single value, or false when absent; ok set to
// false when it is a list or has a unit which is not understood
static bool
position_attr (tree t, string k, double em, double& v, bool& ok) {
  if (!has_attr (t, k)) return false;
  string s= trim_spaces (get_attr (t, k));
  if (s == "") return false;
  if (!read_length (s, v, em)) { ok= false; return false; }
  return true;
}

static void
layout_text (tree t, tree attrs, svg_font_state f, bool preserve,
             svg_layout& L) {
  f= font_state (t, f);
  attrs= merge_attrs (attrs, t, el_name (t) == "text"? &L.group: NULL);
  string xs= trim_spaces (get_attr (t, "xml:space"));
  if (xs == "preserve") preserve= true;
  else if (xs == "default") preserve= false;
  double v;
  // (em in the positions of a <tspan>, which QtSvg does not read, is its
  // font size; in those of a <text>, QtSvg reads 0: the text is left as
  // it is)
  double em= (el_name (t) == "tspan"? f.size: -1.0);
  if (position_attr (t, "x", em, v, L.ok)) { L.x= v; L.chunk++; }
  if (position_attr (t, "y", em, v, L.ok)) L.y= v;
  // (QtSvg ignores dx and dy on a <text>: they are ignored here too, so
  // that the runs are where it draws the text which is not rewritten)
  if (el_name (t) == "tspan") {
    if (position_attr (t, "dx", em, v, L.ok)) L.x += v;
    if (position_attr (t, "dy", em, v, L.ok)) L.y += v;
  }
  if (has_attr (t, "rotate") || has_attr (t, "textLength") || f.unknown ||
      f.size_unknown ||
      get_property (t, "display") == "none" || !svg_charge (10))
    L.ok= false;
  if (!L.ok) return;
  for (int k= 2; k < N(t); k++) {
    tree c= t[k];
    if (is_element (c)) {
      if (el_name (c) == "tspan") layout_text (c, attrs, f, preserve, L);
      else { L.ok= false; return; }
      if (!L.ok) return;
      continue;
    }
    string s= c->label;
    if (N(s) > 0 && s[0] == '<') {
      if (svg_starts (s, 0, "<!--")) continue;
      L.ok= false; return; // CDATA and the like
    }
    // xml:space="default": newlines removed, tabs as spaces, runs of
    // spaces as one; "preserve": newlines and tabs as spaces
    string r;
    for (int i= 0; i < N(s); i++) {
      char ch= s[i];
      if (ch == '\t') ch= ' ';
      if (preserve) { if (ch == '\n' || ch == '\r') ch= ' '; }
      else if (ch == '\n' || ch == '\r') continue;
      if (!preserve) {
        if (ch == ' ' && (L.space || (N(L.runs) == 0 && N(r) == 0)))
          continue;
        if (ch == ' ' && N(r) > 0 && r[N(r)-1] == ' ') continue;
      }
      r << ch;
      L.space= (ch == ' ');
    }
    if (N(r) == 0) continue;
    svg_run run;
    run.attrs= attrs;
    run.text= r;
    run.x= L.x;
    run.y= L.y;
    run.chunk= L.chunk;
    run.f= f;
    run.preserve= preserve;
    // the run will be printed with all its properties
    double bytes= N(r) + 60;
    for (int k= 0; k+1 < N(attrs); k += 2)
      bytes += N(attrs[k]->label) + N(attrs[k+1]->label) + 4;
    // and measured: charged by its length (a run of more than 64 KB of
    // text is left to the renderer)
    if (N(r) > 65536 || !svg_take_bytes (bytes) ||
        !svg_charge (N(attrs) + 10 * N(r) + 200)) {
      L.ok= false;
      return;
    }
    run.w= L.measure (f.family, f.size, f.weight, f.style,
                      xml_decode (r));
    if (run.w != run.w || run.w < 0) { L.ok= false; return; }
    L.runs << run;
    L.x += run.w;
  }
}

// does a <tspan> move away from the place of the <text> (x0, y0)? A
// <tspan> at that very place (Inkscape writes its lines so) is drawn there
// by every renderer; a position which is not read counts as a move
static bool
moves_tspans (tree t, double x0, double y0) {
  for (int k= 2; k < N(t); k++)
    if (is_element (t[k]) && el_name (t[k]) == "tspan") {
      tree c= t[k];
      const char* keys[]= { "x", "y", "dx", "dy" };
      for (int i= 0; i < 4; i++) {
        string v= trim_spaces (get_attr (c, keys[i]));
        if (v == "") continue;
        double z;
        if (!read_length (v, z)) return true;
        double ref= (i == 0? x0: (i == 1? y0: 0.0));
        if (fabs (z - ref) > 1.0e-6) return true;
      }
      if (moves_tspans (c, x0, y0)) return true;
    }
  return false;
}

// a <text> with moved <tspan>s as a group of <text>s, one per run
static bool
text_as_runs (tree& t, svg_font_state f, svg_text_measure m, bool preserve) {
  svg_layout L;
  L.measure= m;
  L.x= 0.0;
  L.y= 0.0;
  L.chunk= 0;
  L.space= false;
  L.ok= true;
  L.group= tree (TUPLE);
  // (f is that of the parent: layout_text takes the font of the <text>,
  // once: a relative weight or size applied twice was off by a step)
  layout_text (t, tree (TUPLE), f, preserve, L);
  if (!L.ok) return false;
  // a trailing space is not drawn
  if (N(L.runs) > 0) {
    svg_run& last= L.runs[N(L.runs)-1];
    if (N(last.text) > 0 && last.text[N(last.text)-1] == ' ' &&
        !last.preserve) {
      last.text= last.text (0, N(last.text) - 1);
      svg_font_state& lf= last.f;
      last.w= m (lf.family, lf.size, lf.weight, lf.style,
                 xml_decode (last.text));
    }
  }
  // the anchor shifts each chunk (which an absolute x begins) by its width
  // or half of it; it is the anchor of the first run of the chunk
  {
    int i= 0;
    while (i < N(L.runs)) {
      int j= i;
      while (j < N(L.runs) && L.runs[j].chunk == L.runs[i].chunk) j++;
      string anchor= L.runs[i].f.anchor;
      if (anchor != "middle" && anchor != "end") { i= j; continue; }
      double left= L.runs[i].x;
      double right= L.runs[j-1].x + L.runs[j-1].w;
      double sh= (anchor == "end"? right - left: (right - left) / 2.0);
      for (int k= i; k < j; k++) L.runs[k].x -= sh;
      i= j;
    }
  }
  tree g (TUPLE, tree ("g"), tree (TUPLE));
  if (has_attr (t, "transform")) set_attr (g, "transform", get_attr (t, "transform"));
  if (has_attr (t, "id")) set_attr (g, "id", get_attr (t, "id"));
  for (int i= 0; i+1 < N(L.group); i += 2) g[1] << L.group[i] << L.group[i+1];
  for (int i= 0; i < N(L.runs); i++) {
    tree r (TUPLE, tree ("text"), copy (L.runs[i].attrs));
    set_attr (r, "x", as_svg_number (L.runs[i].x));
    set_attr (r, "y", as_svg_number (L.runs[i].y));
    set_attr (r, "text-anchor", "start");
    // the size as measured (a relative one would be relative to the group)
    set_attr (r, "font-size", as_svg_number (L.runs[i].f.size));
    // and the weight as measured (a relative one would be relative to the
    // group)
    set_attr (r, "font-weight", L.runs[i].f.weight);
    // the spaces were collapsed already, those left are measured
    set_attr (r, "xml:space", "preserve");
    r << tree (L.runs[i].text);
    g << r;
  }
  t= g;
  return true;
}

static void
text_runs (tree& t, svg_font_state f, svg_text_measure m, bool preserve,
           bool& changed) {
  if (!is_element (t) || !svg_charge (1)) return;
  string n= el_name (t);
  // xml:space is inherited (Illustrator puts it on the root)
  string xs= trim_spaces (get_attr (t, "xml:space"));
  if (xs == "preserve") preserve= true;
  else if (xs == "default") preserve= false;
  if (n == "defs" || n == "symbol" || n == "pattern" || n == "marker" ||
      n == "clipPath" || n == "mask") {
    // text there may be referred to by a <use>; leave it
    return;
  }
  if (n == "text") {
    double x0= 0.0, y0= 0.0;
    bool lists= (has_attr (t, "x") && !read_length (get_attr (t, "x"), x0)) ||
                (has_attr (t, "y") && !read_length (get_attr (t, "y"), y0));
    if ((lists || moves_tspans (t, x0, y0)) && text_as_runs (t, f, m, preserve))
      changed= true;
    return;
  }
  f= font_state (t, f);
  for (int k= 2; k < N(t); k++) text_runs (t[k], f, m, preserve, changed);
}

/******************************************************************************
* Geometry of the shapes made of straight lines (curves flattened)
******************************************************************************/

struct svg_subpath {
  array<double> pts; // x0, y0, x1, y1...
  bool closed;
};

static void
flush_subpath (array<svg_subpath>& r, svg_subpath& cur) {
  if (N(cur.pts) >= 4) r << cur; // a lone point (as after Z) draws nothing
  cur.pts= array<double> ();
  cur.closed= false;
}

// the subpaths of the path data d; false when it has arcs or is not read
static bool
path_subpaths (string d, array<svg_subpath>& r) {
  svg_subpath cur;
  cur.closed= false;
  int i= 0, n= N(d);
  double x= 0, y= 0, sx= 0, sy= 0;   // current and start points
  double cx= 0, cy= 0;               // last control point
  char cmd= 0, last= 0;
  while (true) {
    while (i < n && (svg_space (d[i]) || d[i] == ',')) i++;
    if (i >= n) break;
    if (is_alpha (d[i])) cmd= d[i++];
    else if (cmd == 0) return false;
    else if (cmd == 'M') cmd= 'L';
    else if (cmd == 'm') cmd= 'l';
    else if (cmd == 'Z' || cmd == 'z') return false;
    bool rel= (cmd >= 'a' && cmd <= 'z');
    char C= (char) (rel? cmd - 'a' + 'A': cmd);
    double ox= rel? x: 0, oy= rel? y: 0;
    double a[6];
    int na= 0;
    switch (C) {
    case 'Z': na= 0; break;
    case 'M': case 'L': case 'T': na= 2; break;
    case 'H': case 'V': na= 1; break;
    case 'S': case 'Q': na= 4; break;
    case 'C': na= 6; break;
    default: return false; // arcs and unknown commands
    }
    for (int k= 0; k < na; k++)
      if (!read_number (d, i, a[k])) return false;
    if (C == 'Z') {
      cur.closed= true;
      x= sx; y= sy;
      flush_subpath (r, cur);
      cur.pts << x << y;
    }
    else if (C == 'M') {
      flush_subpath (r, cur);
      x= ox + a[0]; y= oy + a[1];
      sx= x; sy= y;
      cur.pts << x << y;
    }
    else {
      if (N(cur.pts) == 0) cur.pts << x << y;
      if (C == 'L') { x= ox + a[0]; y= oy + a[1]; cur.pts << x << y; }
      else if (C == 'H') { x= ox + a[0]; cur.pts << x << y; }
      else if (C == 'V') { y= oy + a[0]; cur.pts << x << y; }
      else {
        // the curve as 16 segments
        double p0x= x, p0y= y, p1x, p1y, p2x, p2y, p3x, p3y;
        bool cubic= (C == 'C' || C == 'S');
        bool smooth= (C == 'S' && (last == 'C' || last == 'S')) ||
                     (C == 'T' && (last == 'Q' || last == 'T'));
        double rx= smooth? 2 * x - cx: x, ry= smooth? 2 * y - cy: y;
        if (C == 'C') {
          p1x= ox + a[0]; p1y= oy + a[1]; p2x= ox + a[2]; p2y= oy + a[3];
          p3x= ox + a[4]; p3y= oy + a[5];
        }
        else if (C == 'S') {
          p1x= rx; p1y= ry; p2x= ox + a[0]; p2y= oy + a[1];
          p3x= ox + a[2]; p3y= oy + a[3];
        }
        else if (C == 'Q') {
          p1x= ox + a[0]; p1y= oy + a[1]; p2x= p1x; p2y= p1y;
          p3x= ox + a[2]; p3y= oy + a[3];
        }
        else {
          p1x= rx; p1y= ry; p2x= p1x; p2y= p1y;
          p3x= ox + a[0]; p3y= oy + a[1];
        }
        for (int k= 1; k <= 16; k++) {
          double t= k / 16.0, u= 1 - t, qx, qy;
          if (cubic) {
            qx= u*u*u*p0x + 3*u*u*t*p1x + 3*u*t*t*p2x + t*t*t*p3x;
            qy= u*u*u*p0y + 3*u*u*t*p1y + 3*u*t*t*p2y + t*t*t*p3y;
          }
          else {
            qx= u*u*p0x + 2*u*t*p1x + t*t*p3x;
            qy= u*u*p0y + 2*u*t*p1y + t*t*p3y;
          }
          cur.pts << qx << qy;
        }
        cx= cubic? p2x: p1x; cy= cubic? p2y: p1y;
        x= p3x; y= p3y;
      }
    }
    last= C;
  }
  flush_subpath (r, cur);
  return true;
}

static bool
points_subpath (string s, bool closed, array<svg_subpath>& r) {
  svg_subpath cur;
  cur.closed= closed;
  int i= 0;
  double v;
  while (read_number (s, i, v)) cur.pts << v;
  while (i < N(s) && (svg_space (s[i]) || s[i] == ',')) i++;
  if (i < N(s) || N(cur.pts) < 4 || (N(cur.pts) & 1)) return false;
  r << cur;
  return true;
}

// the subpaths of a shape; false for shapes which are not handled
static bool
shape_subpaths (tree t, array<svg_subpath>& r, bool strict= true) {
  string n= el_name (t);
  if (n == "path") return path_subpaths (get_attr (t, "d"), r);
  if (n == "polygon") return points_subpath (get_attr (t, "points"), true, r);
  if (n == "polyline") return points_subpath (get_attr (t, "points"), false, r);
  if (n == "line") {
    double a[4];
    const char* keys[]= { "x1", "y1", "x2", "y2" };
    for (int k= 0; k < 4; k++) {
      a[k]= 0;
      if (has_attr (t, keys[k]) && !read_shape_length (get_attr (t, keys[k]), a[k], strict))
        return false;
    }
    svg_subpath cur;
    cur.closed= false;
    cur.pts << a[0] << a[1] << a[2] << a[3];
    r << cur;
    return true;
  }
  if (n == "rect") {
    double rr;
    if ((has_attr (t, "rx") &&
         (!read_shape_length (get_attr (t, "rx"), rr, strict) || rr != 0)) ||
        (has_attr (t, "ry") &&
         (!read_shape_length (get_attr (t, "ry"), rr, strict) || rr != 0))) return false;
    double x= 0, y= 0, w, h;
    if (has_attr (t, "x") && !read_shape_length (get_attr (t, "x"), x, strict)) return false;
    if (has_attr (t, "y") && !read_shape_length (get_attr (t, "y"), y, strict)) return false;
    if (!read_shape_length (get_attr (t, "width"), w, strict) ||
        !read_shape_length (get_attr (t, "height"), h, strict)) return false;
    if (w <= 0 || h <= 0) return false;
    svg_subpath cur;
    cur.closed= true;
    cur.pts << x << y << x + w << y << x + w << y + h << x << y + h;
    r << cur;
    return true;
  }
  return false;
}

// the points of a subpath, the first one again at the end when it is closed
// (a new array: arrays share their contents when they are assigned)
static array<double>
closed_points (svg_subpath sp) {
  array<double> r;
  for (int k= 0; k < N(sp.pts); k++) r << sp.pts[k];
  if (sp.closed && N(sp.pts) >= 2) {
    double x= sp.pts[0], y= sp.pts[1];
    r << x << y;
  }
  return r;
}

static string
subpaths_data (array<svg_subpath> a) {
  string r;
  for (int i= 0; i < N(a); i++) {
    array<double> p= a[i].pts;
    for (int k= 0; k+1 < N(p); k += 2) {
      if (N(r) > 0) r << " ";
      r << (k == 0? "M": "L") << as_svg_number (p[k]) << ","
        << as_svg_number (p[k+1]);
    }
    if (a[i].closed) r << " Z";
  }
  return r;
}

// removes the property k from the style of t and sets its attribute to v
static void
set_property (tree t, string k, string v) {
  string st= get_attr (t, "style");
  if (st != "" && style_property (st, k) != "") {
    array<string> l= style_split (st);
    string ns;
    for (int i= 0; i < N(l); i++) {
      int c= search_forwards (":", 0, l[i]);
      if (c >= 0 && trim_spaces (l[i] (0, c)) == k) continue;
      if (N(ns) > 0) ns << ";";
      ns << l[i];
    }
    set_attr (t, "style", ns);
  }
  set_attr (t, k, v);
}

// the inherited properties the dashes and the patterns need
struct svg_paint_state {
  string fill, fill_rule, fill_opacity, stroke, dasharray, dashoffset;
};

static svg_paint_state
paint_state (tree t, svg_paint_state s) {
  string v;
  if ((v= get_property (t, "fill")) != "" && v != "inherit") s.fill= v;
  if ((v= get_property (t, "fill-rule")) != "" && v != "inherit")
    s.fill_rule= v;
  if ((v= get_property (t, "stroke")) != "" && v != "inherit") s.stroke= v;
  if ((v= get_property (t, "fill-opacity")) != "" && v != "inherit")
    s.fill_opacity= v;
  if ((v= get_property (t, "stroke-dasharray")) != "" && v != "inherit")
    s.dasharray= v;
  if ((v= get_property (t, "stroke-dashoffset")) != "" && v != "inherit")
    s.dashoffset= v;
  return s;
}

static bool
is_shape (string n) {
  return n == "path" || n == "polygon" || n == "polyline" || n == "line" ||
         n == "rect";
}

static bool
not_drawn_here (string n) {
  return n == "clipPath" || n == "mask" || n == "text" || n == "symbol" ||
         n == "marker" || n == "pattern";
}

static tree
shape_copy_as_path (tree t, string d) {
  tree r (TUPLE, tree ("path"), tree (TUPLE));
  tree a= t[1];
  for (int i= 0; i+1 < N(a); i += 2) {
    string k= a[i]->label;
    if (k == "d" || k == "points" || k == "x1" || k == "y1" || k == "x2" ||
        k == "y2" || k == "x" || k == "y" || k == "width" || k == "height" ||
        k == "rx" || k == "ry" || k == "id" || k == "pathLength" ||
        starts (k, "marker")) continue;
    r[1] << a[i] << a[i+1];
  }
  set_attr (r, "d", d);
  return r;
}

/******************************************************************************
* Dashes
******************************************************************************/

// the dashes of the subpaths as path data; false when there are too many
static bool
dashed_data (array<svg_subpath> a, array<double> dash, double offset,
             string& r, int& budget) {
  int nd= N(dash);
  double total= 0;
  for (int k= 0; k < nd; k++) total += dash[k];
  for (int i= 0; i < N(a); i++) {
    array<double> p= closed_points (a[i]);
    // the place in the pattern of the start, which each subpath restarts
    double o= offset - total * floor (offset / total);
    int idx= 0;
    // (a dash of length zero at the very start is drawn: a dot with round
    // caps)
    while (o > 0 && o >= dash[idx]) { o -= dash[idx]; idx= (idx + 1) % nd; }
    double rem= dash[idx] - o;
    bool on= (idx % 2 == 0);
    if (on) r << (N(r) > 0? " M": "M") << as_svg_number (p[0]) << ","
              << as_svg_number (p[1]);
    for (int k= 0; k+3 < N(p); k += 2) {
      double x0= p[k], y0= p[k+1], x1= p[k+2], y1= p[k+3];
      double L= sqrt ((x1 - x0) * (x1 - x0) + (y1 - y0) * (y1 - y0));
      double t= 0;
      while (L - t > rem) {
        t += rem;
        double qx= x0 + (x1 - x0) * t / L, qy= y0 + (y1 - y0) * t / L;
        r << (on? " L": (N(r) > 0? " M": "M")) << as_svg_number (qx) << ","
          << as_svg_number (qy);
        if (--budget < 0) return false;
        on= !on;
        idx= (idx + 1) % nd;
        rem= dash[idx];
      }
      rem -= L - t;
      if (on) r << " L" << as_svg_number (x1) << "," << as_svg_number (y1);
    }
  }
  return true;
}

// the dash array, with an even number of positive lengths; false for none
static bool
dash_array (string s, array<double>& dash) {
  s= trim_spaces (s);
  if (s == "" || s == "none") return false;
  int i= 0;
  double v, u, total= 0;
  while (true) {
    while (i < N(s) && (svg_space (s[i]) || s[i] == ',')) i++;
    if (i >= N(s)) break;
    if (!read_number (s, i, v)) return false;
    // (a unit, as MuPDF reads it)
    int j= i;
    while (j < N(s) && is_alpha (s[j])) j++;
    if (j > i && !read_shape_length ("1" * s (i, j), u)) return false;
    if (j > i) v *= u;
    i= j;
    if (v < 0) return false;
    dash << v;
    total += v;
  }
  if (N(dash) == 0 || total <= 0) return false;
  if (N(dash) & 1) {
    // an odd list is repeated (not dash << dash: it reads what it resizes)
    int n= N(dash);
    for (int k= 0; k < n; k++) {
      double v= dash[k];
      dash << v;
    }
  }
  return true;
}

static void
dashes (tree& t, svg_paint_state s, bool& changed) {
  if (!is_element (t) || !svg_charge (1)) return;
  string n= el_name (t);
  if (not_drawn_here (n)) return;
  s= paint_state (t, s);
  if (is_shape (n)) {
    array<double> dash;
    array<svg_subpath> a;
    double off= 0;
    if (s.stroke == "none" || s.stroke == "") return; // no stroke to dash
    if (!dash_array (s.dasharray, dash)) return;
    if (s.dashoffset != "" && !read_shape_length (s.dashoffset, off)) return;
    if (!shape_subpaths (t, a) || N(a) == 0) return;
    // the number of dashes, known before they are made
    double len= 0, period= 0;
    for (int k= 0; k < N(dash); k++) period += dash[k];
    for (int i= 0; i < N(a); i++) {
      array<double> q= closed_points (a[i]);
      for (int k= 0; k+3 < N(q); k += 2)
        len += sqrt ((q[k+2] - q[k]) * (q[k+2] - q[k]) +
                     (q[k+3] - q[k+1]) * (q[k+3] - q[k+1]));
    }
    double pieces= (len / period + 1) * N(dash) + 2 * N(a);
    // more than the meter can pay for: the file is left as it was
    if (!svg_charge (pieces) || !(30 * pieces <= svg_bytes_left)) {
      svg_work_left= -1;
      return;
    }
    string d;
    int budget= (int) pieces + 16;
    if (!dashed_data (a, dash, off, d, budget)) {
      svg_work_left= -1; // more dashes than counted: all or nothing
      return;
    }
    svg_bytes_left -= N(d);
    // the id goes to what replaces the shape, for the <use>s of it
    tree p= shape_copy_as_path (t, d);
    set_property (p, "fill", "none");
    set_property (p, "stroke-dasharray", "none");
    if (has_attr (p, "stroke-dashoffset")) remove_attr (p, "stroke-dashoffset");
    if (s.fill == "none") {
      if (has_attr (t, "id")) set_attr (p, "id", get_attr (t, "id"));
      t= p;
    }
    else {
      // the fill as it was, the dashes over it
      tree f= copy (t);
      set_property (f, "stroke", "none");
      if (has_attr (f, "id")) remove_attr (f, "id");
      tree g (TUPLE, tree ("g"), tree (TUPLE));
      if (has_attr (t, "id")) set_attr (g, "id", get_attr (t, "id"));
      g << f << p;
      t= g;
    }
    changed= true;
    return;
  }
  for (int k= 2; k < N(t); k++) dashes (t[k], s, changed);
}

/******************************************************************************
* Patterns of lines (the hatching of gnuplot)
******************************************************************************/

struct svg_hatch {
  array<double> segs; // x1, y1, x2, y2... in the tile
  string stroke, width, opacity, linecap;
};

struct svg_pattern {
  double x, y, w, h;
  string bg;          // the colour of a rectangle covering the tile
  array<svg_hatch> hatches;
};

static bool
read_pattern (tree p, svg_pattern& P, string iwidth, string icap) {
  if (trim_spaces (get_attr (p, "patternUnits")) != "userSpaceOnUse")
    return false;
  if (has_attr (p, "patternTransform") || has_attr (p, "viewBox") ||
      has_attr (p, "xlink:href") || has_attr (p, "href")) return false;
  string pcu= trim_spaces (get_attr (p, "patternContentUnits"));
  if (pcu != "" && pcu != "userSpaceOnUse") return false;
  P.x= P.y= 0;
  // (MuPDF does not read a <pattern>: a space after its lengths is kept)
  if (has_attr (p, "x") && !read_length (get_attr (p, "x"), P.x, mupdf_units)) return false;
  if (has_attr (p, "y") && !read_length (get_attr (p, "y"), P.y, mupdf_units)) return false;
  if (!read_length (get_attr (p, "width"), P.w, mupdf_units) ||
      !read_length (get_attr (p, "height"), P.h, mupdf_units)) return false;
  if (P.w <= 0 || P.h <= 0) return false;
  P.bg= "";
  for (int k= 2; k < N(p); k++) {
    tree c= p[k];
    if (!svg_charge (1 + (is_element (c)? N(get_attr (c, "d")) / 8: 0)))
      return false;
    if (!is_element (c)) {
      string txt= c->label;
      if (N(txt) > 0 && txt[0] == '<' && !svg_starts (txt, 0, "<!--"))
        return false;
      continue;
    }
    if (has_attr (c, "transform")) return false;
    string n= el_name (c);
    string fill= get_property (c, "fill");
    if (fill == "") fill= get_property (p, "fill");
    if (n == "rect" || (n == "path" && fill != "none")) {
      // a fill covering the tile (gnuplot's solid pattern 3, or the
      // background of the others), without stroke: the background
      array<svg_subpath> a;
      if (!shape_subpaths (c, a, false) || N(a) == 0) return false;
      string st= get_property (c, "stroke");
      if (st == "") st= get_property (p, "stroke");
      // a stroked outline (a grid): not handled, the file stays as it was
      if (fill == "none") {
        if (st != "" && st != "none") return false;
        continue;
      }
      if (st != "" && st != "none") return false;
      double l= a[0].pts[0], b= a[0].pts[1], r= l, u= b;
      for (int i= 0; i < N(a); i++)
        for (int k= 0; k+1 < N(a[i].pts); k += 2) {
          l= min (l, a[i].pts[k]); r= max (r, a[i].pts[k]);
          b= min (b, a[i].pts[k+1]); u= max (u, a[i].pts[k+1]);
        }
      // a rectangle along the axes (gnuplot draws it back to its start,
      // without Z)
      if (N(a) != 1) return false;
      array<double>& q= a[0].pts;
      int nq= N(q);
      if (nq == 10 && q[8] == q[0] && q[9] == q[1]) nq= 8;
      if (nq != 8) return false;
      for (int k= 0; k+1 < 8; k += 2)
        if ((q[k] != l && q[k] != r) || (q[k+1] != b && q[k+1] != u))
          return false;
      if (l > 0 || b > 0 || r < P.w || u < P.h) return false;
      if (fill == "" || search_forwards ("url(", 0, fill) >= 0) fill= "black";
      if (search_forwards ("url(", 0, fill) >= 0) return false;
      P.bg= fill;
      continue;
    }
    if (n != "path" && n != "line" && n != "polyline") return false;
    if (fill != "none") return false;
    svg_hatch H;
    H.stroke= get_property (c, "stroke");
    if (H.stroke == "") H.stroke= get_property (p, "stroke");
    if (H.stroke == "" || H.stroke == "none" ||
        search_forwards ("url(", 0, H.stroke) >= 0) return false;
    H.width= get_property (c, "stroke-width");
    if (H.width == "") H.width= get_property (p, "stroke-width");
    // else inherited from the ancestors of the pattern (gnuplot puts its
    // patterns in a group with the line width)
    if (H.width == "" || H.width == "inherit") H.width= iwidth;
    H.opacity= get_property (c, "stroke-opacity");
    H.linecap= get_property (c, "stroke-linecap");
    if (H.linecap == "") H.linecap= get_property (p, "stroke-linecap");
    if (H.linecap == "" || H.linecap == "inherit") H.linecap= icap;
    array<svg_subpath> a;
    if (!shape_subpaths (c, a, false)) return false;
    for (int i= 0; i < N(a); i++) {
      array<double> q= closed_points (a[i]);
      for (int j= 0; j+3 < N(q); j += 2)
        H.segs << q[j] << q[j+1] << q[j+2] << q[j+3];
    }
    P.hatches << H;
  }
  // an empty pattern (gnuplot's pattern 0) paints nothing
  return true;
}

// the part of the segment in the rectangle (Liang-Barsky); false if none
static bool
clip_to_rect (double& x0, double& y0, double& x1, double& y1,
              double l, double b, double r, double t) {
  double dx= x1 - x0, dy= y1 - y0, u0= 0, u1= 1;
  double pp[4]= { -dx, dx, -dy, dy };
  double qq[4]= { x0 - l, r - x0, y0 - b, t - y0 };
  for (int k= 0; k < 4; k++) {
    if (pp[k] == 0) { if (qq[k] < 0) return false; continue; }
    double u= qq[k] / pp[k];
    if (pp[k] < 0) { if (u > u1) return false; if (u > u0) u0= u; }
    else { if (u < u0) return false; if (u < u1) u1= u; }
  }
  double nx0= x0 + u0 * dx, ny0= y0 + u0 * dy;
  x1= x0 + u1 * dx; y1= y0 + u1 * dy;
  x0= nx0; y0= ny0;
  return u1 > u0;
}

// The shape as its edges: ax, ay, bx, by for each edge of each subpath
// (closed). For the hatching, the edges are sorted into the rows of tiles
// whose band of y they meet: a segment in a row, and a horizontal ray from
// a point of it, meet no other edge.

// the winding number around (x, y) of the edges e, and the number of them
// which a ray from (x, y) towards +x crosses
static int
winding (array<double>& e, double x, double y, int& cross) {
  int wind= 0;
  cross= 0;
  for (int k= 0; k+3 < N(e); k += 4) {
    double ax= e[k], ay= e[k+1], bx= e[k+2], by= e[k+3];
    if ((ay <= y) != (by <= y)) {
      double xc= ax + (y - ay) * (bx - ax) / (by - ay);
      if (xc > x) { cross++; wind += (by > ay? 1: -1); }
    }
  }
  return wind;
}

// the parts of the segment inside the shape, as path data: the segment is
// cut where it meets the edges, and each piece is inside or outside (the
// work is charged to the meter as it is done)
static void
clip_to_shape (array<double>& e, bool evenodd, double x0, double y0,
               double x1, double y1, string& r) {
  double dx= x1 - x0, dy= y1 - y0;
  // the places where the segment meets an edge: there it may go in or out
  std::vector<double> ev;
  for (int k= 0; k+3 < N(e); k += 4) {
    double ax= e[k], ay= e[k+1], bx= e[k+2], by= e[k+3];
    double sa= dx * (ay - y0) - dy * (ax - x0);
    double sb= dx * (by - y0) - dy * (bx - x0);
    if ((sa > 0 && sb > 0) || (sa < 0 && sb < 0)) continue;
    double ex= bx - ax, ey= by - ay;
    double den= dx * ey - dy * ex;
    if (den == 0) continue;
    double t= ((ax - x0) * ey - (ay - y0) * ex) / den;
    if (t > 0 && t < 1) ev.push_back (t);
  }
  if (!svg_charge (N(e) / 2 + 4 * ev.size ()) ||
      !svg_take_bytes (40 * ev.size ())) return;
  std::sort (ev.begin (), ev.end ());
  // each piece between two crossings is inside or outside: its winding
  // number is taken at a point of it at a height where no vertex is (the
  // ends are often on the border of a tile, a vertex may touch the segment,
  // and the segment may run along an edge: one count from the start,
  // changed at each crossing, went wrong there)
  static const double fr[]= { 0.5, 0.381966, 0.618034, 0.276393, 0.723607,
                              0.145898, 0.854102, 0.5 };
  bool in= false;
  double start= 0, prev= 0;
  for (size_t k= 0; k <= ev.size (); k++) {
    double t= (k < ev.size ()? ev[k]: 1.0);
    if (t <= prev) continue;
    double tm= prev;
    for (int f= 0; f < 8; f++) {
      tm= prev + (t - prev) * fr[f];
      double ys= y0 + tm * dy;
      bool clear= true;
      for (int i= 1; i < N(e) && clear; i += 2)
        if (fabs (e[i] - ys) <= 1.0e-9 * (1.0 + fabs (ys))) clear= false;
      if (clear) break;
    }
    if (!svg_charge (N(e) / 2)) return;
    int cross;
    int w= winding (e, x0 + tm * dx, y0 + tm * dy, cross);
    bool now= evenodd? (cross & 1) != 0: w != 0;
    if (now && !in) start= prev;
    if (!now && in)
      r << (N(r) > 0? " M": "M") << as_svg_number (x0 + start * dx) << ","
        << as_svg_number (y0 + start * dy) << " L"
        << as_svg_number (x0 + prev * dx) << ","
        << as_svg_number (y0 + prev * dy);
    in= now;
    prev= t;
  }
  if (in)
    r << (N(r) > 0? " M": "M") << as_svg_number (x0 + start * dx) << ","
      << as_svg_number (y0 + start * dy) << " L"
      << as_svg_number (x1) << "," << as_svg_number (y1);
}

// the shape t filled with the pattern P, as a group; false when it is not
// handled or too large
static bool
hatched (tree t, svg_paint_state s, svg_pattern& P, tree& g) {
  array<svg_subpath> a;
  if (!shape_subpaths (t, a) || N(a) == 0) return false;
  bool evenodd= (s.fill_rule == "evenodd");
  double l= a[0].pts[0], b= a[0].pts[1], r= l, u= b;
  for (int i= 0; i < N(a); i++)
    for (int k= 0; k+1 < N(a[i].pts); k += 2) {
      l= min (l, a[i].pts[k]); r= max (r, a[i].pts[k]);
      b= min (b, a[i].pts[k+1]); u= max (u, a[i].pts[k+1]);
    }
  // the work, counted in doubles before anything becomes an int
  double fi0= floor ((l - P.x) / P.w), fi1= floor ((r - P.x) / P.w);
  double fj0= floor ((b - P.y) / P.h), fj1= floor ((u - P.y) / P.h);
  double tiles= (fi1 - fi0 + 1) * (fj1 - fj0 + 1);
  double segs= 0;
  for (int h= 0; h < N(P.hatches); h++) segs += N(P.hatches[h].segs) / 4;
  // the edges in the rows of tiles which they meet: their number, and the
  // rows, paid for before they are made (no rows without hatching)
  double regs= 0, nrows= (segs > 0? fj1 - fj0 + 1: 0);
  if (segs > 0)
    for (int i= 0; i < N(a); i++) {
      array<double>& p= a[i].pts;
      int m= N(p) / 2;
      for (int k= 0; k < m; k++) {
        double ay= p[2*k+1], by= p[(2*k+3) % (2*m)];
        double ja= max (floor ((min (ay, by) - P.y) / P.h), fj0);
        double jb= min (floor ((max (ay, by) - P.y) / P.h), fj1);
        if (jb >= ja) regs += jb - ja + 1;
      }
    }
  if (!svg_charge (N(a) + regs + nrows + (segs > 0? tiles: 0)) ||
      !svg_take_bytes (16 * nrows + 32 * regs + 40 * tiles * segs)) {
    svg_work_left= -1;
    return false;
  }
  int i0= 0, i1= -1, j0= 0, j1= -1;
  if (segs > 0) {
    // tile indices which do not fit an int: the file is left as it was
    double lim= 1.0e9;
    if (!(fabs (fi0) < lim && fabs (fi1) < lim && fabs (fj0) < lim &&
          fabs (fj1) < lim)) {
      svg_work_left= -1;
      return false;
    }
    i0= (int) fi0; i1= (int) fi1; j0= (int) fj0; j1= (int) fj1;
  }
  array<array<double> > rows (j1 - j0 + 1);
  double work= 0;
  for (int i= 0; i < N(a) && segs > 0; i++) {
    array<double>& p= a[i].pts;
    int m= N(p) / 2;
    for (int k= 0; k < m; k++) {
      double ax= p[2*k], ay= p[2*k+1];
      double bx= p[(2*k+2) % (2*m)], by= p[(2*k+3) % (2*m)];
      int ja= (int) floor ((min (ay, by) - P.y) / P.h);
      int jb= (int) floor ((max (ay, by) - P.y) / P.h);
      ja= max (ja, j0); jb= min (jb, j1);
      for (int j= ja; j <= jb; j++) {
        rows[j-j0] << ax << ay << bx << by;
        work += 1;
      }
    }
  }
  // the work of the clipping, known before it is done: more than the
  // meter can pay for, and the file is left as it was
  for (int j= 0; j < N(rows); j++)
    work += (fi1 - fi0 + 1) * segs * (N(rows[j]) / 2 + 8);
  if (!svg_charge (work)) {
    svg_work_left= -1;
    return false;
  }
  g= tree (TUPLE, tree ("g"), tree (TUPLE));
  if (has_attr (t, "transform"))
    set_attr (g, "transform", get_attr (t, "transform"));
  string op= get_property (t, "opacity");
  if (op != "") set_attr (g, "opacity", op);
  if (P.bg != "") {
    tree bg (TUPLE, tree ("path"), tree (TUPLE));
    string bd= subpaths_data (a);
    if (!svg_take_bytes (N(bd))) return false;
    set_attr (bg, "d", bd);
    set_attr (bg, "fill", P.bg);
    if (s.fill_opacity != "") set_attr (bg, "fill-opacity", s.fill_opacity);
    if (evenodd) set_attr (bg, "fill-rule", "evenodd");
    set_attr (bg, "stroke", "none");
    g << bg;
  }
  for (int h= 0; h < N(P.hatches); h++) {
    svg_hatch& H= P.hatches[h];
    string d;
    for (int i= i0; i <= i1; i++)
      for (int j= j0; j <= j1; j++) {
        double ox= P.x + i * P.w, oy= P.y + j * P.h;
        if (svg_out ()) return false;
        for (int k= 0; k+3 < N(H.segs); k += 4) {
          double x0= ox + H.segs[k], y0= oy + H.segs[k+1];
          double x1= ox + H.segs[k+2], y1= oy + H.segs[k+3];
          if (!clip_to_rect (x0, y0, x1, y1, ox, oy, ox + P.w, oy + P.h))
            continue;
          clip_to_shape (rows[j-j0], evenodd, x0, y0, x1, y1, d);
        }
      }
    svg_bytes_left -= N(d);
    if (d == "") continue;
    tree p (TUPLE, tree ("path"), tree (TUPLE));
    set_attr (p, "d", d);
    set_attr (p, "fill", "none");
    set_attr (p, "stroke", H.stroke);
    // the stroke as in the pattern, not as where the shape is: the hatch
    // lines are drawn there, and would inherit from there
    set_attr (p, "stroke-width", H.width != ""? H.width: string ("1"));
    set_attr (p, "stroke-linecap", H.linecap != ""? H.linecap: string ("butt"));
    set_attr (p, "stroke-linejoin", "miter");
    double o= 1.0, v;
    if (H.opacity != "" && read_shape_length (H.opacity, v)) o *= v;
    if (s.fill_opacity != "" && read_shape_length (s.fill_opacity, v)) o *= v;
    set_attr (p, "stroke-opacity", as_svg_number (max (o, 0.0)));
    set_attr (p, "stroke-dasharray", "none");
    g << p;
  }
  return true;
}

// the stroke width and caps which the content of each pattern inherits
// from the ancestors of the pattern (by id)
static hashmap<string,string> pattern_width ("");
static hashmap<string,string> pattern_cap ("");

static void
pattern_strokes (tree t, string w, string cap) {
  if (!is_element (t) || !svg_charge (1)) return;
  string v= get_property (t, "stroke-width");
  if (v != "" && v != "inherit") w= v;
  v= get_property (t, "stroke-linecap");
  if (v != "" && v != "inherit") cap= v;
  if (el_name (t) == "pattern" && has_attr (t, "id")) {
    pattern_width (get_attr (t, "id"))= w;
    pattern_cap (get_attr (t, "id"))= cap;
    return;
  }
  for (int k= 2; k < N(t); k++) pattern_strokes (t[k], w, cap);
}

static void
patterns (tree& t, svg_paint_state s, hashmap<string,tree>& ids,
          hashmap<string,int>& refused, bool& changed) {
  if (!is_element (t) || !svg_charge (1)) return;
  string n= el_name (t);
  if (not_drawn_here (n)) return;
  s= paint_state (t, s);
  if (is_shape (n) && n != "line") {
    string f= s.fill;
    int b= search_forwards ("url(", 0, f);
    if (b < 0) return;
    int e= search_forwards (")", b, f);
    if (e < 0) return;
    string id= trim_spaces (f (b + 4, e));
    if (N(id) > 1 && (id[0] == '"' || id[0] == '\'')) id= id (1, N(id) - 1);
    if (N(id) < 2 || id[0] != '#' || !ids->contains (id (1, N(id)))) return;
    tree p= ids[id (1, N(id))];
    if (el_name (p) != "pattern" || refused->contains (id)) return;
    svg_pattern P;
    tree g;
    // (a pattern which is not handled is read once)
    string pid= id (1, N(id));
    if (!read_pattern (p, P, pattern_width[pid], pattern_cap[pid])) {
      refused (id)= 1;
      return;
    }
    if (!hatched (t, s, P, g)) return;
    // the outline, which may be dashed, after the hatching
    tree o= copy (t);
    set_property (o, "fill", "none");
    g << o;
    // the transform and the opacity are those of the group, and its id
    if (has_attr (o, "transform")) remove_attr (o, "transform");
    set_property (o, "opacity", "");
    remove_attr (o, "opacity");
    if (has_attr (o, "id")) {
      set_attr (g, "id", get_attr (o, "id"));
      remove_attr (o, "id");
    }
    t= g;
    changed= true;
    return;
  }
  for (int k= 2; k < N(t); k++) patterns (t[k], s, ids, refused, changed);
}

/******************************************************************************
* The interface
******************************************************************************/

// the relative references of the <image>s made absolute (the rewritten
// file is read from memory, where they would be relative to nothing)
static void
absolute_images (tree t, string base) {
  if (!is_element (t)) return;
  if (el_name (t) == "image") {
    string k= has_attr (t, "xlink:href")? string ("xlink:href"): string ("href");
    string h= trim_spaces (get_attr (t, k));
    bool scheme= false;
    for (int i= 0; i < N(h); i++) {
      if (h[i] == ':') { scheme= (i > 1); break; }
      if (!is_alpha (h[i]) && !is_digit (h[i]) && h[i] != '+' && h[i] != '-' &&
          h[i] != '.') break;
    }
    bool drive= (N(h) >= 2 && is_alpha (h[0]) && h[1] == ':');
    if (h != "" && h[0] != '/' && h[0] != '\\' && h[0] != '#' &&
        !scheme && !drive)
      set_attr (t, k, base * "/" * h);
  }
  for (int k= 2; k < N(t); k++) absolute_images (t[k], base);
}

// the characters of a path which XML needs as entities in an attribute
static string
xml_escape (string s) {
  string r;
  for (int i= 0; i < N(s); i++)
    if (s[i] == '&') r << "&amp;";
    else if (s[i] == '<') r << "&lt;";
    else if (s[i] == '"') r << "&quot;";
    else if (s[i] == '\'') r << "&apos;";
    else r << s[i];
  return r;
}

string
svg_rewrite (string s, int what, svg_text_measure measure, string base,
             double size) {
  if (N(s) > SVG_MAX_SIZE) return s;
  string l= locase_all (s);
  // (CSS may set the colour, which is not read here: such a file is left
  // as it is)
  bool cc= (what & SVG_CURRENT_COLOR) &&
           search_forwards ("currentcolor", 0, l) >= 0 &&
           search_forwards ("<style", 0, s) < 0;
  // text styled by CSS (<style>, classes) cannot be measured, nor its
  // selectors kept when the text is split
  bool tr= (what & SVG_TEXT_RUNS) && measure != NULL &&
           search_forwards ("<tspan", 0, s) >= 0 &&
           search_forwards ("<style", 0, s) < 0;
  bool pa= (what & SVG_PATTERNS) && search_forwards ("<pattern", 0, s) >= 0;
  bool da= (what & SVG_DASHES) && search_forwards ("dasharray", 0, s) >= 0;
  if (!cc && !tr && !pa && !da) return s;
  text_units= ((what & SVG_UNITS_AS_NUMBERS)? qtsvg_old_units: qtsvg_units);
  // the capacity of the meter, in work, bytes (the result is at most 8 MB
  // larger than 4 times the original) and time
  svg_work_left= 1.0e8 + 100.0 * N(s);
  svg_bytes_left= 8.0e6 + 4.0 * N(s);
  svg_deadline= texmacs_time () + SVG_MAX_TIME;
  svg_since= 0;
  tree doc;
  if (!svg_parse (s, doc)) return s;
  bool changed= false;
  if (cc) current_color (doc, changed);
  if (tr) {
    svg_font_state f;
    f.family= "";
    f.weight= "400";
    f.style= "normal";
    f.anchor= "start";
    f.size= (size > 0? size: 16.0);
    f.unknown= false;
    f.size_unknown= false;
    text_runs (doc, f, measure, false, changed);
  }
  svg_paint_state ps;
  ps.fill= "black";
  ps.stroke= "none";
  if (pa) {
    hashmap<string,tree> ids;
    collect_ids (doc, ids);
    hashmap<string,int> refused (0);
    pattern_width= hashmap<string,string> ("");
    pattern_cap= hashmap<string,string> ("");
    pattern_strokes (doc, "1", "butt");
    patterns (doc, ps, ids, refused, changed);
  }
  if (da) dashes (doc, ps, changed);
  if (!changed || svg_out ()) return s;
  if (base != "") absolute_images (doc, xml_escape (base));
  string r;
  int limit= (int) min (8.0e6 + 4.0 * N(s), 1.0e9);
  svg_print (doc, r, limit);
  if (N(r) > limit) return s;
  return r;
}
