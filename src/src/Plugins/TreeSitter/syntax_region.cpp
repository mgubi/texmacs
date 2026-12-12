/******************************************************************************
* MODULE     : syntax_region.cpp
* DESCRIPTION: the tree-sitter syntax trees of the code regions of documents
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "code_lines.hpp"
#include "code_regions.hpp"
#include "syntax_region.hpp"
#include "ts_captures.hpp"
#include "language.hpp"
#include "converter.hpp"
#include "hashmap.hpp"
#include "tree-sitter/include/tree_sitter/api.h"
#include <stdlib.h>
#include <string.h>
#include <algorithm>
#include <vector>
#include <string>

const TSLanguage* tree_sitter_get_language (int language);
void tree_sitter_query_run (int query, TSNode root, const char* text,
                            array<int>& r, int from= 0, int to= -1);
void tree_sitter_query_injections (int query, TSNode root, const char* text,
                                   array<int>& ranges, array<string>& languages,
                                   int from= 0, int to= -1);
void tree_sitter_query_node_captures (int query, TSNode root, const char* text,
                                      ts_node_captures& r);

/******************************************************************************
* Decoding the TeXmacs encoding
******************************************************************************/

/* The parser reads the lines as they are: Cork bytes and entities <name>.
   The decode function gives one code point for one Cork byte or for one
   entity, so that the byte offsets of tree-sitter are positions in the
   TeXmacs strings. */

static int32_t cork_table[256];
static bool cork_table_ready= false;
static hashmap<string,int> entity_table (-1);

static void
init_cork_table () {
  for (int c= 0; c < 256; c++) {
    if (c < 128) { cork_table[c]= c; continue; }
    string u= cork_to_utf8 (string ((char) c));
    int i= 0;
    cork_table[c]= (N(u) > 0)? (int32_t) decode_from_utf8 (u, i): 0xFFFD;
  }
  cork_table_ready= true;
}

static int32_t
entity_code_point (string name) {
  // name is <...>
  if (entity_table->contains (name)) return entity_table[name];
  int32_t r= 0xFFFD;
  if (N(name) > 3 && name[1] == '#') {
    r= 0;
    for (int i= 2; i < N(name) - 1; i++) {
      char c= name[i];
      int d= (c >= '0' && c <= '9')? c - '0':
             (c >= 'a' && c <= 'f')? c - 'a' + 10:
             (c >= 'A' && c <= 'F')? c - 'A' + 10: -1;
      if (d < 0) { r= 0xFFFD; break; }
      r= 16 * r + d;
    }
  }
  else {
    string u= cork_to_utf8 (name);
    if (N(u) > 0 && u != name) {
      int i= 0;
      r= (int32_t) decode_from_utf8 (u, i);
    }
  }
  entity_table (name)= r;
  return r;
}

static uint32_t
texmacs_decode (const uint8_t* s, uint32_t length, int32_t* code_point) {
  if (length == 0) { *code_point= -1; return 0; }
  if (s[0] == '<') {
    uint32_t j= 1;
    while (j < length && j < 64 && s[j] != '>' && s[j] != '<' && s[j] != '\n') j++;
    if (j < length && s[j] == '>' && j > 1) {
      *code_point= entity_code_point (string ((const char*) s, (int) j + 1));
      return j + 1;
    }
  }
  *code_point= cork_table[s[0]];
  return 1;
}

/******************************************************************************
* Regions
******************************************************************************/

struct syntax_region_rep {
  tree root;
  int language;
  array<string> lines;
  array<int> offsets;   // start of each line, and the total length + 1
  TSParser* parser;
  TSTree* ts_tree;
  int full_parses, incremental_parses;
  int version;                 // changes at each parse
  int hl_query, hl_injections, hl_epoch;  // the colours below are for these
  array<array<int> > hl_cols;  // colour per position, per line (or empty)
  array<bool> hl_dirty;        // the lines whose colours are out of date
  int ind_query, ind_version;  // the captures below are for these
  ts_node_captures ind_caps;   // of the query of indentation
  std::vector<struct injected_tree> injected;   // see below
  std::string text;            // the lines with their newlines, when
  int text_version;            // it is that of this version (else -1)
  int first;                   // the first line of the root (a part)
  array<int> unmatched;        // the brackets painted as errors (sorted
  int unmatched_version;       // starts), when for this version (else -1)
  int changed_start;           // the lines (local) which the last edit
  int changed_end;             // changed, or whose syntax it changed
};

// the tree of a part of a region in another language (an injection), kept
// and edited with the region, so that it is parsed again incrementally
struct injected_tree {
  int start, end;     // in the text of the region
  int language;
  TSTree* tree;
  string text;        // its text, when it was parsed
  bool fresh;         // tree is the parse of text
};

static TSTree* parse_text (int language, string text, TSTree* old);

static void
clear_injected (syntax_region_rep* r) {
  for (size_t i= 0; i < r->injected.size (); i++)
    ts_tree_delete (r->injected[i].tree);
  r->injected.clear ();
}

static TSPoint
point_in (string& s, int byte) {
  // the point of a byte of s
  uint32_t row= 0, col= 0;
  for (int i= 0; i < byte && i < N(s); i++)
    if (s[i] == '\n') { row++; col= 0; } else col++;
  return TSPoint { row, col };
}

static TSPoint
point_after (TSPoint p, string& ins) {
  for (int i= 0; i < N(ins); i++)
    if (ins[i] == '\n') { p.row++; p.column= 0; } else p.column++;
  return p;
}

static void
edit_injected (syntax_region_rep* r, int start, int old_end, int new_end,
               string ins, array<int>& changed, array<int>& parts) {
  // the edit start..old_end -> ins of the region on its injected trees: an
  // edit inside a part is made on its tree, which is parsed again at once,
  // one before it moves it, one across its bounds drops it. Appends to
  // changed the ranges (in the new text) where the syntax of the parts
  // changed, and to parts the ranges of the parts which were parsed again
  int delta= new_end - old_end;
  std::vector<injected_tree> kept;
  for (size_t i= 0; i < r->injected.size (); i++) {
    injected_tree it= r->injected[i];
    if (old_end < it.start) { it.start += delta; it.end += delta; }
    else if (start > it.end) ;
    else if (start >= it.start && old_end <= it.end) {
      int rs= start - it.start, ro= old_end - it.start;
      TSInputEdit e;
      e.start_byte= (uint32_t) rs;
      e.old_end_byte= (uint32_t) ro;
      e.new_end_byte= (uint32_t) (rs + N(ins));
      e.start_point= point_in (it.text, rs);
      e.old_end_point= point_in (it.text, ro);
      e.new_end_point= point_after (e.start_point, ins);
      ts_tree_edit (it.tree, &e);
      it.text= it.text (0, rs) * ins * it.text (ro, N(it.text));
      it.end += delta;
      TSTree* t= parse_text (it.language, it.text, it.tree);
      if (t != NULL) {
        uint32_t count;
        TSRange* rg= ts_tree_get_changed_ranges (it.tree, t, &count);
        for (uint32_t k= 0; k < count; k++)
          changed << (it.start + (int) rg[k].start_byte)
                  << (it.start + (int) rg[k].end_byte);
        free (rg);
        changed << (it.start + rs) << (it.start + rs + N(ins));
        parts << it.start << it.end;
        ts_tree_delete (it.tree);
        it.tree= t;
        it.fresh= true;
      }
      else it.fresh= false;
    }
    else { ts_tree_delete (it.tree); continue; }
    kept.push_back (it);
  }
  r->injected= kept;
}

static array<syntax_region_rep*> regions;
// the regions kept, the most recently used first: at most max_regions, of
// max_region_bytes of text in all (a document with many blocks of code
// would else parse them again at each edit, going round them)
static const int max_regions= 256;
static const int max_region_bytes= 32 * 1024 * 1024;

static int
region_bytes (syntax_region_rep* r) {
  return N(r->offsets) == 0? 0: r->offsets[N(r->offsets) - 1];
}

static void
flatten (tree t, string& r) {
  if (is_atomic (t)) r << t->label;
  else for (int i= 0; i < N(t); i++) flatten (t[i], r);
}

static array<string>
region_lines (tree t) {
  array<string> r;
  if (is_atomic (t)) r << t->label;
  else if (is_document (t))
    for (int i= 0; i < N(t); i++) {
      if (is_atomic (t[i])) r << t[i]->label;
      else { string s; flatten (t[i], s); r << s; }
    }
  else { string s; flatten (t, s); r << s; }
  return r;
}

static array<int>
line_offsets (array<string> lines) {
  array<int> r;
  int pos= 0;
  for (int i= 0; i < N(lines); i++) { r << pos; pos += N(lines[i]) + 1; }
  r << pos;
  return r;
}

static const char newline[]= "\n";
// (read after the last line: a newline and the next line, read_past)
static string* read_after= NULL;

static const char*
region_read (void* payload, uint32_t byte, TSPoint p, uint32_t* bytes_read) {
  (void) p;
  syntax_region_rep* r= (syntax_region_rep*) payload;
  int n= N(r->lines);
  if (read_after != NULL && n > 0 && (int) byte >= r->offsets[n] - 1) {
    int k= (int) byte - (r->offsets[n] - 1);
    if (k >= N(*read_after)) { *bytes_read= 0; return ""; }
    *bytes_read= (uint32_t) (N(*read_after) - k);
    return &((*read_after)[k]);
  }
  if (n == 0 || (int) byte >= r->offsets[n] - 1) { *bytes_read= 0; return ""; }
  // the line of the byte
  int lo= 0, hi= n - 1;
  while (lo < hi) {
    int mid= (lo + hi + 1) / 2;
    if (r->offsets[mid] <= (int) byte) lo= mid; else hi= mid - 1;
  }
  int col= (int) byte - r->offsets[lo];
  string& s= r->lines[lo];
  if (col < N(s)) {
    *bytes_read= (uint32_t) (N(s) - col);
    return &(s[col]);
  }
  *bytes_read= 1;
  return newline;
}

static TSPoint
point_of (array<int>& offsets, int byte) {
  int n= N(offsets) - 1;
  int lo= 0, hi= n - 1;
  if (n <= 0) return TSPoint { 0, 0 };
  while (lo < hi) {
    int mid= (lo + hi + 1) / 2;
    if (offsets[mid] <= byte) lo= mid; else hi= mid - 1;
  }
  return TSPoint { (uint32_t) lo, (uint32_t) (byte - offsets[lo]) };
}

// the full parses of all the regions since the start (tests: an edit of a
// long region parses part of it incrementally, not all of it again)
static int full_parses_total= 0;

int
syntax_region_full_parses () {
  return full_parses_total;
}

static void
region_parse (syntax_region_rep* r, TSTree* old) {
  if (old == NULL) full_parses_total++;
  TSInput input= { r, region_read, TSInputEncodingCustom, texmacs_decode };
  TSTree* t= ts_parser_parse (r->parser, old, input);
  if (old != NULL) ts_tree_delete (old);
  r->ts_tree= t;
  r->version++;
}

static string
segment (array<string>& lines, int a, int b) {
  // the lines a..b-1, each followed by a newline
  string s;
  for (int i= a; i < b; i++) s << lines[i] << "\n";
  return s;
}

static inline bool
same_line (string& x, string& y) {
  // (the strings of the lines which did not change are those of the
  // document: compared by their address first)
  return x.operator-> () == y.operator-> () || x == y;
}

static string
line_string (tree t) {
  if (is_atomic (t)) return t->label;
  string s; flatten (t, s); return s;
}

static bool
unchanged_line (string& old, tree t) {
  if (is_atomic (t)) return same_line (old, t->label);
  return old == line_string (t);
}

static const std::string&
region_text (syntax_region_rep* r) {
  // the text of the lines, made again only after a parse which did not
  // keep it up to date (a keystroke changes it in place: update_lines; it
  // is given to the queries as it is, without a copy)
  if (r->text_version != r->version) {
    std::string text;
    text.reserve (max (r->offsets[N(r->lines)], 0));
    for (int i= 0; i < N(r->lines); i++) {
      if (i > 0) text += '\n';
      text.append (&(r->lines[i][0]), N(r->lines[i]));
    }
    r->text.swap (text);
    r->text_version= r->version;
  }
  return r->text;
}

static array<int> unmatched_brackets (TSTree* t);

static void
update_lines (syntax_region_rep* r, int a, int b, array<string> mid) {
  // the lines a..n0-b-1 of the region are now mid: the tree is edited and
  // parsed again; the lines, their offsets, the text and the colours are
  // changed in place when the number of the lines stays (a keystroke),
  // else made again
  array<string>& old= r->lines;
  int n0= N(old), m= N(mid), n1= a + m + b;
  // the changed lines, with the newlines which follow them (a virtual
  // newline after the last line, the same in both texts)
  string os= segment (old, a, n0 - b), ns= segment (mid, 0, m);
  int p= 0;
  while (p < N(os) && p < N(ns) && os[p] == ns[p]) p++;
  int s= 0;
  while (s < N(os) - p && s < N(ns) - p && os[N(os)-1-s] == ns[N(ns)-1-s]) s++;
  int base= r->offsets[a];
  int start= base + p, old_end= base + N(os) - s, new_end= base + N(ns) - s;
  TSInputEdit e;
  e.start_byte= (uint32_t) start;
  e.old_end_byte= (uint32_t) old_end;
  e.new_end_byte= (uint32_t) new_end;
  e.start_point= point_of (r->offsets, start);
  e.old_end_point= point_of (r->offsets, old_end);
  bool text_ok= r->text_version == r->version && old_end <= (int) r->text.size ();
  bool unmatched_ok= r->unmatched_version == r->version;
  string mid_text= ns (p, N(ns) - s);
  if (n1 == n0) {
    int delta= N(ns) - N(os);
    for (int i= 0; i < m; i++) old[a + i]= mid[i];
    for (int i= a; i < a + m; i++) r->offsets[i+1]= r->offsets[i] + N(old[i]) + 1;
    for (int i= a + m + 1; i <= n0; i++) r->offsets[i] += delta;
  }
  else {
    array<string> cur;
    for (int i= 0; i < a; i++) cur << old[i];
    for (int i= 0; i < m; i++) cur << mid[i];
    for (int i= n0 - b; i < n0; i++) cur << old[i];
    r->lines= cur;
    r->offsets= line_offsets (cur);
  }
  e.new_end_point= point_of (r->offsets, new_end);
  ts_tree_edit (r->ts_tree, &e);
  array<int> inj_changed, inj_parts;
  edit_injected (r, start, old_end, new_end, mid_text, inj_changed, inj_parts);
  if (text_ok)
    r->text.replace (start, old_end - start, &(mid_text[0]), N(mid_text));
  TSTree* old_tree= ts_tree_copy (r->ts_tree);
  region_parse (r, r->ts_tree);
  if (text_ok) r->text_version= r->version;
  r->incremental_parses++;
  // the colours: those of the unchanged lines are kept, the changed lines
  // and those where the syntax changed (a comment opened above them...)
  // are out of date
  r->changed_start= 0;
  r->changed_end= n1 - 1;
  if (N(r->hl_cols) == n0) {
    r->changed_start= a;
    r->changed_end= a + m - 1;
    if (n1 == n0)
      for (int i= a; i < a + m; i++) {
        r->hl_cols[i]= array<int> ();
        r->hl_dirty[i]= true;
      }
    else {
      array<array<int> > cols;
      array<bool> dirty;
      for (int i= 0; i < a; i++) { cols << r->hl_cols[i]; dirty << r->hl_dirty[i]; }
      for (int i= 0; i < m; i++) { cols << array<int> (); dirty << true; }
      for (int i= n0 - b; i < n0; i++) { cols << r->hl_cols[i]; dirty << r->hl_dirty[i]; }
      r->hl_cols= cols;
      r->hl_dirty= dirty;
    }
    array<bool>& dirty= r->hl_dirty;
    uint32_t count;
    TSRange* ranges= ts_tree_get_changed_ranges (old_tree, r->ts_tree, &count);
    for (uint32_t k= 0; k < count; k++) {
      // (not the changes inside the parts in other languages which were
      // parsed again: a script of HTML is one token; their own changes are
      // below)
      int b1= (int) ranges[k].start_byte, b2= (int) ranges[k].end_byte;
      bool inside= false;
      for (int j= 0; j + 1 < N(inj_parts); j += 2)
        if (inj_parts[j] <= b1 && b2 <= inj_parts[j+1]) inside= true;
      if (inside) continue;
      int r1= (int) ranges[k].start_point.row;
      int r2= min ((int) ranges[k].end_point.row, n1 - 1);
      for (int i= max (r1, 0); i <= r2; i++) dirty[i]= true;
      r->changed_start= min (r->changed_start, max (r1, 0));
      r->changed_end= max (r->changed_end, r2);
    }
    free (ranges);
    for (int j= 0; j + 1 < N(inj_changed); j += 2) {
      int r1= (int) point_of (r->offsets, inj_changed[j]).row;
      int r2= min ((int) point_of (r->offsets, inj_changed[j+1]).row, n1 - 1);
      for (int i= max (r1, 0); i <= r2; i++) dirty[i]= true;
      r->changed_start= min (r->changed_start, max (r1, 0));
      r->changed_end= max (r->changed_end, r2);
    }
    // the lines of the brackets which became unmatched or matched again:
    // a closing bracket which becomes MISSING after an edit below (an
    // unclosed string) leaves the line of the opening one out of the
    // changed ranges (#815). Those of the previous parse are kept, moved
    // by the edit (else taken from the old tree, which was edited: its
    // bytes are those of the new text), so that one tree is walked per
    // key, and only its nodes with errors.
    array<int> u0;
    if (unmatched_ok) {
      int d= new_end - old_end;
      for (int i= 0; i < N(r->unmatched); i++) {
        int x= r->unmatched[i];
        if (x < start) u0 << x;
        else if (x >= old_end) u0 << x + d;
      }
    }
    else u0= unmatched_brackets (old_tree);
    array<int> u1= unmatched_brackets (r->ts_tree);
    r->unmatched= u1;
    r->unmatched_version= r->version;
    int size= r->offsets[n1], i0= 0, i1= 0;
    while (i0 < N(u0) || i1 < N(u1)) {
      int x;
      if (i1 >= N(u1) || (i0 < N(u0) && u0[i0] < u1[i1])) x= u0[i0++];
      else if (i0 >= N(u0) || u1[i1] < u0[i0]) x= u1[i1++];
      else { i0++; i1++; continue; }
      if (x >= 0 && x < size) {
        int row= (int) point_of (r->offsets, x).row;
        if (row >= 0 && row < n1) dirty[row]= true;
      }
    }
  }
  ts_tree_delete (old_tree);
}

static void
region_update (syntax_region_rep* r) {
  tree root= r->root;
  int n0= N(r->lines);
  if (is_document (root) && N(root) == n0) {
    // (a keystroke: the lines which changed, without a list of all of
    // them)
    // (a line with markup is compared by its text)
    int a= 0;
    while (a < n0 && unchanged_line (r->lines[a], root[a])) a++;
    if (a == n0) return;
    int b= 0;
    while (b < n0 - a && unchanged_line (r->lines[n0-1-b], root[n0-1-b])) b++;
    array<string> mid;
    for (int i= a; i < n0 - b; i++) mid << line_string (root[i]);
    update_lines (r, a, b, mid);
    return;
  }
  array<string> cur= region_lines (root);
  int n1= N(cur);
  // (the common first and last lines, as for the language servers, see
  // System/Language/code_regions.cpp)
  int a, b;
  if (!code_lines_common (r->lines, cur, a, b)) return;
  update_lines (r, a, b, range (cur, a, n1 - b));
}

static void
region_delete (syntax_region_rep* r) {
  clear_injected (r);
  if (r->ts_tree != NULL) ts_tree_delete (r->ts_tree);
  ts_parser_delete (r->parser);
  tm_delete (r);
}

static syntax_region_rep* new_region (tree root, int language,
                                      array<string> lines, int first);

static void release_orphans ();

static syntax_region_rep*
get_region (tree root, int language) {
  // the region of root, parsed and up to date, or NULL
  const TSLanguage* lang= tree_sitter_get_language (language);
  if (lang == NULL) return NULL;
  if (!cork_table_ready) init_cork_table ();
  for (int i= 0; i < N(regions); i++)
    if (strong_equal (regions[i]->root, root)) {
      syntax_region_rep* r= regions[i];
      // most recently used first
      for (int j= i; j > 0; j--) regions[j]= regions[j-1];
      regions[0]= r;
      if (r->language != language) {
        ts_parser_set_language (r->parser, lang);
        ts_tree_delete (r->ts_tree);
        r->language= language;
        r->lines= region_lines (root);
        r->offsets= line_offsets (r->lines);
        r->ts_tree= NULL;
        clear_injected (r);
        region_parse (r, NULL);
        r->full_parses++;
        r->hl_cols= array<array<int> > ();
      }
      else region_update (r);
      return r;
    }
  release_orphans ();
  syntax_region_rep* r= new_region (root, language, region_lines (root), 0);
  int total= region_bytes (r);
  for (int i= 0; i < N(regions); i++) total += region_bytes (regions[i]);
  while (N(regions) > 0 &&
         (N(regions) >= max_regions || total > max_region_bytes)) {
    total -= region_bytes (regions[N(regions) - 1]);
    region_delete (regions[N(regions) - 1]);
    regions->resize (N(regions) - 1);
  }
  regions << r;
  for (int j= N(regions) - 1; j > 0; j--) regions[j]= regions[j-1];
  regions[0]= r;
  return r;
}

static syntax_region_rep*
new_region (tree root, int language, array<string> lines, int first) {
  // a region of the lines of root (from the line first: a part), parsed
  const TSLanguage* lang= tree_sitter_get_language (language);
  syntax_region_rep* r= tm_new<syntax_region_rep> ();
  r->root= root;
  r->language= language;
  r->first= first;
  r->lines= lines;
  r->offsets= line_offsets (r->lines);
  r->parser= ts_parser_new ();
  r->ts_tree= NULL;
  r->full_parses= 1;
  r->incremental_parses= 0;
  r->version= 0;
  r->hl_query= -1;
  r->ind_query= -1;
  r->ind_version= -1;
  r->hl_injections= -1;
  r->hl_epoch= -1;
  r->text_version= -1;
  r->unmatched_version= -1;
  r->changed_start= 0;
  r->changed_end= N(lines) - 1;
  ts_parser_set_language (r->parser, lang);
  region_parse (r, NULL);
  return r;
}

/******************************************************************************
* Long regions: groups of parts
******************************************************************************/

/* A region of many lines (a long source file) is cut into parts, each a
   region of its own over a slice of the lines (from its first line), cut
   where a node at the top level of the syntax tree starts (or a node in a
   part_container at the top level, the declarations of Haskell): an edit
   reparses its part only (the cost of an incremental parse of tree-sitter
   grows with the nodes at the top level: 13 ms for 100000 lines of C).
   A part is joined to the next when an edit leaves an error in its last
   node at the top level, or a token whose lexer read beyond the first
   character of the next part (an unclosed comment: the next part may be in
   it, read_past), and split when it is too long (where no error comes
   before the cut, and no token before it was read beyond the first
   character after it). The
   requests go to the part of their line, their lines made local to it and
   those of their answers global again (row_base); those about the whole
   region gather the answers of all the parts. */

#define GROUP_MIN_ROWS 6000
#define PART_ROWS 2000

struct syntax_group_rep {
  tree root;
  int language;
  array<syntax_region_rep*> parts;
};

static array<syntax_group_rep*> groups;
static const int max_groups= 8;

static int row_base= 0;   // added to the rows of the answers (of a part)

static array<string>
slice_lines (tree root, int first, int count) {
  array<string> r;
  for (int i= first; i < first + count; i++) r << line_string (root[i]);
  return r;
}

extern "C" uint32_t ts_tree_read_past (const TSTree* t, uint32_t a, uint32_t c,
                                       uint32_t b, const char* text, uint32_t n);

static int error_count (TSTree* t);
static bool container_tree (TSTree* t);

static int
read_past (syntax_region_rep* r, int row) {
  // how far the lexer read (one past the last byte, 0 if not there) for
  // the tokens of r before the line row (local), if it read beyond the
  // first character of that line (see ts_tree_read_past, tree_sitter_lib.c).
  // Such a token, e.g. a comment or a string which does not end before
  // row, depends on the lines from row on: a part which ends there would be
  // parsed without them, so that a comment opened in it and closed in a
  // later part, even in a part without errors (the end of another comment),
  // would be code (#814). For row = the number of lines (the end of a part),
  // the tree is that of the lines followed by a newline and the next line
  // of the root, as in the whole text, parsed again incrementally from the
  // tree of the part: at the end of the text, the last token, or a newline
  // of Python which reads the indentation of the next line, could not be
  // told apart from a comment which reads to the end of the text.
  int n= N(r->lines);
  if (row <= 0 || row > n) return 0;
  if (row < n) {
    uint32_t c= (uint32_t) r->offsets[row];
    return (int) ts_tree_read_past (r->ts_tree, 0, c, c + 1, NULL, 0);
  }
  tree root= r->root;
  if (!is_document (root) || r->first + n >= N(root)) return 0;
  // (the next lines up to the first one which is not blank, which is read
  // up to its first character which is not a space)
  string after;
  int first= -1;
  for (int i= r->first + n; i < N(root) && first < 0; i++) {
    string l= line_string (root[i]);
    after << "\n";
    for (int j= 0; j < N(l); j++)
      if (l[j] != ' ' && l[j] != '\t' && l[j] != '\r') { first= N(after) + j; break; }
    after << l;
  }
  if (first < 0) return 0;
  // (in Haskell, more lines: the end of the part may be read otherwise
  // with the declarations after it, an empty do block for instance, which
  // the errors of the parse with them tell)
  bool container= container_tree (r->ts_tree);
  if (container) {
    int i= r->first + n;
    for (int j= 0; j < N(after); j++) if (after[j] == '\n') i++;
    for (int k= 0; k < 12 && i < N(root); k++, i++)
      after << "\n" << line_string (root[i]);
  }
  int end= r->offsets[n] - 1;
  TSTree* t= ts_tree_copy (r->ts_tree);
  TSInputEdit e;
  e.start_byte= e.old_end_byte= (uint32_t) end;
  e.new_end_byte= (uint32_t) (end + N(after));
  e.start_point= e.old_end_point= point_of (r->offsets, end);
  int last_nl= N(after) - 1;
  while (after[last_nl] != '\n') last_nl--;
  int rows= 0;
  for (int i= 0; i < N(after); i++) if (after[i] == '\n') rows++;
  e.new_end_point= TSPoint { (uint32_t) (n - 1 + rows),
                             (uint32_t) (N(after) - 1 - last_nl) };
  ts_tree_edit (t, &e);
  TSInput input= { r, region_read, TSInputEncodingCustom, texmacs_decode };
  read_after= &after;
  TSTree* u= ts_parser_parse (r->parser, t, input);
  read_after= NULL;
  ts_tree_delete (t);
  if (u == NULL) return 0;
  int v= (int) ts_tree_read_past (u, 0, (uint32_t) (end + 1),
                                  (uint32_t) (end + first + 1), NULL, 0);
  if (container && v == 0) {
    // (the errors of the part followed by the next lines, against those of
    // the part and of the next lines alone)
    // (decoded as the part: Cork writes -> as -<gtr>, which read as such
    // gave errors which the lines do not have)
    TSTree* w= parse_text (r->language, after (1, N(after)), NULL);
    int alone= error_count (r->ts_tree) + (w == NULL? 0: error_count (w));
    if (w != NULL) ts_tree_delete (w);
    if (error_count (u) > alone) v= 1;
  }
  ts_tree_delete (u);
  return v;
}

static bool
is_blank_line (string& s) {
  for (int i= 0; i < N(s); i++)
    if (s[i] != ' ' && s[i] != '\t' && s[i] != '\r') return false;
  return true;
}

static int
error_count (TSTree* t) {
  // the ERROR and MISSING nodes of t (a walk of the nodes with errors only,
  // with a cursor: ts_node_child walks the children from the first)
  TSTreeCursor c= ts_tree_cursor_new (ts_tree_root_node (t));
  int r= 0;
  bool done= false;
  while (!done) {
    TSNode x= ts_tree_cursor_current_node (&c);
    if (ts_node_is_error (x) || ts_node_is_missing (x)) r++;
    if (ts_node_has_error (x) && ts_tree_cursor_goto_first_child (&c)) continue;
    while (!ts_tree_cursor_goto_next_sibling (&c))
      if (!ts_tree_cursor_goto_parent (&c)) { done= true; break; }
  }
  ts_tree_cursor_delete (&c);
  return r;
}

static bool
end_may_read_past (syntax_region_rep* r, int e0) {
  // after an edit of r: may a token of r read beyond its end (read_past,
  // which parses r again)? The lookahead of the tokens whose syntax did not
  // change is that of before, which was checked. Only a change of the
  // syntax of the last line which is not blank, or after it (the tokens
  // there read to the end of the text: the last one, the newlines of
  // Python), or a token which is not blank, starts in the lines whose
  // syntax changed and was read to the end (a comment opened there), may
  // make a token read beyond the end. (A part with an error of before,
  // from which tree-sitter recovered, may have such tokens before: they
  // were checked, and are not asked about at each key.) And an edit which
  // adds errors (e0: those of before): when tree-sitter recovers from an
  // error, the tokens of the attempts which it gives up are gone, with what
  // their lexer read (an unclosed #= of Julia), which the parse with the
  // next lines may see.
  int n= N(r->lines);
  if (n == 0) return false;
  if (error_count (r->ts_tree) > e0) return true;
  int lb= n - 1;
  while (lb > 0 && is_blank_line (r->lines[lb])) lb--;
  if (r->changed_end >= lb) return true;
  int a= r->offsets[max (0, min (r->changed_start, n - 1))];
  int c= r->offsets[min (r->changed_end + 1, n)];
  // (from the start of a token which holds the first changed line: a block
  // comment of Haskell, which nests, read to the end of the part after a
  // "{-" typed inside it, though the comment had ended there before)
  TSNode leaf= ts_node_descendant_for_byte_range (ts_tree_root_node (r->ts_tree),
                                                  (uint32_t) a, (uint32_t) a);
  if (!ts_node_is_null (leaf) && ts_node_child_count (leaf) == 0 &&
      (int) ts_node_start_byte (leaf) < a)
    a= (int) ts_node_start_byte (leaf);
  int end= r->offsets[n] - 1;
  const std::string& text= region_text (r);
  return ts_tree_read_past (r->ts_tree, (uint32_t) a, (uint32_t) c,
                            (uint32_t) end, text.data (),
                            (uint32_t) text.size ()) > 0;
}

static bool
part_container (TSNode n) {
  // a node at the top level which holds the nodes of the top level of its
  // language, one after the other, and nothing else: its children are the
  // places to cut at, as those of the root. The root of Haskell holds the
  // header of the module, its imports and then all its declarations in one
  // node declarations, so that a file of Haskell was never cut (#1083).
  // (A node with delimiters, as a namespace of C++ or an object of JSON,
  // is not one: a part which starts or ends inside it would be an error.)
  return ts_node_is_named (n) && strcmp (ts_node_type (n), "declarations") == 0;
}

static bool comment_node (TSNode n);

static bool
tail_has_error (syntax_region_rep* r) {
  // is there an error in the last node at the top level of r?
  TSNode top= ts_tree_root_node (r->ts_tree);
  uint32_t k= ts_node_child_count (top);
  if (!ts_node_has_error (top) || k == 0) return false;
  TSNode last= ts_node_child (top, k - 1);
  // (in Haskell, the last node which is not a comment, in the
  // declarations: an error anywhere in them is not at the end of the
  // part, and a cut at a signature leaves its comment at the end of the
  // part before)
  if (container_tree (r->ts_tree)) {
    uint32_t i= k;
    while (i > 1 && comment_node (ts_node_child (top, i - 1))) i--;
    last= ts_node_child (top, i - 1);
    if (part_container (last)) {
      uint32_t m= ts_node_child_count (last);
      while (m > 1 && comment_node (ts_node_child (last, m - 1))) m--;
      if (m > 0) last= ts_node_child (last, m - 1);
    }
  }
  return ts_node_has_error (last) || ts_node_is_error (top);
}

static bool
starts_module (string& s) {
  // does the line start with the word module? At the start of a part of
  // Haskell, it would be the header of the module, which it is not in the
  // declarations of the whole text (a splice "module Z")
  return starts (s, "module") && (N(s) == 6 || s[6] == ' ' || s[6] == '\t');
}

static bool
container_tree (TSTree* t) {
  // a tree of a language with a part_container (Haskell, whose grammar has
  // a node declarations): the rules of the parts which are particular to
  // such languages apply to it only. (By the language, once: the
  // declarations may come after many pragmas and comments at the top level)
  static const TSLanguage* last= NULL;
  static bool last_r= false;
  const TSLanguage* lang= ts_tree_language (t);
  if (lang != last) {
    const char* name= "declarations";
    last_r= ts_language_symbol_for_name (lang, name, (uint32_t) strlen (name),
                                         true) != 0;
    last= lang;
  }
  return last_r;
}

static bool
comment_node (TSNode n) {
  // (also the pragmas and the lines of CPP of Haskell, which are not
  // declarations)
  const char* t= ts_node_type (n);
  return strstr (t, "comment") != NULL || strcmp (t, "haddock") == 0 ||
         strcmp (t, "pragma") == 0 || strcmp (t, "cpp") == 0;
}

static bool
part_start_ok (syntax_region_rep* r) {
  // does the first line of r which is not blank start at its first column,
  // as the node at which it was cut? An edit which indents it makes it the
  // continuation of the end of the previous part in the whole text (the
  // layout of Haskell), which the part, parsed alone, does not see
  // A part which the parse reads with the header of a module (a line
  // "module X where", also after comments and pragmas) is not one either:
  // in the whole text, it is in the declarations. (Haskell only: a tree
  // with a part_container)
  if (!container_tree (r->ts_tree)) return true;
  TSNode top= ts_tree_root_node (r->ts_tree);
  uint32_t k= ts_node_child_count (top);
  for (uint32_t i= 0; i < k; i++)
    if (strcmp (ts_node_type (ts_node_child (top, i)), "header") == 0)
      return false;
  // (the first node which is not a comment, also in the declarations: a
  // line commented out at the start of the part leaves the lines after it)
  for (uint32_t i= 0; i < k; i++) {
    TSNode ch= ts_node_child (top, i);
    if (comment_node (ch)) continue;
    if (part_container (ch)) {
      uint32_t m= ts_node_child_count (ch);
      for (uint32_t j= 0; j < m; j++) {
        TSNode d= ts_node_child (ch, j);
        if (!comment_node (d)) return ts_node_start_point (d).column == 0;
      }
      continue;
    }
    return ts_node_start_point (ch).column == 0;
  }
  return true;
}

static array<int>
cut_rows (syntax_region_rep* r, int target) {
  // the lines (local) where r may be cut into parts of some target lines:
  // the starts of nodes at the top level (or in a part_container there),
  // after a node without error, and where no token before was read beyond
  // the first character of the line (read_past: a row before the end of
  // what was read is not asked again, so that a comment which does not end
  // is asked about once)
  array<int> cuts;
  TSNode top= ts_tree_root_node (r->ts_tree);
  TSTreeCursor c= ts_tree_cursor_new (top);
  int n= N(r->lines), last= 0, read= 0, depth= 0;
  bool error= false, after_signature= false;
  if (ts_tree_cursor_goto_first_child (&c))
    while (true) {
      TSNode ch= ts_tree_cursor_current_node (&c);
      // (not after a node with an error: a module whose declarations are
      // between braces, which the grammar reads with an error at the brace)
      if (depth == 0 && !error && part_container (ch) &&
          ts_tree_cursor_goto_first_child (&c)) {
        depth++;
        continue;
      }
      int row= (int) ts_node_start_point (ch).row;
      // (a node without error at the cut too: a line which the whole text
      // reads as an error may be read otherwise at the start of a part, as
      // "module X where" in the declarations of Haskell, and no line which
      // starts with module there)
      if (!error && !after_signature &&
          !(depth > 0 && (ts_node_has_error (ch) || ts_node_is_error (ch) ||
                          starts_module (r->lines[row]))) &&
          row >= last + target && row <= n - target / 2 &&
          ts_node_start_point (ch).column == 0 &&
          read <= r->offsets[row] + 1 && (read= read_past (r, row)) == 0) {
        cuts << row;
        last= row;
      }
      error= ts_node_has_error (ch) || ts_node_is_error (ch);
      // (not between a signature of Haskell and its function, which the
      // query of the colours takes together: the signature is coloured as
      // a function when a function follows it)
      after_signature= depth > 0 && strcmp (ts_node_type (ch), "signature") == 0;
      // the next node: the next sibling, else that of the container
      bool more= true;
      while (!ts_tree_cursor_goto_next_sibling (&c))
        if (depth == 0 || !ts_tree_cursor_goto_parent (&c)) {
          more= false;
          break;
        }
        else depth--;
      if (!more) break;
    }
  ts_tree_cursor_delete (&c);
  return cuts;
}

static array<syntax_region_rep*>
cut_region (syntax_region_rep* r, array<int> cuts) {
  // the parts of the lines of r (from its first line), at its cuts (given
  // by cut_rows)
  array<syntax_region_rep*> parts;
  int start= 0, n= N(r->lines);
  cuts= copy (cuts);
  cuts << n;
  for (int i= 0; i < N(cuts); i++) {
    parts << new_region (r->root, r->language, range (r->lines, start, cuts[i]),
                         r->first + start);
    start= cuts[i];
  }
  return parts;
}

static void
group_delete (syntax_group_rep* g) {
  for (int i= 0; i < N(g->parts); i++) region_delete (g->parts[i]);
  tm_delete (g);
}

static int
group_rows (syntax_group_rep* g) {
  int n= 0;
  for (int i= 0; i < N(g->parts); i++) n += N(g->parts[i]->lines);
  return n;
}

static void
group_replace (syntax_group_rep* g, int k1, int k2,
               array<syntax_region_rep*> news) {
  // the parts k1..k2 become news
  array<syntax_region_rep*> parts;
  for (int i= 0; i < k1; i++) parts << g->parts[i];
  parts << news;
  for (int i= k2 + 1; i < N(g->parts); i++) parts << g->parts[i];
  for (int i= k1; i <= k2; i++) region_delete (g->parts[i]);
  g->parts= parts;
}

static void
group_join (syntax_group_rep* g, int k1, int k2, int delta) {
  // the parts k1..k2 as one, parsed again (delta: the lines which an edit
  // in them inserted, or removed when negative)
  int first= g->parts[k1]->first;
  int count= g->parts[k2]->first + N(g->parts[k2]->lines) - first + delta;
  array<syntax_region_rep*> news;
  news << new_region (g->root, g->language,
                      slice_lines (g->root, first, count), first);
  group_replace (g, k1, k2, news);
}

static void
group_update (syntax_group_rep* g) {
  // the parts after an edit of the lines: the part of the edit is parsed
  // again incrementally (the parts of an edit over several are joined);
  // those after it are moved by the number of lines inserted or removed
  tree root= g->root;
  int np= N(g->parts);
  int n0= group_rows (g), n1= N(root);
  // the first line which changed, and the number of those at the end
  // which did not (in the old lines)
  int a= 0, ka= np - 1;
  bool found= false;
  for (int k= 0; k < np && !found; k++) {
    syntax_region_rep* p= g->parts[k];
    for (int i= 0; i < N(p->lines); i++, a++)
      if (a >= n1 || !unchanged_line (p->lines[i], root[a])) {
        found= true; ka= k; break; }
  }
  if (!found && n0 == n1) return;
  int b= 0, kb= ka;
  bool stop= false;
  for (int k= np - 1; k >= 0 && !stop; k--) {
    syntax_region_rep* p= g->parts[k];
    for (int i= N(p->lines) - 1; i >= 0; i--) {
      if (b >= n0 - a || b >= n1 - a ||
          !unchanged_line (p->lines[i], root[n1 - 1 - b])) {
        stop= true; kb= k; break; }
      b++;
    }
  }
  if (kb < ka) kb= ka;
  int delta= n1 - n0;
  syntax_region_rep* pa= g->parts[ka];
  bool tail_error= tail_has_error (g->parts[kb]);
  bool check_end= true;
  if (ka == kb) {
    int al= a - pa->first;
    int bl= max (0, pa->first + N(pa->lines) - (n0 - b));
    int count= N(pa->lines) + delta;
    int e0= ka + 1 < np? error_count (pa->ts_tree): 0;
    update_lines (pa, al, bl,
                  slice_lines (root, pa->first + al, count - al - bl));
    check_end= ka + 1 < np && end_may_read_past (pa, e0);
  }
  else group_join (g, ka, kb, delta);
  for (int k= ka + 1; k < N(g->parts); k++) g->parts[k]->first += delta;
  // an error which an edit left at the end of the part, or a token whose
  // lexer read into the next one (a comment which does not end in it): the next
  // one goes with it (it may be in a comment which does not end any more),
  // until the comment ends in the joined parts. (The parts joined are
  // twice as many at each step: a comment which does not end, typed in a
  // file of 100000 lines, joined the parts after it one by one, parsing
  // the joined lines again at each step, 3 s.)
  int more= 1;
  while (ka + 1 < N(g->parts) &&
         ((!tail_error && tail_has_error (g->parts[ka])) ||
          (check_end && read_past (g->parts[ka], N(g->parts[ka]->lines)) > 0))) {
    group_join (g, ka, min (ka + more, N(g->parts) - 1), 0);
    more *= 2;
    check_end= true;
  }
  // the part of the edit, when its first line which is not blank does not
  // start at the first column any more (part_start_ok), goes with the
  // previous one (the lines of the other parts did not change)
  if (ka > 0 && !part_start_ok (g->parts[ka])) {
    group_join (g, ka - 1, ka, 0);
    ka--;
  }
  // a part which is too long is cut again (when it is no longer in error,
  // and when its tree has a place to cut at: cut_rows reads the tree which
  // the part has, linear in its nodes at the top level, while cut_region
  // parses the new parts from scratch, so that a part without such a
  // place, e.g. indented statements at the top level of a C file, no node
  // of which starts a line, was parsed whole again at each key)
  if (N(g->parts[ka]->lines) > 3 * PART_ROWS && !tail_has_error (g->parts[ka])) {
    array<int> cuts= cut_rows (g->parts[ka], PART_ROWS);
    // (with a cut, two parts or more)
    if (N(cuts) > 0) group_replace (g, ka, ka, cut_region (g->parts[ka], cuts));
  }
}

static syntax_group_rep*
get_group (tree root, int language) {
  // the group of the parts of a long region, up to date, or NULL (the
  // region is not long)
  if (!is_document (root)) return NULL;
  for (int i= 0; i < N(groups); i++)
    if (strong_equal (groups[i]->root, root)) {
      syntax_group_rep* g= groups[i];
      for (int j= i; j > 0; j--) groups[j]= groups[j-1];
      groups[0]= g;
      if (g->language != language) {
        group_delete (g);
        groups= range (groups, 1, N(groups));
        break;
      }
      group_update (g);
      return g;
    }
  if (N(root) < GROUP_MIN_ROWS) return NULL;
  if (tree_sitter_get_language (language) == NULL) return NULL;
  if (!cork_table_ready) init_cork_table ();
  release_orphans ();
  syntax_region_forget (root);
  // (cut where the parse of the whole region has nodes at the top level;
  // without such a place, the whole region is the one part, and is not
  // parsed a second time)
  syntax_region_rep* whole= new_region (root, language, region_lines (root), 0);
  syntax_group_rep* g= tm_new<syntax_group_rep> ();
  g->root= root;
  g->language= language;
  array<int> cuts= cut_rows (whole, PART_ROWS);
  if (N(cuts) == 0) g->parts << whole;
  else {
    g->parts= cut_region (whole, cuts);
    region_delete (whole);
  }
  if (N(groups) >= max_groups) {
    group_delete (groups[N(groups) - 1]);
    groups->resize (N(groups) - 1);
  }
  groups << g;
  for (int j= N(groups) - 1; j > 0; j--) groups[j]= groups[j-1];
  groups[0]= g;
  return g;
}

static syntax_region_rep*
region_at (tree root, int language, int& row) {
  // the region of the line row, or of its part in a long region (row is
  // then local to it, and row_base set for the answers)
  row_base= 0;
  syntax_group_rep* g= get_group (root, language);
  if (g == NULL) return get_region (root, language);
  int k= N(g->parts) - 1;
  while (k > 0 && row < g->parts[k]->first) k--;
  syntax_region_rep* p= g->parts[k];
  row -= p->first;
  row_base= p->first;
  return p;
}

static array<syntax_region_rep*>
regions_of (tree root, int language) {
  // the region, or the parts of a long region
  row_base= 0;
  syntax_group_rep* g= get_group (root, language);
  if (g != NULL) return g->parts;
  array<syntax_region_rep*> r;
  syntax_region_rep* x= get_region (root, language);
  if (x != NULL) r << x;
  return r;
}

void
syntax_region_forget (tree root) {
  for (int i= 0; i < N(groups); i++)
    if (strong_equal (groups[i]->root, root)) {
      group_delete (groups[i]);
      for (int j= i; j + 1 < N(groups); j++) groups[j]= groups[j+1];
      groups->resize (N(groups) - 1);
      break;
    }
  for (int i= 0; i < N(regions); i++)
    if (strong_equal (regions[i]->root, root)) {
      region_delete (regions[i]);
      for (int j= i; j + 1 < N(regions); j++) regions[j]= regions[j+1];
      regions->resize (N(regions) - 1);
      return;
    }
}

static bool
detached_root (tree root) {
  // is root detached from the documents? obtain_ip gives the detached path
  // for a tree whose document was closed, and also for a tree which has no
  // observer of its position, so a tree which was never in a document (made
  // by a script, typeset apart) is released too: it is parsed again if it is
  // highlighted again. Keeping those trees to the cache instead was worse:
  // highlighting big files fills the 256 slots with roots which have an
  // observer but no position (about 1650 evictions in one run of the audit,
  // 11 of them of roots with a position; they are, we guess, the copies of
  // the code blocks which the typesetter makes), and they pushed out the
  // regions of the open documents.
  path ip= obtain_ip (root);
  return !is_nil (ip) && !ip_attached (ip);
}

static void
release_orphans () {
  // The regions of the documents which were closed. The tree of a closed
  // buffer is held by its region, with the syntax tree and the colours of
  // its text, as long as no newer region pushes it out of the cache: some
  // megabytes for each file opened and closed again (#765).
  for (int i= N(groups) - 1; i >= 0; i--)
    if (detached_root (groups[i]->root)) {
      group_delete (groups[i]);
      for (int j= i; j + 1 < N(groups); j++) groups[j]= groups[j+1];
      groups->resize (N(groups) - 1);
    }
  for (int i= N(regions) - 1; i >= 0; i--)
    if (detached_root (regions[i]->root)) {
      region_delete (regions[i]);
      for (int j= i; j + 1 < N(regions); j++) regions[j]= regions[j+1];
      regions->resize (N(regions) - 1);
    }
}

/******************************************************************************
* Requests
******************************************************************************/

string
syntax_region_sexp (tree root, int language) {
  // (of the parts one after the other, in a long region)
  array<syntax_region_rep*> rs= regions_of (root, language);
  string result;
  for (int i= 0; i < N(rs); i++) {
    char* s= ts_node_string (ts_tree_root_node (rs[i]->ts_tree));
    result << string (s);
    free (s);
  }
  return result;
}

static object
point_object (TSPoint p) {
  // (the line in the root: that of a part plus its first line)
  return list_object (object ((int) p.row + row_base), object ((int) p.column));
}

static object
node_object (TSNode n, const char* field) {
  // (type named? (row column) (row column) field)
  array<object> l;
  l << object (string (ts_node_type (n)));
  l << object (ts_node_is_named (n));
  l << point_object (ts_node_start_point (n));
  l << point_object (ts_node_end_point (n));
  l << (field == NULL? object (false): object (string (field)));
  return as_list_object (l);
}

object
syntax_region_node_at (tree root, int language, int row, int column) {
  // the nodes around a position, innermost first
  return syntax_region_node_range (root, language, row, column, row, column);
}

object
syntax_region_node_range (tree root, int language,
                          int row1, int col1, int row2, int col2) {
  // the nodes which contain a range, innermost first (in the part of its
  // start, in a long region)
  int base= row1;
  syntax_region_rep* r= region_at (root, language, row1);
  row2= max (0, row2 - (base - row1));
  array<object> l;
  if (r == NULL) return as_list_object (l);
  TSPoint p1= { (uint32_t) row1, (uint32_t) col1 };
  TSPoint p2= { (uint32_t) row2, (uint32_t) col2 };
  TSNode top= ts_tree_root_node (r->ts_tree);
  TSNode n= ts_node_descendant_for_point_range (top, p1, p2);
  while (!ts_node_is_null (n)) {
    TSNode parent= ts_node_parent (n);
    const char* field= NULL;
    if (!ts_node_is_null (parent)) {
      for (uint32_t i= 0; i < ts_node_child_count (parent); i++)
        if (ts_node_eq (ts_node_child (parent, i), n)) {
          field= ts_node_field_name_for_child (parent, i);
          break;
        }
    }
    l << node_object (n, field);
    n= parent;
  }
  return as_list_object (l);
}

object
syntax_region_last_nodes (tree root, int language) {
  // the root, its last child, the last child of that one..., outermost
  // first: where the text ends (an empty block of Python is found there)
  array<syntax_region_rep*> rs= regions_of (root, language);
  array<object> l;
  if (N(rs) == 0) return as_list_object (l);
  syntax_region_rep* r= rs[N(rs) - 1];
  row_base= r->first;
  TSNode n= ts_tree_root_node (r->ts_tree);
  while (!ts_node_is_null (n)) {
    l << node_object (n, NULL);
    uint32_t k= ts_node_child_count (n);
    if (k == 0) break;
    n= ts_node_child (n, k - 1);
  }
  return as_list_object (l);
}

static void
collect_errors (TSTreeCursor* c, TSNode parent, array<object>& l) {
  // the errors of the node at the cursor and below it; a missing node comes
  // with the range of its parent (the string of which it is the missing
  // closing quote, or the statement of a missing ;). The cursor walks the
  // children: ts_node_child (n, i) costs i, in a wide error node
  TSNode n= ts_tree_cursor_current_node (c);
  if (ts_node_is_error (n) || ts_node_is_missing (n)) {
    array<object> e;
    e << object (string (ts_node_is_missing (n)? "missing": "error"));
    e << point_object (ts_node_start_point (n));
    e << point_object (ts_node_end_point (n));
    if (ts_node_is_missing (n) && !ts_node_is_null (parent))
      e << list_object (point_object (ts_node_start_point (parent)),
                        point_object (ts_node_end_point (parent)));
    l << as_list_object (e);
    if (ts_node_is_missing (n)) return;
  }
  if (!ts_node_has_error (n)) return;
  if (ts_tree_cursor_goto_first_child (c)) {
    do collect_errors (c, n, l);
    while (ts_tree_cursor_goto_next_sibling (c));
    ts_tree_cursor_goto_parent (c);
  }
}

object
syntax_region_errors (tree root, int language) {
  // (kind (row column) (row column)) for each error and missing node, and
  // for a missing node the range ((row column) (row column)) of its parent
  array<syntax_region_rep*> rs= regions_of (root, language);
  array<object> l;
  TSNode none= { { 0, 0, 0, 0 }, NULL, NULL };
  for (int i= 0; i < N(rs); i++) {
    row_base= rs[i]->first;
    TSTreeCursor c= ts_tree_cursor_new (ts_tree_root_node (rs[i]->ts_tree));
    collect_errors (&c, none, l);
    ts_tree_cursor_delete (&c);
  }
  row_base= 0;
  return as_list_object (l);
}

array<int>
syntax_region_statistics (tree root, int language) {
  // the number of full and of incremental parses of the region (of its
  // parts), and of its parts when it has some
  array<int> a;
  array<syntax_region_rep*> rs= regions_of (root, language);
  if (N(rs) == 0) return a;
  int full= 0, incr= 0;
  for (int i= 0; i < N(rs); i++) {
    full += rs[i]->full_parses; incr += rs[i]->incremental_parses; }
  a << full << incr;
  if (N(rs) > 1) a << N(rs);
  return a;
}

/******************************************************************************
* Colours of the lines
******************************************************************************/

struct ts_capture { int start, end, color; };

static bool
capture_less (const ts_capture& a, const ts_capture& b) {
  // in the order of the text, and the outer node first
  if (a.start != b.start) return a.start < b.start;
  return a.end > b.end;
}

object
syntax_region_captures (tree root, int language, int query) {
  // the captures of a query in the region, in the order of the text, after
  // the predicates: (capture (row column) (row column))
  array<syntax_region_rep*> rs= regions_of (root, language);
  array<object> l;
  for (int k= 0; k < N(rs); k++) {
    syntax_region_rep* r= rs[k];
    row_base= r->first;
    const std::string& text= region_text (r);
    array<int> caps;
    const char* ctext= text.c_str ();
    tree_sitter_query_run (query, ts_tree_root_node (r->ts_tree), ctext, caps);
    for (int i= 0; i + 2 < N(caps); i += 3)
      l << list_object (object (caps[i+2]),
                        point_object (point_of (r->offsets, caps[i])),
                        point_object (point_of (r->offsets, caps[i+1])));
  }
  row_base= 0;
  return as_list_object (l);
}

static void
paint_captures (array<int>& caps, array<int>& colors, array<int>& paint,
                int offset, int end) {
  // paint the captures (start, end, capture index) of a query, shifted by
  // offset, between max (offset, 0) and end (paint has end positions). As in tree-sitter-highlight, the last pattern which
  // captures a node gives its colour (none when its capture has no colour),
  // and an inner node is painted over an outer one. Nodes are told apart
  // by their ranges.
  std::vector<ts_capture> v;
  for (int i= 0; i + 2 < N(caps); i += 3) {
    int c= caps[i+2];
    int col= (c >= 0 && c < N(colors))? colors[c]: 0;
    v.push_back (ts_capture { caps[i] + offset, caps[i+1] + offset, col });
  }
  std::stable_sort (v.begin (), v.end (), capture_less);
  for (size_t k= 0; k < v.size (); k++) {
    if (k + 1 < v.size () && v[k].start == v[k+1].start && v[k].end == v[k+1].end)
      continue;
    if (v[k].color == 0) continue;
    int a= max (v[k].start, max (offset, 0)), b= min (v[k].end, end);
    for (int i= a; i < b; i++) paint[i]= v[k].color;
  }
}

struct text_input { const char* s; uint32_t n; };

static const char*
text_read (void* payload, uint32_t byte, TSPoint p, uint32_t* bytes_read) {
  (void) p;
  text_input* t= (text_input*) payload;
  if (byte >= t->n) { *bytes_read= 0; return ""; }
  *bytes_read= t->n - byte;
  return t->s + byte;
}

static TSTree*
parse_text (int language, string text, TSTree* old) {
  // the tree of text in language, incrementally from old (edited) if given
  const TSLanguage* lang= tree_sitter_get_language (language);
  if (lang == NULL) return NULL;
  TSParser* p= ts_parser_new ();
  if (!ts_parser_set_language (p, lang)) { ts_parser_delete (p); return NULL; }
  c_string ctext (text);
  text_input in= { (const char*) ctext, (uint32_t) N(text) };
  TSInput input= { &in, text_read, TSInputEncodingCustom, texmacs_decode };
  TSTree* t= ts_parser_parse (p, old, input);
  ts_parser_delete (p);
  return t;
}

static const int max_injected= 64;      // trees kept per region
static const int max_injection_depth= 3;

static void
paint_injection (syntax_region_rep* r, const char* text, int start, int end,
                 int language, int query, int injections, array<int>& colors,
                 array<int>& paint, int from, int to,
                 ts_injection_resolver resolve, int depth) {
  // the text start..end parsed in another language and painted with its
  // highlight query, where it meets from..to (paint holds these positions);
  // then the injections of that language in it. The tree of a part of the
  // region (r) is kept and parsed again incrementally; those of the parts
  // in it (r NULL) are not
  const TSLanguage* lang= tree_sitter_get_language (language);
  if (lang == NULL || start >= end) return;
  string sub (text + start, end - start);
  TSTree* old= NULL;
  bool fresh= false;
  int slot= -1;
  if (r != NULL)
    for (size_t i= 0; i < r->injected.size (); i++) {
      injected_tree& it= r->injected[i];
      if (it.start == start && it.end == end && it.language == language &&
          it.text == sub) {
        old= it.tree; fresh= it.fresh; slot= (int) i; break;
      }
    }
  TSTree* t= fresh? old: parse_text (language, sub, old);
  if (t == NULL) return;
  // the predicates read the text of the injection, from its start
  c_string csub (sub);
  array<int> caps;
  int sub_from= max (from - start, 0), sub_to= min (to, end) - start;
  tree_sitter_query_run (query, ts_tree_root_node (t), csub, caps, sub_from, sub_to);
  // (an injection which starts before from has a negative offset)
  paint_captures (caps, colors, paint, start - from, min (end, to) - from);
  if (injections >= 0 && resolve != NULL && depth < max_injection_depth) {
    array<int> ranges;
    array<string> names;
    tree_sitter_query_injections (injections, ts_tree_root_node (t), csub,
                                  ranges, names, sub_from, sub_to);
    for (int k= 0; k < N(names); k++) {
      int lan2, query2, injections2;
      array<int> colors2;
      if (resolve (names[k], lan2, query2, colors2, injections2))
        paint_injection (NULL, text, start + ranges[2*k],
                         start + min (ranges[2*k+1], N(sub)), lan2, query2,
                         injections2, colors2, paint, from, to, resolve,
                         depth + 1);
    }
  }
  if (r == NULL) ts_tree_delete (t);
  else if (slot >= 0) {
    if (!fresh) ts_tree_delete (r->injected[slot].tree);
    r->injected[slot].tree= t;
    r->injected[slot].fresh= true;
  }
  else {
    if ((int) r->injected.size () >= max_injected) {
      ts_tree_delete (r->injected[0].tree);
      r->injected.erase (r->injected.begin ());
    }
    r->injected.push_back (injected_tree { start, end, language, t, sub, true });
  }
}

static bool
bracket_type (const char* t) {
  return t[0] != '\0' && t[1] == '\0' && strchr ("()[]{}", t[0]) != NULL;
}

static char
opening_bracket (char c) {
  return c == ')'? '(': c == ']'? '[': c == '}'? '{': '\0';
}

static void
paint_node (TSNode n, array<int>& paint, int from, int to, int code,
            array<int>* starts) {
  // (with starts, the start of the node is appended to it instead, see
  // unmatched_brackets)
  if (starts != NULL) { (*starts) << (int) ts_node_start_byte (n); return; }
  int a= max ((int) ts_node_start_byte (n), from);
  int b= min ((int) ts_node_end_byte (n), to);
  for (int i= a; i < b; i++) paint[i - from]= code;
}

static void
paint_missing (TSNode ch, TSNode* open, array<int>& paint, int from, int to,
               int code, array<int>* starts) {
  // ch is a MISSING closing bracket: the opening one before it is painted
  // (open: the last opening bracket of each kind seen, ( [ {)
  const char* type= ts_node_type (ch);
  char o= opening_bracket (type[0]);
  int k= (o == '(')? 0: (o == '['? 1: 2);
  if (o != '\0' && !ts_node_is_null (open[k]))
    paint_node (open[k], paint, from, to, code, starts);
}

static void
paint_unmatched (TSNode n, array<int>& paint, int from, int to, int code,
                 array<int>* starts= NULL) {
  // paint in the colour code the brackets which error recovery left
  // unmatched: those directly in an ERROR node, and the opening bracket of
  // a node where a closing one is MISSING (only the nodes with errors are
  // visited, and of their children those from the bytes from to to: a
  // cursor goes to the first one, ts_node_child would count them all; the
  // opening brackets are remembered on the way, ts_node_prev_sibling would
  // look for each one from the root)
  if (!ts_node_has_error (n)) return;
  if ((int) ts_node_end_byte (n) < from || (int) ts_node_start_byte (n) > to) return;
  bool err= ts_node_is_error (n);
  TSNode open[3]= { TSNode (), TSNode (), TSNode () };
  for (int k= 0; k < 3; k++) open[k].id= NULL;
  bool past= false;
  TSTreeCursor c= ts_tree_cursor_new (n);
  // (a MISSING node has no width: one which ends at from is there too)
  if (ts_tree_cursor_goto_first_child_for_byte (&c, (uint32_t) max (from - 1, 0)) >= 0)
    do {
      TSNode ch= ts_tree_cursor_current_node (&c);
      if ((int) ts_node_start_byte (ch) > to) { past= true; break; }
      const char* type= ts_node_type (ch);
      if (!ts_node_is_named (ch) && bracket_type (type) &&
          opening_bracket (type[0]) == '\0') {
        int k= (type[0] == '(')? 0: (type[0] == '['? 1: 2);
        if (!ts_node_is_missing (ch)) open[k]= ch;
      }
      if (ts_node_is_missing (ch) && bracket_type (type))
        paint_missing (ch, open, paint, from, to, code, starts);
      else if (err && !ts_node_is_named (ch) && bracket_type (type))
        paint_node (ch, paint, from, to, code, starts);
      else paint_unmatched (ch, paint, from, to, code, starts);
    } while (ts_tree_cursor_goto_next_sibling (&c));
  ts_tree_cursor_delete (&c);
  // (the walk stopped after the bytes: a MISSING closing bracket is the last
  // child, as error recovery puts it, whose opening one may be in them)
  if (past) {
    uint32_t k= ts_node_child_count (n);
    if (k > 0) {
      TSNode last= ts_node_child (n, k - 1);
      if (ts_node_is_missing (last) && bracket_type (ts_node_type (last)))
        paint_missing (last, open, paint, from, to, code, starts);
    }
  }
}

static array<int>
unmatched_brackets (TSTree* t) {
  // the starts of the brackets which paint_unmatched paints in the colour
  // of errors, in the whole tree
  // (sorted, without repetitions)
  array<int> l, none;
  TSNode top= ts_tree_root_node (t);
  if (ts_node_has_error (top))
    paint_unmatched (top, none, 0, (int) ts_node_end_byte (top) + 1, 0, &l);
  if (N(l) > 1) {
    std::sort (&l[0], &l[0] + N(l));
    int k= 1;
    for (int i= 1; i < N(l); i++)
      if (l[i] != l[k-1]) l[k++]= l[i];
    l->resize (k);
  }
  return l;
}

static void
mark_tokens (TSNode top, array<int>& paint, int from, int to) {
  // the starts of the leaves of the tree between from and to (bytes of the
  // text), as TS_TOKEN_START in paint (which starts at from); the nodes
  // before from are skipped, the walk ends at the first node after to
  TSTreeCursor c= ts_tree_cursor_new (top);
  bool done= false;
  while (!done) {
    TSNode n= ts_tree_cursor_current_node (&c);
    int a= (int) ts_node_start_byte (n), b= (int) ts_node_end_byte (n);
    if (a >= to) break;
    if (b > from) {
      if (ts_tree_cursor_goto_first_child_for_byte (&c, (uint32_t) from) >= 0)
        continue;
      if (a >= from && b > a) paint[a - from] |= TS_TOKEN_START;
    }
    while (!ts_tree_cursor_goto_next_sibling (&c))
      if (!ts_tree_cursor_goto_parent (&c)) { done= true; break; }
  }
  ts_tree_cursor_delete (&c);
}

static array<array<int> >
highlight_region (syntax_region_rep* r, int query, array<int> colors,
                  int injections, ts_injection_resolver resolve,
                  int epoch, array<int>* recoloured, bool* all) {
  // the colour codes of each position of each line, for the query with the
  // colour code of each capture (0: no colour; see paint_captures); then
  // the injections (a query of injections.scm, or -1): the ranges which it
  // gives in other languages, coloured by the highlighters of these
  // languages (resolve, which epoch changes) over the colours of the region,
  // and the injections in those (see paint_injection).
  // The starts of the tokens of the tree are marked (TS_TOKEN_START).
  // After an edit, only the lines whose colours are out of date are
  // coloured again (the query runs on their bytes); their rows are appended
  // to recoloured, when given, and all is set when they are all of them
  // (the region is new, or its query, its injections or its epoch).
  int base= r->first;   // (the rows of recoloured are those of the root)

  int n= N(r->lines);
  if (r->hl_query != query || r->hl_injections != injections ||
      r->hl_epoch != epoch || N(r->hl_cols) != n) {
    r->hl_cols= array<array<int> > (n);
    r->hl_dirty= array<bool> (n);
    for (int i= 0; i < n; i++) r->hl_dirty[i]= true;
    r->hl_query= query;
    r->hl_injections= injections;
    r->hl_epoch= epoch;
    if (all != NULL) *all= true;
  }
  int first= 0, last= n - 1;
  while (first < n && !r->hl_dirty[first]) first++;
  while (last >= first && !r->hl_dirty[last]) last--;
  if (first > last) return r->hl_cols;
  const std::string& text= region_text (r);
  int from= r->offsets[first];
  int to= r->offsets[last] + N(r->lines[last]);
  array<int> caps;
  const char* ctext= text.c_str ();
  TSNode top= ts_tree_root_node (r->ts_tree);
  tree_sitter_query_run (query, top, ctext, caps, from, to);
  array<int> paint (to - from);
  for (int i= 0; i < to - from; i++) paint[i]= 0;
  paint_captures (caps, colors, paint, -from, to - from);
  if (injections >= 0 && resolve != NULL) {
    array<int> ranges;
    array<string> names;
    tree_sitter_query_injections (injections, top, ctext, ranges, names, from, to);
    for (int k= 0; k < N(names); k++) {
      int lan2, query2, injections2;
      array<int> colors2;
      if (resolve (names[k], lan2, query2, colors2, injections2))
        paint_injection (r, ctext, ranges[2*k], min (ranges[2*k+1], (int) text.size ()),
                         lan2, query2, injections2, colors2, paint, from, to,
                         resolve, 1);
    }
  }
  paint_unmatched (top, paint, from, to, encode_color ("error"));
  mark_tokens (top, paint, from, to);
  for (int i= first; i <= last; i++) {
    int m= N(r->lines[i]), o= r->offsets[i] - from;
    array<int> c (m);
    for (int j= 0; j < m; j++) c[j]= paint[o + j];
    r->hl_cols[i]= c;
    r->hl_dirty[i]= false;
    if (recoloured != NULL) (*recoloured) << i + base;
  }
  return r->hl_cols;
}

array<array<array<int> > >
syntax_region_highlight (tree root, int language, int query, array<int> colors,
                         int injections, ts_injection_resolver resolve,
                         int epoch, array<int>* recoloured, bool* all) {
  // (see highlight_region; in a long region, the colours of its parts one
  // after the other: each part colours the lines of its edits. They are
  // given part by part: appending them into one array of the lines copied
  // the lines before each part again, at each key, quadratic in the number
  // of parts; and the caller only needs the lines which were coloured)
  array<syntax_region_rep*> rs= regions_of (root, language);
  array<array<array<int> > > parts (N(rs));
  for (int k= 0; k < N(rs); k++)
    parts[k]= highlight_region (rs[k], query, colors, injections, resolve,
                                epoch, recoloured, all);
  return parts;
}

/******************************************************************************
* Errors after an insertion
******************************************************************************/

static int
count_errors (TSNode n) {
  if (!ts_node_has_error (n)) return 0;
  int r= (ts_node_is_error (n) || ts_node_is_missing (n))? 1: 0;
  uint32_t k= ts_node_child_count (n);
  for (uint32_t i= 0; i < k; i++) r += count_errors (ts_node_child (n, i));
  return r;
}

int
syntax_region_errors_with (tree root, int language, int row, int col, string ins) {
  // the number of ERROR and MISSING nodes of the region if ins were
  // inserted at the point (the tree of the region is reparsed in a copy,
  // incrementally); -1 without a tree (of the part of the point, in a
  // long region)
  syntax_region_rep* r= region_at (root, language, row);
  if (r == NULL || row < 0 || row >= N(r->lines)) return -1;
  if (N(ins) == 0) return count_errors (ts_tree_root_node (r->ts_tree));
  int pos= r->offsets[row] + min (max (col, 0), N(r->lines[row]));
  const std::string& rt= region_text (r);
  string text (rt.c_str (), (int) rt.size ());
  text= text (0, pos) * ins * text (pos, N(text));
  array<string> new_lines;
  int last= 0;
  for (int i= 0; i <= N(text); i++)
    if (i == N(text) || text[i] == '\n') { new_lines << text (last, i); last= i + 1; }
  array<int> new_offsets= line_offsets (new_lines);
  TSTree* t= ts_tree_copy (r->ts_tree);
  TSInputEdit e;
  e.start_byte= e.old_end_byte= (uint32_t) pos;
  e.new_end_byte= (uint32_t) (pos + N(ins));
  e.start_point= e.old_end_point= point_of (r->offsets, pos);
  e.new_end_point= point_of (new_offsets, pos + N(ins));
  ts_tree_edit (t, &e);
  TSParser* p= ts_parser_new ();
  ts_parser_set_language (p, tree_sitter_get_language (language));
  c_string ctext (text);
  text_input in= { (const char*) ctext, (uint32_t) N(text) };
  TSInput input= { &in, text_read, TSInputEncodingCustom, texmacs_decode };
  TSTree* t2= ts_parser_parse (p, t, input);
  int n= t2 == NULL? -1: count_errors (ts_tree_root_node (t2));
  if (t2 != NULL) ts_tree_delete (t2);
  ts_tree_delete (t);
  ts_parser_delete (p);
  return n;
}

/******************************************************************************
* Moves between the nodes
******************************************************************************/

static bool
point_before (TSPoint a, TSPoint b) {
  return a.row < b.row || (a.row == b.row && a.column < b.column);
}

static bool
point_equal (TSPoint a, TSPoint b) {
  return a.row == b.row && a.column == b.column;
}

array<int>
syntax_region_node_move (tree root, int language, int row, int col, int dir) {
  // the start (row column) of the node where a structured move goes from
  // the point: the next (dir 1) or previous (-1) named sibling of the
  // largest named node which starts at the point (or of an ancestor, when
  // there is none; the previous of a point inside a node is its start), the
  // first ancestor which starts before the point (2), the first named
  // descendant which starts after it (-2); empty when there is none
  array<int> r;
  syntax_region_rep* reg= region_at (root, language, row);
  if (reg == NULL) return r;
  TSNode top= ts_tree_root_node (reg->ts_tree);
  TSPoint p= { (uint32_t) row, (uint32_t) col };
  TSNode node= ts_node_named_descendant_for_point_range (top, p, p);
  if (ts_node_is_null (node)) return r;
  TSNode target= { { 0, 0, 0, 0 }, NULL, NULL };
  if (dir == 1 || dir == -1) {
    if (point_equal (ts_node_start_point (node), p))
      while (true) {
        TSNode up= ts_node_parent (node);
        if (ts_node_is_null (up) || ts_node_is_null (ts_node_parent (up)) ||
            !point_equal (ts_node_start_point (up), p)) break;
        node= up;
      }
    if (dir == -1 && point_before (ts_node_start_point (node), p))
      target= node;
    else
      for (TSNode n= node; !ts_node_is_null (n); n= ts_node_parent (n)) {
        TSNode s= dir == 1? ts_node_next_named_sibling (n):
                            ts_node_prev_named_sibling (n);
        if (!ts_node_is_null (s)) { target= s; break; }
      }
  }
  else if (dir == 2) {
    for (TSNode n= ts_node_parent (node); !ts_node_is_null (n); n= ts_node_parent (n))
      if (point_before (ts_node_start_point (n), p)) { target= n; break; }
  }
  else if (dir == -2) {
    // the first named node after the point, inside the node at the point
    TSNode n= node;
    while (!ts_node_is_null (n) && ts_node_is_null (target)) {
      uint32_t k= ts_node_named_child_count (n);
      TSNode next= { { 0, 0, 0, 0 }, NULL, NULL };
      for (uint32_t i= 0; i < k; i++) {
        TSNode c= ts_node_named_child (n, i);
        if (point_before (p, ts_node_start_point (c))) { target= c; break; }
        if (!point_before (ts_node_end_point (c), p) &&
            point_before (p, ts_node_end_point (c))) { next= c; break; }
      }
      n= next;
    }
  }
  if (ts_node_is_null (target)) return r;
  TSPoint s= ts_node_start_point (target);
  r << (int) s.row + row_base << (int) s.column;
  return r;
}

static void
push_range (array<int>& r, TSNode n) {
  // the start and end (row column row column) of n, or -1 four times
  if (ts_node_is_null (n)) { r << -1 << -1 << -1 << -1; return; }
  TSPoint a= ts_node_start_point (n), b= ts_node_end_point (n);
  r << (int) a.row + row_base << (int) a.column
    << (int) b.row + row_base << (int) b.column;
}

static bool
encloses_with_brackets (TSNode n) {
  // does n start with an opening bracket and end with the matching one?
  uint32_t k= ts_node_child_count (n);
  if (k < 2) return false;
  TSNode a= ts_node_child (n, 0), b= ts_node_child (n, k - 1);
  const char* ta= ts_node_type (a);
  const char* tb= ts_node_type (b);
  return !ts_node_is_named (a) && !ts_node_is_named (b) && !ts_node_is_missing (b) &&
         bracket_type (ta) && bracket_type (tb) && opening_bracket (tb[0]) == ta[0];
}

array<int>
syntax_region_node_info (tree root, int language, int row, int col) {
  // the ranges around the point, for the structural edits: the node at the
  // point (the largest named node which starts there, or else the named
  // leaf which contains it), its next and previous named siblings, its
  // named parent (not the root), the innermost node around the point which
  // is a pair of brackets, and the largest named node which ends at the
  // point; empty without a tree
  array<int> r;
  syntax_region_rep* reg= region_at (root, language, row);
  if (reg == NULL) return r;
  TSNode top= ts_tree_root_node (reg->ts_tree);
  TSPoint p= { (uint32_t) row, (uint32_t) col };
  TSNode none= { { 0, 0, 0, 0 }, NULL, NULL };
  TSNode node= ts_node_named_descendant_for_point_range (top, p, p);
  if (!ts_node_is_null (node) && point_equal (ts_node_start_point (node), p))
    while (true) {
      TSNode up= ts_node_parent (node);
      if (ts_node_is_null (up) || ts_node_is_null (ts_node_parent (up)) ||
          !point_equal (ts_node_start_point (up), p)) break;
      node= up;
    }
  else if (!ts_node_is_null (node) && ts_node_named_child_count (node) != 0)
    node= none;   // inside a node with parts, but at none of them
  bool real= !ts_node_is_null (node) && !ts_node_is_null (ts_node_parent (node));
  push_range (r, real? node: none);
  push_range (r, real? ts_node_next_named_sibling (node): none);
  push_range (r, real? ts_node_prev_named_sibling (node): none);
  TSNode parent= real? ts_node_parent (node): none;
  while (!ts_node_is_null (parent) && !ts_node_is_named (parent))
    parent= ts_node_parent (parent);
  if (!ts_node_is_null (parent) && ts_node_is_null (ts_node_parent (parent)))
    parent= none;
  push_range (r, parent);
  TSNode pair= none;
  for (TSNode n= ts_node_descendant_for_point_range (top, p, p);
       !ts_node_is_null (n); n= ts_node_parent (n))
    if (encloses_with_brackets (n) && point_before (ts_node_start_point (n), p) &&
        point_before (p, ts_node_end_point (n))) { pair= n; break; }
  push_range (r, pair);
  TSNode before= none;
  if (col > 0) {
    TSPoint q= { (uint32_t) row, (uint32_t) (col - 1) };
    TSNode n= ts_node_named_descendant_for_point_range (top, q, q);
    if (!ts_node_is_null (n) && point_equal (ts_node_end_point (n), p)) {
      while (true) {
        TSNode up= ts_node_parent (n);
        if (ts_node_is_null (up) || ts_node_is_null (ts_node_parent (up)) ||
            !point_equal (ts_node_end_point (up), p)) break;
        n= up;
      }
      if (!ts_node_is_null (ts_node_parent (n))) before= n;
    }
  }
  push_range (r, before);
  return r;
}

/******************************************************************************
* Indentation by the queries of Neovim (indents.scm)
******************************************************************************/

/* A port of get_indent of nvim-treesitter (lua/nvim-treesitter/indent.lua):
   the captures @indent.begin, .end, .branch, .dedent, .align, .auto,
   .ignore and .zero of the query, with the properties indent.immediate,
   indent.start_at_same_line, indent.open_delimiter, indent.close_delimiter,
   indent.increment and indent.avoid_last_matching_next. Rows and columns
   are those of the lines of the region (positions in the TeXmacs strings).

   indent.lua is part of https://github.com/nvim-treesitter/nvim-treesitter
   (the queries of misc/tree-sitter/<grammar>/indents.scm are those of its
   commit d3e4a28b63961ba972b0945d66c73b6eec969953), Copyright the
   nvim-treesitter contributors, under the Apache License 2.0
   (TeXmacs/misc/tree-sitter/nvim-treesitter-LICENSE). Changed for TeXmacs
   in 2026: translated from Lua to C++, on the lines of a code region. */

// (the positions and columns are those of the core, System/Language/
// code_lines.cpp: a tab of a source file is the character <#9>, which goes
// to the next stop of every indent_tab columns, the step of the indentation
// asked for, which is the width of a tab where the lines are indented by
// tabs, see program-indent-step)
static int indent_tab= 8;

static int
indent_columns (string s) {
  // the offset of the first character of @s which is not blank
  return code_indent_end (s);
}

static int
indent_width (string s) {
  // the column of the first character of @s which is not blank
  return code_column (s, code_indent_end (s), indent_tab);
}

static string
trimmed (string s) {
  int a= code_indent_end (s), b= N(s);
  while (b > a && (s[b-1] == ' ' || s[b-1] == '\t' ||
                   (b - 4 >= a && is_source_tab (s, b-4))))
    b -= (s[b-1] == '>'? 4: 1);
  return s (a, b);
}

static int
char_column (string line, int col) {
  // the column of a position of a TeXmacs string in characters: an entity
  // <name> counts as one (as get-offset of prog/scheme-edit.scm), a tab
  // goes to its stop
  return code_column (line, col, indent_tab);
}

static bool
point_less (TSPoint a, TSPoint b) {
  return a.row < b.row || (a.row == b.row && a.column < b.column);
}

static ts_properties* captured (ts_node_captures& q, const char* name, TSNode n);

static int
lisp_indent (array<string>& lines, TSNode top, ts_node_captures& q, int row) {
  // the indentation of Lisp of prog/scheme-edit.scm on the tree: in the
  // innermost list (@indent.lisp) around the line, with the elements which
  // come before it, the first being the operator of arity i (indent.arity,
  // from the keywords of TeXmacs) or none: aligned with the reference
  // argument (the first element on the line of the last one, but not the
  // operator unless it is alone), or, for a keyword, the column of the
  // operator plus 3 for its first i arguments and plus 1 for the next one
  TSPoint p= { (uint32_t) row, 0 };
  TSNode n= ts_node_descendant_for_point_range (top, p, p);
  ts_properties* lisp= NULL;
  while (!ts_node_is_null (n)) {
    lisp= captured (q, "indent.lisp", n);
    if (lisp != NULL && point_less (ts_node_start_point (n), p)) break;
    lisp= NULL;
    n= ts_node_parent (n);
  }
  if (lisp == NULL) return 0;
  array<TSNode> elems;
  uint32_t k= ts_node_named_child_count (n);
  for (uint32_t i= 0; i < k; i++) {
    TSNode c= ts_node_named_child (n, i);
    if (std::string (ts_node_type (c)).find ("comment") != std::string::npos) continue;
    if ((int) ts_node_start_point (c).row >= row) break;
    elems << c;
  }
  int nr= N(elems);
  if (nr == 0) return 0;
  // the reference argument
  int j= nr - 1;
  while (j > 1 && ts_node_start_point (elems[j-1]).row == ts_node_start_point (elems[j]).row)
    j--;
  TSNode a= elems[j];
  auto offset= [&] (TSNode e) {
    TSPoint s= ts_node_start_point (e);
    return char_column (lines[s.row], (int) s.column);
  };
  if (!lisp->count ("indent.arity")) return offset (a);
  int arity= atoi ((*lisp)["indent.arity"].c_str ());
  if (nr <= arity) return offset (elems[0]) + 3;
  if (nr == arity + 1) return offset (elems[0]) + 1;
  return offset (a);
}

static TSNode
node_at (TSNode root, int row, int col) {
  TSPoint a= { (uint32_t) row, (uint32_t) max (col, 0) };
  TSPoint b= { (uint32_t) row, (uint32_t) max (col, 0) + 1 };
  return ts_node_descendant_for_point_range (root, a, b);
}

static ts_properties*
captured (ts_node_captures& q, const char* name, TSNode n) {
  // the properties of n as a node of the capture name, or NULL
  if (ts_node_is_null (n)) return NULL;
  auto it= q.find (name);
  if (it == q.end ()) return NULL;
  auto jt= it->second.find (n.id);
  return jt == it->second.end ()? NULL: &(jt->second);
}

static bool
find_delimiter (array<string>& lines, TSNode node, const std::string& delim,
                TSNode& child, bool& is_end) {
  // the child of type delim, and whether only spaces and delim follow it on
  // its line
  uint32_t n= ts_node_child_count (node);
  for (uint32_t i= 0; i < n; i++) {
    TSNode c= ts_node_child (node, i);
    if (std::string (ts_node_type (c)) != delim) continue;
    child= c;
    TSPoint e= ts_node_end_point (c);
    int row= (int) ts_node_start_point (c).row;
    string line= row < N(lines)? lines[row]: string ("");
    is_end= true;
    for (int k= (int) e.column; k < N(line); k++)
      if (is_source_tab (line, k)) k += 3;
      else if (line[k] != ' ' && line[k] != '\t' &&
               delim.find (line[k]) == std::string::npos)
        is_end= false;
    return true;
  }
  return false;
}

int
syntax_region_indent (tree root, int language, int query, int row, int tab) {
  indent_tab= max (1, tab);
  // the indentation of the line row by the query (indents.scm); -1 when
  // the line keeps the indentation it would have without the query
  // (@indent.auto), -2 without a syntax tree
  syntax_region_rep* r= region_at (root, language, row);
  if (r == NULL) return -2;
  array<string>& lines= r->lines;
  if (row < 0 || row >= N(lines)) return -2;
  TSNode top= ts_tree_root_node (r->ts_tree);
  if (r->ind_query != query || r->ind_version != r->version) {
    const std::string& text= region_text (r);
    const char* ctext= text.c_str ();
    r->ind_caps.clear ();
    tree_sitter_query_node_captures (query, top, ctext, r->ind_caps);
    r->ind_query= query;
    r->ind_version= r->version;
  }
  ts_node_captures& q= r->ind_caps;
  if (q.count ("indent.lisp")) return lisp_indent (lines, top, q, row);
  TSNode node= { { 0, 0, 0, 0 }, NULL, NULL };
  bool found= false;
  if (indent_columns (lines[row]) == N(lines[row])) {
    // a blank line: the node at the end of the previous line
    int prev= row - 1;
    while (prev >= 0 && indent_columns (lines[prev]) == N(lines[prev])) prev--;
    if (prev >= 0) {
      int ic= indent_columns (lines[prev]);
      string pl= trimmed (lines[prev]);
      node= node_at (top, prev, ic + N(pl) - 1);
      found= true;
      if (std::string (ts_node_type (node)).find ("comment") != std::string::npos) {
        // a comment at the end of the line does not count
        TSNode first= node_at (top, prev, ic);
        if (first.id != node.id) {
          int scol= (int) ts_node_start_point (node).column;
          pl= trimmed (lines[prev] (ic, max (scol, ic)));
          node= node_at (top, prev, ic + N(pl) - 1);
        }
      }
      if (captured (q, "indent.end", node) != NULL)
        node= node_at (top, row, indent_columns (lines[row]));
    }
  }
  else {
    node= node_at (top, row, indent_columns (lines[row]));
    found= true;
  }
  if (!found || ts_node_is_null (node)) return 0;
  if (captured (q, "indent.zero", node) != NULL) return 0;
  int indent= 0;
  std::unordered_map<int,bool> processed;
  while (!ts_node_is_null (node)) {
    ts_properties* begin= captured (q, "indent.begin", node);
    ts_properties* align= captured (q, "indent.align", node);
    int srow= (int) ts_node_start_point (node).row;
    int erow= (int) ts_node_end_point (node).row;
    if (begin == NULL && align == NULL && captured (q, "indent.auto", node) != NULL &&
        srow < row && row <= erow)
      return -1;
    if (begin == NULL && captured (q, "indent.ignore", node) != NULL &&
        srow < row && row <= erow)
      return 0;
    bool is_processed= false;
    bool done_row= processed[srow];
    if (!done_row &&
        ((captured (q, "indent.branch", node) != NULL && srow == row) ||
         (captured (q, "indent.dedent", node) != NULL && srow != row))) {
      indent -= tab;
      is_processed= true;
    }
    bool should= !done_row;
    bool in_err= false;
    if (should) {
      TSNode parent= ts_node_parent (node);
      in_err= !ts_node_is_null (parent) && ts_node_has_error (parent);
    }
    if (should && begin != NULL &&
        (srow != erow || in_err || begin->count ("indent.immediate")) &&
        (srow != row || begin->count ("indent.start_at_same_line"))) {
      indent += tab;
      is_processed= true;
    }
    if (in_err && align == NULL) {
      // the aligned indent of the first child, for an error node
      uint32_t n= ts_node_child_count (node);
      for (uint32_t i= 0; i < n; i++) {
        ts_properties* a= captured (q, "indent.align", ts_node_child (node, i));
        if (a != NULL) {
          q["indent.align"][node.id]= *a;
          align= captured (q, "indent.align", node);
          break;
        }
      }
    }
    if (should && align != NULL && (srow != erow || in_err) && srow != row) {
      ts_properties meta= *align;
      TSNode o_delim= node, c_delim= node;
      bool o_found= true, c_found= true, o_last= false, c_last= false;
      if (meta.count ("indent.open_delimiter"))
        o_found= find_delimiter (lines, node, meta["indent.open_delimiter"], o_delim, o_last);
      if (meta.count ("indent.close_delimiter"))
        c_found= find_delimiter (lines, node, meta["indent.close_delimiter"], c_delim, c_last);
      if (o_found) {
        int o_srow= (int) ts_node_start_point (o_delim).row;
        int o_scol= (int) ts_node_start_point (o_delim).column;
        int c_srow= c_found? (int) ts_node_start_point (c_delim).row: -1;
        bool absolute= false;
        if (o_last) {
          // a hanging indent (the line ends with the opening delimiter)
          indent += tab;
          if (c_last && c_srow >= 0 && c_srow < row) indent= max (indent - tab, 0);
        }
        else if (c_last && c_srow >= 0 && o_srow != c_srow && c_srow < row)
          indent= max (indent - tab, 0);
        else {
          int increment= 1;
          if (meta.count ("indent.increment"))
            increment= atoi (meta["indent.increment"].c_str ());
          indent= char_column (lines[o_srow], o_scol) + increment;
          absolute= true;
        }
        if (c_srow >= 0 && c_srow != o_srow && c_srow == row &&
            meta.count ("indent.avoid_last_matching_next") &&
            indent <= indent_width (lines[o_srow]) + tab)
          indent += tab;
        is_processed= true;
        if (absolute) return indent;
      }
    }
    processed[srow]= done_row || is_processed;
    node= ts_node_parent (node);
  }
  return indent;
}
