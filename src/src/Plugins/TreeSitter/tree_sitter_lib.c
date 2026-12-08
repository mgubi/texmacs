/******************************************************************************
* MODULE     : tree_sitter_lib.c
* DESCRIPTION: the C runtime of tree-sitter, compiled as one unit
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

/* The runtime is vendored in tree-sitter/ (MIT, see tree-sitter/README). */

#include "tree-sitter/src/lib.c"

/* The furthest point which the lexer read (one past the last byte read)
   for the tokens of a tree which end before the byte x, have some text
   which is not blank (spaces, newlines) and were read beyond the byte l;
   0 when there are none. tree-sitter keeps, with each token, how far the
   lexer looked after it to make it (lookahead_bytes, which tells it the
   tokens to lex again after an edit), and with each node the furthest of
   its tokens. A token whose lexer read up to the end of the text, a
   comment or a string which does not end there, depends on what comes
   after that end (syntax_region.cpp: the parts of a long region). The
   newlines and the indentations made by external scanners (Python,
   Haskell) read the next lines which are not blank or comments, and are
   left out. The walk enters only the nodes which were read beyond l: in a
   text without such a token, those of the end of the text, about the depth
   of the tree (the repetitions of tree-sitter are balanced). */

static uint32_t
ts_subtree__read_past (Subtree t, uint32_t start, uint32_t x, uint32_t l,
                       const char* text, uint32_t n) {
  // (start: the byte where the padding of t starts)
  uint32_t s= start + ts_subtree_padding (t).bytes;
  uint32_t e= s + ts_subtree_size (t).bytes;
  uint32_t end= e + ts_subtree_lookahead_bytes (t);
  if (s >= x || end <= l) return 0;
  uint32_t k= ts_subtree_child_count (t);
  if (k == 0) {
    if (e >= x) return 0;
    for (uint32_t i= s; i < e && i < n; i++)
      if (text[i] != ' ' && text[i] != '\t' && text[i] != '\r' && text[i] != '\n')
        return end;
    return 0;
  }
  uint32_t r= 0, off= start;
  for (uint32_t i= 0; i < k && off < x; i++) {
    Subtree c= ts_subtree_children (t)[i];
    uint32_t v= ts_subtree__read_past (c, off, x, l, text, n);
    if (v > r) r= v;
    off += ts_subtree_total_bytes (c);
  }
  return r;
}

uint32_t
ts_tree_read_past (const TSTree* t, uint32_t x, uint32_t l,
                   const char* text, uint32_t n) {
  return ts_subtree__read_past (t->root, 0, x, l, text, n);
}
