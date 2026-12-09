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

/* The parts of a long region (syntax_region.cpp) are parsed apart: a part
   is parsed as the whole text would be only when none of its tokens depends
   on the text after its end. tree-sitter keeps, with each token, how far
   the lexer looked after it to make it (lookahead_bytes, which tells it the
   tokens to lex again after an edit; it includes the scans which failed
   before the token was made), and with each node the furthest of its
   tokens. A place c where a line starts (after a newline at c - 1) is a
   place to cut at only if no token before it was read beyond the first
   character of that line: the last token before c reads the newline, and
   the newlines and indentations of external scanners (Python) read the
   first character of the line, while a comment or a string which does not
   end before c reads further (to its end, or to the end of the text). The
   walk enters only the nodes which contain c or were read beyond c + 1:
   about the depth of the tree (the repetitions of tree-sitter are
   balanced), unless there are such tokens. This is what tree-sitter keeps:
   when it recovers from an error, the tokens of the attempts which it
   gives up are gone, and with them what their lexer read (an unclosed
   block comment of Julia, a string of Python whose quotes are paired
   differently further on), so that such a dependence is not seen. */

static bool
ts__blank (const char* text, uint32_t n, uint32_t s, uint32_t e) {
  for (uint32_t i= s; i < e && i < n; i++)
    if (text[i] != ' ' && text[i] != '\t' && text[i] != '\r' && text[i] != '\n')
      return false;
  return true;
}

static uint32_t
ts_subtree__read_past (Subtree t, uint32_t start, uint32_t a, uint32_t c,
                       uint32_t b, const char* text, uint32_t n) {
  // (start: the byte where the padding of t starts)
  uint32_t s= start + ts_subtree_padding (t).bytes;
  uint32_t e= s + ts_subtree_size (t).bytes;
  uint32_t end= e + ts_subtree_lookahead_bytes (t);
  if (s >= c || end <= b || (e < a && a > 0)) return 0;
  uint32_t k= ts_subtree_child_count (t);
  if (k == 0) {
    if (s < a || (text != NULL && ts__blank (text, n, s, e))) return 0;
    return end;
  }
  uint32_t r= 0, off= start;
  for (uint32_t i= 0; i < k && off < c; i++) {
    Subtree ch= ts_subtree_children (t)[i];
    uint32_t v= ts_subtree__read_past (ch, off, a, c, b, text, n);
    if (v > r) r= v;
    off += ts_subtree_total_bytes (ch);
  }
  return r;
}

uint32_t
ts_tree_read_past (const TSTree* t, uint32_t a, uint32_t c, uint32_t b,
                   const char* text, uint32_t n) {
  // how far the lexer read (one past the last byte) for the tokens which
  // start from a and before c and whose lexer read the byte b or beyond
  // (b = c + 1: beyond the first character of the line at c); 0 when there
  // are none. With a text, the blank tokens (spaces, newlines, empty) are
  // left out.
  return ts_subtree__read_past (t->root, 0, a, c, b, text, n);
}
