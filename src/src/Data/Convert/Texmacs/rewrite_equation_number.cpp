
/******************************************************************************
* MODULE     : rewrite_equation_number.cpp
* DESCRIPTION: Conversion eqnumber <-> nonumber
* COPYRIGHT  : (C) 2013 François Poulain, Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tree.hpp"
#include "string.hpp"
#include "convert.hpp"

#define cmp compound
#define is_cmp is_compound

static tree
replace_subtree (tree t, tree from, tree to) {
  if (t == from) return to;
  if (is_atomic (t)) return t;
  tree r(L(t));
  for (int i=0; i<N(t); i++)
    r << replace_subtree (t[i], from, to);
  return r;
}

static bool
contains_subtree (tree t, tree st) {
  if (t == st) return true;
  if (is_atomic (t)) return false;
  for (int i=0; i<N(t); i++)
    if (contains_subtree (t[i], st))
      return true;
  return false;
}

static array<tree>
find_labels (tree t) {
  if (is_cmp (t, "label")) return A(concat (t));
  if (is_atomic (t)) return A(concat ());
  array<tree> r;
  for (int i=0; i<N(t); i++)
    r << find_labels (t[i]);
  return r;
}

static tree
add_eqnonumber (tree t, tree add) {
  if (is_cmp (t, "row")) {
    if (N(t) == 0) return tree (CELL, add);
    array<tree> labels= find_labels (t);
    if (N(labels)>0 && add == cmp ("eq-number")) {
      for (int i=0; i<N(labels); i++)
        t= replace_subtree (t, labels[i], "");
      add= concat (add);
      for (int i=0; i<N(labels); i++)
        add << labels[i];
    }
    t[N(t)-1]= add_eqnonumber (t[N(t)-1], add);
    return t;
  }
  else if (is_cmp (t, "cell", 1))
    return tree (CELL, add_eqnonumber (t[0], add));
  else
    return concat (t, add);
}

static bool
contains_compound (tree t, string name) {
  if (is_atomic (t)) return false;
  if (is_cmp (t, name)) return true;
  for (int i=0; i<N(t); i++)
    if (contains_compound (t[i], name)) return true;
  return false;
}

static tree
rewrite_in_tables (tree t, tree from, tree to) {
  if (is_cmp (t, "document") || is_cmp (t, "tformat") || is_cmp (t, "table")) {
    tree r(L(t));
    for (int i=0; i<N(t); i++)
      r << rewrite_in_tables (t[i], from, to);
    return r;
  }
  else if (is_cmp (t, "row")) {
    if (contains_subtree (t, from))
      return replace_subtree (t, from, "");
    // a row with its own tag (\tag, eq-lab) has no other number (#780)
    else if (contains_compound (t, "eq-lab") ||
             contains_compound (t, "eq-lab*"))
      return t;
    else
      return add_eqnonumber (t, to);
  }
  else
    return t;
}

static tree
remove_labels (tree t, tree& labels) {
  if (is_cmp (t, "label")) { labels << t; return ""; }
  if (is_atomic (t)) return t;
  tree r (t, N(t));
  for (int i=0; i<N(t); i++) r[i]= remove_labels (t[i], labels);
  return r;
}

static tree
remove_tags (tree t, tree& tags) {
  if (is_cmp (t, "eq-lab") || is_cmp (t, "eq-lab*")) { tags << t; return ""; }
  if (is_atomic (t)) return t;
  tree r (t, N(t));
  for (int i=0; i<N(t); i++) r[i]= remove_tags (t[i], tags);
  return r;
}

static tree
rewrite_multline (tree t, tree from, tree to) {
  // multline has one number, on its last row: \nonumber (or \notag) on
  // any row removes it (#869)
  if (is_cmp (t, "document") || is_cmp (t, "tformat")) {
    if (N(t) == 0) return t;
    tree r= copy (t);
    r[N(r)-1]= rewrite_multline (t[N(t)-1], from, to);
    return r;
  }
  if (!is_cmp (t, "table") || N(t) == 0) return t;
  bool numbered= !contains_subtree (t, from);
  tree r= replace_subtree (t, from, "");
  bool tagged= contains_compound (r, "eq-lab") ||
               contains_compound (r, "eq-lab*");
  if (tagged && to == cmp ("eq-number") && N(r) > 1) {
    // the tag of multline is on its last row (#780)
    tree tags (CONCAT);
    // (with the labels of the other rows, after the tag)
    for (int i=0; i<N(r)-1; i++) r[i]= remove_tags (r[i], tags);
    for (int i=0; i<N(r)-1; i++) r[i]= remove_labels (r[i], tags);
    tree last= r[N(r)-1];
    if (N(tags) > 0 && N(last) > 0 && is_cmp (last[N(last)-1], "cell", 1)) {
      tree c= last[N(last)-1][0];
      tree cc (CONCAT);
      if (is_concat (c)) cc << A(c);
      else cc << c;
      cc << A(tags);
      last[N(last)-1][0]= cc;
    }
  }
  if (!numbered || tagged) return r;
  if (to == cmp ("eq-number")) {
    // the labels of all the rows refer to the number of the last one
    tree labels (CONCAT);
    for (int i=0; i<N(r)-1; i++) r[i]= remove_labels (r[i], labels);
    tree last= add_eqnonumber (r[N(r)-1], to);
    if (N(labels) > 0 && N(last) > 0 && is_cmp (last[N(last)-1], "cell", 1)) {
      tree c= last[N(last)-1][0];
      tree cc (CONCAT);
      if (is_concat (c)) cc << A(c);
      else cc << c;
      cc << A(labels);
      last[N(last)-1][0]= cc;
    }
    r[N(r)-1]= last;
  }
  else r[N(r)-1]= add_eqnonumber (r[N(r)-1], to);
  return r;
}

tree
rewrite_equation_number (tree t, tree from, tree to) {
  // FIXME: extend to amsmath environments
  if (is_atomic (t))
    return t;
  else if ((is_cmp (t, "eqnarray*") ||
            is_cmp (t, "gather*") ||
            is_cmp (t, "multline*") ||
            is_cmp (t, "align*") ||
            is_cmp (t, "alignat*") ||
            is_cmp (t, "flalign*")) && !contains_subtree (t, from))
    return t;
  else if ((is_cmp (t, "eqnarray*") ||
            is_cmp (t, "gather*") ||
            is_cmp (t, "multline*") ||
            is_cmp (t, "align*") ||
            is_cmp (t, "alignat*") ||
            is_cmp (t, "flalign*")) && to == cmp ("eq-number"))
    // \nonumber (\notag) in an environment without numbers (#869)
    return replace_subtree (t, from, "");
  else if (is_cmp (t, "eqnarray*") || is_cmp (t, "eqnarray") ||
           is_cmp (t, "gather*") || is_cmp (t, "gather") ||
           is_cmp (t, "multline*") || is_cmp (t, "multline") ||
           is_cmp (t, "align*") || is_cmp (t, "align") ||
           is_cmp (t, "alignat*") || is_cmp (t, "alignat") ||
           is_cmp (t, "flalign*") || is_cmp (t, "flalign")) {
    tree r (t, 0);
    if (is_cmp (t, "eqnarray*")) r= cmp ("eqnarray");
    if (is_cmp (t, "gather*")) r= cmp ("gather");
    if (is_cmp (t, "multline*")) r= cmp ("multline");
    if (is_cmp (t, "align*")) r= cmp ("align");
    if (is_cmp (t, "alignat*")) r= cmp ("alignat");
    if (is_cmp (t, "flalign*")) r= cmp ("flalign");
    if (is_cmp (r, "multline")) {
      for (int i=0; i<N(t); i++)
        r << rewrite_multline (t[i], from, to);
      return r;
    }
    for (int i=0; i<N(t); i++)
      r << rewrite_in_tables (t[i], from, to);
    return r;
  }
  else {
    tree r(L(t));
    for (int i=0; i<N(t); i++)
      r << rewrite_equation_number (t[i], from, to);
    return r;
  }
}

tree
eqnumber_to_nonumber (tree t) {
  return rewrite_equation_number (t, cmp ("eq-number"), cmp ("no-number"));
}

tree
nonumber_to_eqnumber (tree t) {
  return rewrite_equation_number (t, cmp ("no-number"), cmp ("eq-number"));
}

#undef cmp
#undef is_cmp
