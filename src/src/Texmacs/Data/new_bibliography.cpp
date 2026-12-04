
/******************************************************************************
* MODULE     : new_bibliography.cpp
* DESCRIPTION: the bibliographies which the editor asks of the application
* COPYRIGHT  : (C) 1999-2012  Joris van der Hoeven, 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// (moved from Edit/Process/edit_process.cpp: BibTeX, the styles of
// TeXmacs and of CSL, and the database are the application's, layer L4 of
// misc/tau/layers.txt; the editor asks through Edit/editor_host.hpp)

#include "new_bibliography.hpp"
#include "Bibtex/bibtex.hpp"
#include "Bibtex/bibtex_functions.hpp"
#include "analyze.hpp"
#include "file.hpp"
#include "convert.hpp"
#include "scheme.hpp"

static void
copy_bst_file (url base, string style) {
  string bst= style * ".bst";
  url u1= url ("$TEXMACS_HOME_PATH/system/bib", bst);
  url u2= relative (base, bst);
  if (exists (u2) &&
      (!exists (u1) || last_modified (u2, false) > last_modified (u1, false)))
    copy (u2, u1);
}

static url
find_bib_file (url base, string fname,
               string suffix= ".bib", bool rooted= false) {
  if (!ends (fname, suffix)) fname= fname * suffix;
  url bibf (fname);
  if (exists (bibf) && (!rooted || is_rooted (bibf)))
    return bibf;
  if (exists (relative (base, bibf)))
    return relative (base, bibf);
  if (exists (expand (relative (base, url_ancestor () * bibf))))
    return resolve (expand (relative (base, url_ancestor () * bibf)));
  return url_none ();
}

static bool
supports_db () {
  return get_preference ("database tool") == "on";
}

static tree
arrange_bib (tree t) {
  if (is_atomic (t))
    return replace (t->label, "--", "\25");
  else if (is_func (t, DOCUMENT, 0))
    return tree (DOCUMENT, "");
  else {
    int i, n= N(t);
    tree r (t, n);
    for (i=0; i<n; i++)
      r[i]= arrange_bib (t[i]);
    return r;
  }
}

tree
compile_bibliography (url doc, tree bib_t, string bib, string style,
                      string fname, string& error, bool& from_bib) {
  error= "";
  from_bib= false;
  tree t;
  copy_bst_file (doc, style);
  url bib_file= find_bib_file (doc, fname);
  //cout << fname << " -> " << concretize (bib_file) << "\n";
  url xbib_file= "$TEXMACS_PATH/misc/bib/texmacs.bib";
  if (is_none (bib_file)) {
    url bbl_file= find_bib_file (doc, fname, ".bbl");
    if (is_none (bbl_file)) {
      if (supports_db ()) {
        t= as_tree (call (string ("bib-compile"),
                          bib, style, bib_t, xbib_file));
        call (string ("bib-attach"), bib, bib_t, xbib_file);
      }
      else {
        for (int i=0; i<N(bib_t); i++)
          if (!is_atomic (bib_t[i]) || !starts (bib_t[i]->label, "TeXmacs:")) {
            std_error << "Could not load BibTeX file " << fname << LF;
            error= "Could not find bibliography file";
            return tree ();
          }
        t= as_tree (call (string ("bib-compile"),
                          bib, style, bib_t, xbib_file));        
      }
    }
    else t= bibtex_load_bbl (bib, bbl_file);
    t= arrange_bib (t);
  }
  else {
    bool star= false;
    bool csl= starts (style, "csl-");
    if (!bibtex_present () || starts (style, "tm-") || csl)
      if (is_document (bib_t)) {
        tree new_t (DOCUMENT);
        for (int i=0; i<N(bib_t); i++)
          if (bib_t[i] != "*") new_t << bib_t[i];
          else {
            string sbib;
            if (load_string (bib_file, sbib, false))
              std_error << "Could not load BibTeX file " << fname;
            tree pt= parse_bib (sbib);
            if (is_document (pt))
              for (int j=0; j<N(pt); j++)
                if (is_compound (pt[j], "bib-entry") && N(pt[j]) >= 2)
                  new_t << pt[j][1];
          }
        bib_t= new_t;
      }
    for (int i=0; i<N(bib_t); i++)
      if (bib_t[i] == "*") star= true;
    if (!bibtex_present () && !starts (style, "tm-") && !csl) {
      if (style == "abbrv") style= "tm-abbrv";
      else if (style == "abstract") style= "tm-abstract";
      else if (style == "acm") style= "tm-acm";
      else if (style == "alpha") style= "tm-alpha";
      else if (style == "elsart-num") style= "tm-elsart-num";
      else if (style == "ieeetr") style= "tm-ieeetr";
      else if (style == "siam") style= "tm-siam";
      else if (style == "unsrt") style= "tm-unsrt";
      else style= "tm-plain";
    }
    if (supports_db () && !is_rooted (bib_file))
      bib_file= find_bib_file (doc, fname, ".bib", true);
    if (supports_db ()) {
      //(void) call (string ("bib-import-bibtex"), bib_file);
      array<object> args;
      args << object (bib) << object (style)
           << object (bib_t) << object (bib_file);
      if (!star) args << object (xbib_file);
      t= as_tree (call (string ("bib-compile"), args));
    }
    else if (starts (style, "tm-")) {
      string sbib;
      if (load_string (bib_file, sbib, false))
        std_error << "Could not load BibTeX file " << fname;
      string xsbib;
      if (!load_string (xbib_file, xsbib, false))
        sbib << "\n" << xsbib;
      tree te= bib_entries (parse_bib (sbib), bib_t);
      object ot= tree_to_stree (te);
      eval ("(use-modules (bibtex " * style (3, N(style)) * "))");
      t= stree_to_tree (call (string ("bib-process"),
                              bib, style (3, N(style)), ot));
    }
    else if (csl) {
      // a style of the Citation Style Language, see progs/csl
      string sbib;
      if (load_string (bib_file, sbib, false))
        std_error << "Could not load BibTeX file " << fname;
      string xsbib;
      if (!load_string (xbib_file, xsbib, false))
        sbib << "\n" << xsbib;
      tree te= bib_entries (parse_bib (sbib), bib_t);
      eval ("(use-modules (csl csl-bib))");
      object ot= tree_to_stree (te);
      object ok= tree_to_stree (bib_t);
      array<object> args;
      args << object (bib) << object (style) << ot << ok;
      t= stree_to_tree (call (string ("csl-bib-process"), args));
    }
    else t= bibtex_run (bib, style, bib_file, bib_t);
    t= arrange_bib (t);
    if (supports_db ())
      (void) call (string ("bib-attach"), bib, bib_t, bib_file, xbib_file);
    from_bib= true;
  }
  return t;
}
