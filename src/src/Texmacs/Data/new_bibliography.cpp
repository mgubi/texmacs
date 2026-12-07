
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
// misc/tau/layers.txt; the editor asks through Edit/editor_host.hpp). What
// makes the bibliography is decided in Scheme (compile-bibliography,
// kernel/texmacs/tm-bibliography.scm); BibTeX is run in Plugins/Bibtex.

#include "new_bibliography.hpp"
#include "scheme.hpp"

tree
compile_bibliography (url doc, tree bib_t, string bib, string style,
                      string fname, string& error, bool& from_bib) {
  array<object> args;
  args << object (doc) << object (bib_t) << object (bib)
       << object (style) << object (fname);
  tree r= as_tree (call ("compile-bibliography", args));
  if (!is_tuple (r) || N(r) != 3 || !is_atomic (r[1]) || !is_atomic (r[2])) {
    error= "Could not compile bibliography";
    from_bib= false;
    return tree ();
  }
  from_bib= (r[1] == "true");
  error= r[2]->label;
  return r[0];
}
