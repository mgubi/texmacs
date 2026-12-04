
/******************************************************************************
* MODULE     : new_bibliography.hpp
* DESCRIPTION: the bibliographies which the editor asks of the application
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef NEW_BIBLIOGRAPHY_H
#define NEW_BIBLIOGRAPHY_H
#include "tree.hpp"
#include "url.hpp"

// The entries of the bibliography bib of the document doc, cited in bib_t,
// in the style style, from the file fname (.bib or .bbl, or the database).
// error says what went wrong, if something did; from_bib whether the
// entries came from a .bib file (the editor then sees whether they need
// natbib).
tree compile_bibliography (url doc, tree bib_t, string bib, string style,
                           string fname, string& error, bool& from_bib);

#endif // defined NEW_BIBLIOGRAPHY_H
