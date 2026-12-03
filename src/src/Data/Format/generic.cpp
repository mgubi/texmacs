
/******************************************************************************
* MODULE     : generic.cpp
* DESCRIPTION: routines for generic formats (asked of the application)
* COPYRIGHT  : (C) 2000  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "data_format.hpp"
#include "file.hpp"
#include "services.hpp"

static url current_file_focus= url_none ();

bool
is_snippet (tree doc) {
  if (!is_document (doc)) return true;
  int i, n= N(doc);
  for (i=0; i<n; i++)
    if (is_compound (doc[i], "TeXmacs", 1))
      return false;
  return true;
}

url
get_file_focus () {
  return current_file_focus;
}

void
set_file_focus (url u) {
  current_file_focus= u;
}

string
suffix_to_format (string suffix) {
  return service_string (call_service ("format-from-suffix", suffix));
}

string
format_to_suffix (string fm) {
  return service_string (call_service ("format-default-suffix", fm));
}

string
get_format (string s, string suffix) {
  return service_string (call_service ("format-determine", s, suffix));
}

bool
format_exists (string format) {
  return service_true (call_service ("format?", format));
}

tree
generic_to_tree (string s, string fm) {
  return service_tree (call_service ("generic->texmacs", s, fm));
}

string
tree_to_generic (tree doc, string fm) {
  return service_string (call_service ("texmacs->generic", doc, fm));
}
