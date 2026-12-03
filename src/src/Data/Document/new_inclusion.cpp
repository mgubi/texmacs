
/******************************************************************************
* MODULE     : new_inclusion.cpp
* DESCRIPTION: the documents which a document includes
* COPYRIGHT  : (C) 1999-2011  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// (from Texmacs/Data/new_buffer.cpp: the typesetter reads them, env.hpp)

#include "env.hpp"
#include "file.hpp"
#include "data_format.hpp"
#include "iterator.hpp"
#include <time.h>

/******************************************************************************
* Reading an included file
******************************************************************************/

// Without the application, a file of TeXmacs is read; the application
// gives its importer, which reads all the formats (new_buffer.cpp)
static tree
import_texmacs_inclusion (url name) {
  url r= resolve (name, "fr");
  string s;
  if (is_none (r) || load_string (r, s, false)) return tree (_ERROR, "file");
  tree doc= texmacs_document_to_tree (s);
  if (is_func (doc, _ERROR)) return doc;
  return extract_document (doc);
}

static tree (*inclusion_importer) (url name)= import_texmacs_inclusion;

void
set_inclusion_import (tree (*f) (url name)) {
  inclusion_importer= f;
}

static tree
inclusion_import (url name) {
  return inclusion_importer (name);
}

/******************************************************************************
* Loading inclusions
******************************************************************************/

static hashmap<string,tree> document_inclusions ("");
static hashmap<string,int> inclusions_busy (0);
// (changed with the cache: the typesetter looks the inclusions up again
// then, see same_lookups in Typeset/Bridge/bridge.cpp)
static unsigned long long inclusions_version= 1;
// when and how the file of an entry was read (time of the file, its identity,
// and the time of the reading), so that a file which was not touched since
// need not be read and parsed again (refresh_inclusions)
static hashmap<string,tree> inclusion_stats ("");

static tree
stat_tuple (url name) {
  int rd= (int) time (NULL);
  return tuple (as_string (last_modified (name, false)),
                file_identity (name), as_string (rd));
}

unsigned long long
inclusions_stamp () {
  return inclusions_version;
}

void
reset_inclusions () {
  document_inclusions = hashmap<string,tree> ("");
  inclusion_stats = hashmap<string,tree> ("");
  inclusions_version++;
}

void
reset_inclusion (url name) {
  string name_s= as_string (name);
  document_inclusions -> reset (name_s);
  inclusion_stats -> reset (name_s);
  inclusions_version++;
}

// The inclusions are read again (Tools > Update > Inclusions, Update All):
// the entries whose file has the same contents keep their tree (the
// typesetter compares the included documents by pointer, see same_lookups
// in Typeset/Bridge/bridge.cpp: the layout of an include is kept when its
// file did not change), the others get the new tree, and a file which
// cannot be read any more is dropped. Tells whether something changed.
bool
refresh_inclusions () {
  bool changed= false;
  array<string> names;
  iterator<string> it= iterate (document_inclusions);
  while (it->busy ()) names << it->next ();
  for (int i=0; i<N(names); i++) {
    string name_s= names[i];
    tree old_doc= document_inclusions [name_s];
    // (a file whose time, size, change time and inode are those of the reading, which is more
    // than two seconds later than the time of the file, is the same)
    url file= url_system (name_s);
    if (inclusion_stats->contains (name_s)) {
      tree st= inclusion_stats [name_s];
      int mt= last_modified (file, false);
      string id= file_identity (file);
      if (as_int (st[0]) == mt && N(id) > 0 && as_string (st[1]) == id &&
          as_int (st[2]) > mt + 2 && mt > 0)
        continue;
    }
    tree doc= inclusion_import (url_system (name_s));
    if (is_func (doc, _ERROR)) {
      document_inclusions -> reset (name_s);
      inclusion_stats -> reset (name_s);
      changed= true;
    }
    else {
      inclusion_stats (name_s)= stat_tuple (file);
      if (doc != old_doc) {
        document_inclusions (name_s)= doc;
        changed= true;
      }
    }
  }
  if (changed) inclusions_version++;
  return changed;
}

tree
load_inclusion (url name) {
  // url name= relative (base_file_name, file_name);
  string name_s= as_string (name);
  if (document_inclusions->contains (name_s))
    return document_inclusions [name_s];
  tree doc= inclusion_import (name);
  if (!is_func (doc, _ERROR)) {
    document_inclusions (name_s)= doc;
    inclusion_stats (name_s)= stat_tuple (name);
    inclusions_version++;
  }
  return doc;
}

tree
inclusion_value (string name_s) {
  if (document_inclusions->contains (name_s))
    return document_inclusions [name_s];
  return load_inclusion (url_system (name_s));
}

static array<tree> given_inclusions;

void
given_inclusion_add (tree t) {
  given_inclusions << t;
}

int
given_inclusions_count () {
  return N(given_inclusions);
}

void
given_inclusions_clear (int n) {
  if (n >= 0 && n < N(given_inclusions)) given_inclusions->resize (n);
}

bool
is_given_inclusion (tree t) {
  if (!is_func (t, VAR_INCLUDE, 2)) return false;
  for (int i=0; i<N(given_inclusions); i++)
    if (given_inclusions[i].operator-> () == t.operator-> ()) return true;
  return false;
}

bool
inclusion_busy (url name) {
  // Is the inclusion of name currently being processed (cycle detection)?
  return inclusions_busy [as_string (name)] > 0;
}

void
inclusion_enter (url name) {
  inclusions_busy (as_string (name)) ++;
}

void
inclusion_leave (url name) {
  string name_s= as_string (name);
  if (inclusions_busy [name_s] <= 1) inclusions_busy->reset (name_s);
  else inclusions_busy (name_s) --;
}
