
/******************************************************************************
* MODULE     : editor_buffer.hpp
* DESCRIPTION: the buffer as the editor sees it
* COPYRIGHT  : (C) 1999-2012  Joris van der Hoeven, 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// The part of a buffer which the editor reads (docs/tau-design.md, "The
// layers"): its file, its data, its project, its place in the_et and the
// editors of its views. The buffer of the application (tm_buffer_rep,
// Texmacs/tm_buffer.hpp) derives from it and adds its views, its links and
// its notifier; the application creates and deletes the buffers, which
// outlive the editors which show them.

#ifndef EDITOR_BUFFER_H
#define EDITOR_BUFFER_H
#include "tree.hpp"
#include "url.hpp"
#include "tm_timer.hpp"
#include "new_data.hpp"

/******************************************************************************
* The buffer class
******************************************************************************/

class new_buffer;
class new_buffer_rep: public concrete_struct {
public:
  url name;               // full name
  url master;             // base name for linking and navigation
  string fm;              // buffer format
  string title;           // buffer title (for menus)
  bool read_only;         // buffer is read only?
  int last_save;          // last time that the buffer was saved
  time_t last_visit;      // time that the buffer was visited last

  inline new_buffer_rep (url name2):
    name (name2), master (name2),
    fm ("texmacs"), title (as_string (tail (name))),
    read_only (false),
    last_save (- (int) (((unsigned int) (-1)) >> 1)),
    last_visit (texmacs_time ()) {}
};

class new_buffer;
class new_buffer {
CONCRETE(new_buffer);
  inline new_buffer (url name): rep (tm_new<new_buffer_rep> (name)) {}
};
//CONCRETE_CODE(new_buffer);

inline new_buffer::new_buffer (const new_buffer& x):
  rep(x.rep) { INC_COUNT (this->rep); }
inline new_buffer::~new_buffer () { DEC_COUNT (this->rep); }
inline new_buffer_rep* new_buffer::operator -> () {
  return rep; }
inline new_buffer& new_buffer::operator = (new_buffer x) {
  INC_COUNT (x.rep); DEC_COUNT (this->rep);
  this->rep=x.rep; return *this; }

/******************************************************************************
* The part of a buffer which the editor reads
******************************************************************************/

extern tree the_et;   // the trees of all the buffers (rp is a path in it)

class editor_rep;
class editor_buffer_rep {
public:
  new_buffer buf;             // file related information
  new_data data;              // data associated to the document
  editor_buffer_rep* prj;     // buffer which corresponds to the project
  path rp;                    // path to the document's root in the_et

  inline editor_buffer_rep (url name, path rp2):
    buf (name), data (), prj (NULL), rp (rp2) {}
  inline virtual ~editor_buffer_rep () {}

  // the editors of the views of the buffer
  virtual array<editor_rep*> editors () = 0;
};

typedef editor_buffer_rep* editor_buffer;
inline bool is_nil (editor_buffer buf) { return buf == NULL; }

#endif // defined EDITOR_BUFFER_H
