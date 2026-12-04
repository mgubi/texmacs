
/******************************************************************************
* MODULE     : tm_dialogue.cpp
* DESCRIPTION: Dialogues: asked to the page
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_frame.hpp"
#include "Scheme/glue.hpp"

/******************************************************************************
* Dialogues
*******************************************************************************
* The core shows no windows: the files are chosen in the page
* (texmacs/texmacs/tau-files.scm) and the questions of the interactive
* commands asked in a dialog of the page (kernel/gui/menu-serial.scm).
******************************************************************************/

void
tm_frame_rep::choose_file (object fun, string title, string type,
                           string prompt, url name) {
  array<object> args;
  args << fun << object (title) << object (type) << object (prompt)
       << object (name);
  call ("tau-choose-file", args);
}

void
tm_frame_rep::interactive (object fun, scheme_tree p) {
  ASSERT (is_tuple (p), "tuple expected");
  call ("tau-interactive", fun, tmscm_to_object (scheme_tree_to_tmscm (p)));
}
