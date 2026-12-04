
/******************************************************************************
* MODULE     : new_window.hpp
* DESCRIPTION: Window management
* COPYRIGHT  : (C) 1999-2012  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef NEW_WINDOW_H
#define NEW_WINDOW_H
#include "tree.hpp"
#include "url.hpp"

array<url> windows_list ();
array<url> buffer_to_windows (url name);
int  get_nr_windows ();
bool has_current_window ();
url  get_current_window ();
url  window_to_buffer (url win);
void window_focus (url win);
void switch_to_window (url win);

url  open_window (tree geom= "");
void clone_window ();
void kill_buffer (url name);
int  new_pane ();
void apply_place_zoom (int place);
bool buffer_insist (url name);

#endif // defined NEW_WINDOW_H
