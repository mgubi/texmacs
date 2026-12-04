
/******************************************************************************
* MODULE     : new_window.cpp
* DESCRIPTION: Global window management
* COPYRIGHT  : (C) 1999-2012  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_data.hpp"
#include "convert.hpp"
#include "file.hpp"
#include "web_files.hpp"
#include "tm_link.hpp"
#include "message.hpp"
#include "dictionary.hpp"
#include "new_document.hpp"
#include "hashmap.hpp"

/******************************************************************************
* Places
*******************************************************************************
* The core has no windows: a view is shown at a place, which is a number
* (tm_window.hpp). The places of the panes of the page are listed, for the
* commands which go through them; those of the views in dialogs are not
* (their numbers are negative). The list of the places and the zoom factor
* of each, which stays when another buffer is shown there, are kept in
* Scheme (kernel/texmacs/tm-registry.scm).
******************************************************************************/

static array<url>
as_urls (object l) {
  array<url> r;
  array<object> a= as_array_object (l);
  for (int i=0; i<N(a); i++) r << as_url (a[i]);
  return r;
}

int
new_place (bool embedded) {
  double zoom= retina_zoom * get_server () -> get_default_zoom_factor ();
  return as_int (call ("place-new", object (embedded), object (zoom)));
}

void
delete_place (int place) {
  call ("place-delete", object (place));
}

bool
is_place (int place) {
  return place != 0 && as_bool (call ("place?", object (place)));
}

url
place_url (int place) {
  if (place == 0) return url_none ();
  return url ("tmfs://place/" * as_string (place));
}

int
url_place (url u) {
  if (is_none (u)) return 0;
  string s= as_string (u);
  if (!starts (s, "tmfs://place/")) return 0;
  s= s (13, N(s));
  if (!is_int (s)) return 0;
  int place= as_int (s);
  return is_place (place)? place: 0;
}

tm_view
place_view (int place) {
  if (place == 0) return NULL;
  for (int i=0; i<N(bufs); i++)
    for (int j=0; j<N(bufs[i]->vws); j++)
      if (bufs[i]->vws[j]->place == place) return bufs[i]->vws[j];
  return NULL;
}

int
current_place () {
  tm_view vw= concrete_view (get_current_view_safe ());
  return vw == NULL? 0: vw->place;
}

double
get_place_zoom (int place) {
  return as_double (call ("place-zoom", object (place)));
}

void
set_place_zoom (int place, double zoom) {
  call ("place-set-zoom", object (place), object (zoom));
}

int
new_pane () {
  return new_place (false);
}

// the zoom of the window becomes that of the place (switch-to-buffer)
void
apply_place_zoom (int place) {
  if (place != 0)
    get_server () -> set_window_zoom_factor (get_place_zoom (place) / retina_zoom);
}

/******************************************************************************
* The places as Scheme knows them
******************************************************************************/

array<url>
windows_list () {
  return as_urls (call ("place-list"));
}

int
get_nr_windows () {
  return as_int (call ("places-number"));
}

bool
has_current_window () {
  return current_place () != 0;
}

url
get_current_window () {
  if (!has_current_window ()) return url ("");
  return place_url (current_place ());
}

array<url>
buffer_to_windows (url name) {
  array<url> r, vs= buffer_to_views (name);
  for (int i=0; i<N(vs); i++) {
    url win= view_to_window (vs[i]);
    if (!is_none (win)) r << win;
  }
  return r;
}

url
window_to_buffer (url win) {
  return view_to_buffer (window_to_view (win));
}

url
window_to_view (url win) {
  tm_view vw= place_view (url_place (win));
  if (vw == NULL) return url_none ();
  return abstract_view (vw);
}

void
window_focus (url win) {
  call ("place-focus", object (win));
}

void
switch_to_window (url new_w) {
  url old_w= get_current_window ();
  if (new_w == old_w) return;
  url old_u= window_to_view (old_w);
  url new_u= window_to_view (new_w);
  if (!is_none (old_u) && !is_none (new_u)) {
    tm_view old_vw = concrete_view (old_u);
    if (old_vw != NULL) old_vw->ed->suspend ();
  }
  if (!is_none (new_u)) {
    tm_view new_vw = concrete_view (new_u);
    if (new_vw != NULL) {
      new_vw->ed->resume ();
      send_keyboard_focus (new_vw->cv);
    }
  }
}

/******************************************************************************
* Other subroutines
******************************************************************************/

void
create_buffer (url name, tree doc) {
  if (!is_nil (concrete_buffer (name))) return;
  set_buffer_tree (name, doc);
}

bool
buffer_insist (url name) {
  return !is_nil (concrete_buffer_insist (name));
}

/******************************************************************************
* The rules, in Scheme (kernel/texmacs/tm-registry.scm)
******************************************************************************/

url
open_window (tree geom) {
  return as_url (call ("open-place-geometry", object (geom)));
}

void
clone_window () {
  call ("clone-place");
}

void
kill_buffer (url name) {
  call ("buffer-kill", object (name));
}
