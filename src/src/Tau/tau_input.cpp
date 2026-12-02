
/******************************************************************************
* MODULE     : tau_input.cpp
* DESCRIPTION: The input of the page, for the views of the core of Tau
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The page (or the shell on the desktop) gives the core the places of its
* views, the keys, the pointer and the wheel, what is pasted and dropped.
* These are passed to the editors at once, and each ends with a turn
* (tau_loop.cpp). The other messages go to Scheme (tau_call.cpp).
******************************************************************************/

#include "Tau/tau_core.hpp"
#include "editor.hpp"
#include "analyze.hpp"
#include "converter.hpp"

hashmap<int,tree> payloads;     // what was dropped on a view, by ticket

extern "C" {

EMSCRIPTEN_KEEPALIVE
void
tau_place (int view, int w, int h, double density, int counter) {
  simple_widget_rep* v= simple_widget_rep::find (view);
  if (v == NULL) return;
  // (what is not an editor has no window which shows it: the page does)
  if (!v->is_editor_widget ()) v->shown= true;
  v->set_place (w, h, density, counter);
  tau_turn ();
}

// A view which takes the keyboard and the pointer: an editor which is not
// shown (its place shows another buffer) has none. What was said to it
// before the other side learnt it is dropped.
static simple_widget_rep*
input_view (int view) {
  simple_widget_rep* v= simple_widget_rep::find (view);
  if (v != NULL && v->is_editor_widget () && !v->shown) return NULL;
  return v;
}

// The keys go to the current editor (the handlers of Scheme act on it), so
// an editor which is given keys is made the current one first, when the
// keyboard was last given to another view: a focus which came late for a
// view which was no longer shown made that one current, and what was
// typed went to a document which was not on the screen
static int keyboard_view= 0; // the view which the keyboard was given to

static void
take_keyboard (simple_widget_rep* v) {
  if (v == NULL || !v->is_editor_widget () || v->id == keyboard_view) return;
  keyboard_view= v->id;
  v->has_focus= true;
  v->handle_keyboard_focus (true, texmacs_time ());
}

// The time of an event of the pointer: when it happened in the page (age
// milliseconds ago), not when the core comes to it, which may be much
// later when it was busy; two clicks which waited together were a double
// click otherwise. The times never go back.
static time_t
pointer_time (int age) {
  static time_t last= 0;
  time_t t= texmacs_time () - max (0, min (age, 60000));
  if (t < last) t= last;
  last= t;
  return t;
}

EMSCRIPTEN_KEEPALIVE
void
tau_scroll_by (int view, int dx, int dy, int x, int y) {
  // (x, y): where the pointer is, in pixels of the canvas
  simple_widget_rep* v= input_view (view);
  if (v == NULL) return;
  // The editor which has the keyboard gets the wheel when it captures it
  // (the graphics, the page of the design of the fonts), as in the other
  // ports: a "wheel" event with the displacement in points, y up, instead
  // of the view being scrolled
  if (v->has_focus && v->is_editor_widget () && v->density > 0 &&
      as_bool (call ("wheel-capture?"))) {
    array<double> data;
    data << (-dx / v->density) << (-dy / v->density);
    double t0= edit_profile.on ? tau_host_now () : 0;
    SI px= x, py= y;
    v->to_document (px, py);
    v->handle_mouse ("wheel", px, py, 0, pointer_time (0), data);
    if (edit_profile.on)
      cout << "tau-profile wheel for the editor: "
           << (int) (tau_host_now () - t0) << " ms\n";
  }
  else v->scroll_by (dx, dy);
  tau_turn ();
}

// A scroll bar was dragged to (x, y), in pixels of the document from its
// top left corner: where the view goes, whatever it did meanwhile (a step
// of the wheel which was on its way), and never a wheel for the editor
EMSCRIPTEN_KEEPALIVE
void
tau_bar (int view, int x, int y) {
  simple_widget_rep* v= input_view (view);
  if (v == NULL) return;
  int ew, eh, sx, sy;
  v->extents_in_pixels (ew, eh, sx, sy);
  if (x != sx || y != sy) v->scroll_by (x - sx, y - sy);
  tau_turn ();
}

EMSCRIPTEN_KEEPALIVE
void
tau_focus (int view, int has_focus) {
  simple_widget_rep* v= simple_widget_rep::find (view);
  if (v == NULL) return;
  if (has_focus) keyboard_view= view;
  v->has_focus= (has_focus != 0);
  v->handle_keyboard_focus (has_focus != 0, texmacs_time ());
  tau_turn ();
}

EMSCRIPTEN_KEEPALIVE
void
tau_key (int view, const char* key) {
  // a key in the notation of TeXmacs ("a", "C-x", "S-left"), in UTF-8
  simple_widget_rep* v= input_view (view);
  if (v == NULL) return;
  take_keyboard (v);
  v->handle_keypress (utf8_to_cork (string (key)), texmacs_time ());
  tau_turn ();
}

// The text which the keyboard made (typed, composed with dead keys or by an
// input method), in UTF-8: one key for each character, by the names which
// TeXmacs has for them (as the other ports: cork_key of the Vue port)
EMSCRIPTEN_KEEPALIVE
void
tau_text (int view, const char* text) {
  simple_widget_rep* v= input_view (view);
  if (v == NULL) return;
  take_keyboard (v);
  string r= utf8_to_cork (string (text));
  int pos= 0;
  while (pos < N(r)) {
    int start= pos;
    tm_char_forwards (r, pos);
    if (pos <= start) pos= start + 1;
    string k= r (start, pos);
    int n= N(k);
    if (n >= 3 && k[0] == '<' && k[1] != '#' && k[n-1] == '>') k= k (1, n-1);
    if (k == "less") k= "<";
    else if (k == "gtr") k= ">";
    else if (k == " ") k= "space";
    else if (k == "\n" || k == "\r") k= "return";
    else if (k == "\t") k= "tab";
    if (!simple_widget_rep::all_widgets->contains ((pointer) v)) break;
    v->handle_keypress (k, texmacs_time ());
  }
  tau_turn ();
}

// What the user pastes in a view, from the clipboard of the browser
EMSCRIPTEN_KEEPALIVE
void
tau_paste (int view, const char* text, const char* html) {
  simple_widget_rep* v= input_view (view);
  if (v == NULL) return;
  take_keyboard (v);
  tau_paste_text (string (text), string (html));
  // (the view which pastes has the keyboard: it is the current one)
  eval ("(kbd-paste)");
  tau_turn ();
}

EMSCRIPTEN_KEEPALIVE
void
tau_mouse (int view, const char* kind, int x, int y, int mods, int age) {
  // kind as in TeXmacs ("press-left", "move", "release-left"...); the
  // position in pixels of the canvas, from its top left corner; age: how
  // long ago it happened, in milliseconds
  simple_widget_rep* v= input_view (view);
  if (v == NULL) return;
  SI dx= x, dy= y;
  v->to_document (dx, dy);
  v->handle_mouse (string (kind), dx, dy, mods, pointer_time (age));
  tau_turn ();
}

// Images which were dropped on a view (their paths in the file system,
// one per line), at a point of its canvas: the editor inserts them there,
// as it does with what is dropped on a window of TeXmacs
EMSCRIPTEN_KEEPALIVE
void
tau_drop (int view, int x, int y, const char* paths) {
  static int serial= 0;
  simple_widget_rep* v= input_view (view);
  if (v == NULL) return;
  // (the images of the files, as Scheme makes them: tau-turn.scm)
  object doc= call ("tau-drop-tree", object (string (paths)));
  if (!is_tree (doc)) return;
  int ticket= ++serial;
  payloads (ticket)= as_tree (doc);
  SI dx= x, dy= y;
  v->to_document (dx, dy);
  v->handle_mouse ("drop", dx, dy, ticket, pointer_time (0));
  // (when the editor did not take it)
  payloads->reset (ticket);
  tau_turn ();
}

} // extern "C"
