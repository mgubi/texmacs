
/******************************************************************************
* MODULE     : canvas.cpp
* DESCRIPTION: the contents of a drawing area, and what they ask of it
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "canvas.hpp"

/******************************************************************************
* No drawing area: what a client has before it is shown, and after
******************************************************************************/

canvas_client_rep* canvas_host_rep::canvas_client () { return NULL; }
bool canvas_host_rep::canvas_attached () { return false; }
void canvas_host_rep::canvas_invalidate (SI x1, SI y1, SI x2, SI y2) {
  (void) x1; (void) y1; (void) x2; (void) y2; }
void canvas_host_rep::canvas_invalidate_all () {}
bool canvas_host_rep::canvas_invalid () { return false; }
void canvas_host_rep::canvas_focus () {}
void canvas_host_rep::canvas_grab (bool grab) { (void) grab; }
void canvas_host_rep::canvas_pointer (string name, string mask) {
  (void) name; (void) mask; }
void canvas_host_rep::canvas_cursor (SI x, SI y) { (void) x; (void) y; }
void canvas_host_rep::canvas_size (SI& w, SI& h) { w= h= 0; }
void canvas_host_rep::canvas_position (SI& x, SI& y) { x= y= 0; }
void canvas_host_rep::canvas_scroll_position (SI& x, SI& y) { x= y= 0; }
void canvas_host_rep::window_size (SI& w, SI& h) { w= h= 0; }
void canvas_host_rep::window_position (SI& x, SI& y) { x= y= 0; }

static canvas_host_rep no_canvas;

/******************************************************************************
* The client
******************************************************************************/

canvas_client_rep::canvas_client_rep (): canvas (&no_canvas) {}
canvas_client_rep::~canvas_client_rep () {}

#ifdef NO_FAST_ALLOC
template<> void
tm_delete<canvas_client_rep> (canvas_client_rep* ptr) {
  if (ptr == NULL) return;
  delete ptr;
}
#else
template<> void
tm_delete<canvas_client_rep> (canvas_client_rep* ptr) {
  if (ptr == NULL) return;
  void *mem= ptr->derived_this ();
  ptr -> ~canvas_client_rep ();
  fast_delete (mem);
}
#endif

void
canvas_client_rep::attach_canvas (canvas_host_rep* host) {
  canvas= (host == NULL? &no_canvas: host);
}

bool canvas_client_rep::is_editor_widget () { return false; }
bool canvas_client_rep::is_embedded_widget () { return false; }
void canvas_client_rep::handle_get_size_hint (SI& w, SI& h) {
  (void) w; (void) h; }
void canvas_client_rep::handle_notify_resize (SI w, SI h) {
  (void) w; (void) h; }
void canvas_client_rep::handle_keypress (string key, time_t t) {
  (void) key; (void) t; }
void canvas_client_rep::handle_keyboard_focus (bool has_focus, time_t t) {
  (void) has_focus; (void) t; }
void canvas_client_rep::handle_mouse (string kind, SI x, SI y, int mods,
                                      time_t t, array<double> data) {
  (void) kind; (void) x; (void) y; (void) mods; (void) t; (void) data; }
void canvas_client_rep::handle_set_zoom_factor (double zoom) { (void) zoom; }
void canvas_client_rep::handle_clear (renderer ren,
                                      SI x1, SI y1, SI x2, SI y2) {
  (void) ren; (void) x1; (void) y1; (void) x2; (void) y2; }
void canvas_client_rep::handle_repaint (renderer ren,
                                        SI x1, SI y1, SI x2, SI y2) {
  (void) ren; (void) x1; (void) y1; (void) x2; (void) y2; }
