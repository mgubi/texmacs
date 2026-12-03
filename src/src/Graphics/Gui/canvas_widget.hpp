
/******************************************************************************
* MODULE     : canvas_widget.hpp
* DESCRIPTION: a widget of a GUI which holds the contents of a drawing area
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef CANVAS_WIDGET_H
#define CANVAS_WIDGET_H
#include "canvas.hpp"
#include "message.hpp"

// A GUI makes the drawing area of a client (an editor, a box of a dialog)
// from its simple widget W: canvas_widget_rep<W> passes the handle_ calls
// of the GUI to the client, and answers the client with the messages which
// W understands, the ones the editor sent to itself when it was a widget.
// The widget keeps the client alive; each forgets the other when the
// widget goes.

template<class W>
class canvas_widget_rep: public W, public canvas_host_rep {
public:
  canvas_client_rep* client;

  canvas_widget_rep (canvas_client_rep* c): W (), client (c) {
    INC_COUNT (client);
    client->attach_canvas (this); }
  ~canvas_widget_rep () {
    client->attach_canvas (NULL);
    DEC_COUNT (client); }

  // what the GUI calls
  bool is_editor_widget () { return client->is_editor_widget (); }
  bool is_embedded_widget () { return client->is_embedded_widget (); }
  void handle_get_size_hint (SI& w, SI& h) {
    client->handle_get_size_hint (w, h); }
  void handle_notify_resize (SI w, SI h) {
    client->handle_notify_resize (w, h); }
  void handle_keypress (string key, time_t t) {
    client->handle_keypress (key, t); }
  void handle_keyboard_focus (bool has_focus, time_t t) {
    client->handle_keyboard_focus (has_focus, t); }
  void handle_mouse (string kind, SI x, SI y, int mods, time_t t,
                     array<double> data= array<double> ()) {
    client->handle_mouse (kind, x, y, mods, t, data); }
  void handle_set_zoom_factor (double zoom) {
    client->handle_set_zoom_factor (zoom); }
  void handle_clear (renderer ren, SI x1, SI y1, SI x2, SI y2) {
    client->handle_clear (ren, x1, y1, x2, y2); }
  void handle_repaint (renderer ren, SI x1, SI y1, SI x2, SI y2) {
    client->handle_repaint (ren, x1, y1, x2, y2); }

  // what the client asks
  canvas_client_rep* canvas_client () { return client; }
  bool canvas_attached () { return ::is_attached (widget (this)); }
  void canvas_invalidate (SI x1, SI y1, SI x2, SI y2) {
    send_invalidate (widget (this), x1, y1, x2, y2); }
  void canvas_invalidate_all () { send_invalidate_all (widget (this)); }
  bool canvas_invalid () { return query_invalid (widget (this)); }
  void canvas_focus () { send_keyboard_focus (widget (this)); }
  void canvas_grab (bool grab) { send_mouse_grab (widget (this), grab); }
  void canvas_pointer (string name, string mask) {
    send_mouse_pointer (widget (this), name, mask); }
  void canvas_cursor (SI x, SI y) { send_cursor (widget (this), x, y); }
  void canvas_size (SI& w, SI& h) {
    widget c= ::get_canvas (widget (this));
    if (is_nil (c)) w= h= 0; else ::get_size (c, w, h); }
  void canvas_position (SI& x, SI& y) {
    widget c= ::get_canvas (widget (this));
    if (is_nil (c)) x= y= 0; else ::get_position (c, x, y); }
  void canvas_scroll_position (SI& x, SI& y) {
    ::get_scroll_position (widget (this), x, y); }
  void window_size (SI& w, SI& h) {
    ::get_size (get_window (widget (this)), w, h); }
  void window_position (SI& x, SI& y) {
    ::get_position (get_window (widget (this)), x, y); }
};

// made by each GUI from its simple widget (Tau/tau_widget.cpp,
// Plugins/Vue/vue_widget.cpp)
widget canvas_widget (canvas_client_rep* client);

// the widget of a client, or nil when it has none
inline widget
canvas_widget_of (canvas_client_rep* client) {
  widget_rep* w= dynamic_cast<widget_rep*> (client->canvas);
  return w == NULL? widget (): widget (w);
}

#endif // defined CANVAS_WIDGET_H
