
/******************************************************************************
* MODULE     : canvas.hpp
* DESCRIPTION: the contents of a drawing area, and what they ask of it
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef CANVAS_H
#define CANVAS_H
#include "renderer.hpp"
#include "array.hpp"

// The editor (layer L3, misc/tau/layers.txt) is no widget: it is the
// client of a drawing area, which a GUI makes for it (canvas_widget,
// Graphics/Gui/canvas_widget.hpp) and which is its host. The GUI calls the
// handle_ methods of the client, as it called those of the editor when it
// was a widget; the client asks the host what it asked its own widget
// (docs/tau-design.md, stage G; docs/editor-frontend-separation.md).

class canvas_host_rep;

class canvas_client_rep: public abstract_struct {
public:
  canvas_host_rep* canvas;   // the drawing area, never NULL (not counted)

  canvas_client_rep ();
  virtual ~canvas_client_rep ();
  inline virtual void* derived_this () { return (canvas_client_rep*) this; }
  void attach_canvas (canvas_host_rep* host);   // NULL: none any more

  virtual bool is_editor_widget ();
  virtual bool is_embedded_widget ();
  virtual void handle_get_size_hint (SI& w, SI& h);
  virtual void handle_notify_resize (SI w, SI h);
  virtual void handle_keypress (string key, time_t t);
  virtual void handle_keyboard_focus (bool has_focus, time_t t);
  virtual void handle_mouse (string kind, SI x, SI y, int mods, time_t t,
                             array<double> data= array<double> ());
  virtual void handle_set_zoom_factor (double zoom);
  virtual void handle_clear (renderer ren, SI x1, SI y1, SI x2, SI y2);
  virtual void handle_repaint (renderer ren, SI x1, SI y1, SI x2, SI y2);
};

// (deleted from the start of the most derived object, as a widget)
template<> void tm_delete<canvas_client_rep> (canvas_client_rep* ptr);

// what the client asks of its drawing area; the default (no area) does
// nothing
class canvas_host_rep {
public:
  inline virtual ~canvas_host_rep () {}
  virtual canvas_client_rep* canvas_client ();  // what it holds
  virtual bool canvas_attached ();              // shown in a window
  virtual void canvas_invalidate (SI x1, SI y1, SI x2, SI y2);
  virtual void canvas_invalidate_all ();
  virtual bool canvas_invalid ();               // regions to draw again
  virtual void canvas_focus ();                 // take the keyboard
  virtual void canvas_grab (bool grab);         // the mouse
  virtual void canvas_pointer (string name, string mask= "");
  virtual void canvas_cursor (SI x, SI y);      // for the input methods
  virtual void canvas_size (SI& w, SI& h);
  virtual void canvas_position (SI& x, SI& y);
  virtual void canvas_scroll_position (SI& x, SI& y);
  virtual void window_size (SI& w, SI& h);      // of its window
  virtual void window_position (SI& x, SI& y);
};

#endif // defined CANVAS_H
