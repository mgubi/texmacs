/******************************************************************************
* TeXmacs editor and typeset box canvases in a WinUI window.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "WinUI/winui_widget.hpp"

class simple_widget_rep: public winui_widget_rep {
  SI x_min= 0, y_min= 0, x_max= 0, y_max= 0;
  SI left= 0, top= 0;
  bool has_extents= false, show_bars= true;
  void clamp_scroll ();
  void scroll_origin (SI x, SI y);
public:
  simple_widget_rep ();
  virtual bool is_editor_widget () { return false; }
  virtual bool is_embedded_widget () { return false; }
  virtual void handle_get_size_hint (SI& w, SI& h);
  virtual void handle_notify_resize (SI, SI) {}
  virtual void handle_keypress (string, time_t) {}
  virtual void handle_keyboard_focus (bool, time_t) {}
  virtual void handle_mouse (string, SI, SI, int, time_t, array<double> = array<double> ()) {}
  virtual void handle_set_zoom_factor (double) {}
  virtual void handle_clear (renderer, SI, SI, SI, SI) {}
  virtual void handle_repaint (renderer, SI, SI, SI, SI) {}

  void measure (SI& width, SI& height) override;
  void arrange (winui_frame bounds) override;
  void paint (renderer ren, SI x1, SI y1, SI x2, SI y2) override;
  void send (slot s, blackbox val) override;
  blackbox query (slot s, int type) override;
  widget read (slot s, blackbox index) override;
  void notify (slot s, blackbox val) override;
  void document_canvas_size (widget_rep* parent, SI& width, SI& height);
  winui_frame viewport () const;
  void to_document (SI& x, SI& y) const;
  void from_document (SI& x, SI& y) const;
  widget show_popup_menu (widget menu, SI x, SI y);
  void cancel_mouse_grab () override;
  void wheel (SI x, SI y, bool horizontal, int angle, SI distance, int mods, time_t time);
  void scrollbar (bool vertical, winui_accessory& control);
};
