/******************************************************************************
* WinUI implementation of the TeXmacs widget protocol.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include <functional>
#include <memory>
#include "message.hpp"
#include "colors.hpp"

class winui_window_rep;
struct winui_widget_menu;
struct winui_accessory;

enum class winui_kind {
  window, document, canvas, row, column, tile, aligned, tabs, hsplit, vsplit,
  scroll, resize, extend, wrapper, refresh, glue, label, image, separator,
  button, input, choice, tree_view, toggle, ink, popup
};

// All coordinates are in TeXmacs units in the host's content area. (x,y)
// is the top left and y decreases towards the bottom.
struct winui_frame { SI x=0, y=0, w=0, h=0; };

class winui_widget_rep: public widget_rep {
public:
  winui_kind kind;
  array<widget> children;
  winui_window_rep* host= nullptr;
  winui_frame widget_bounds;
  bool visible= true, stretch_x= false, stretch_y= false;
  SI min_w=0, min_h=0, pref_w=0, pref_h=0;
  SI max_w=PLUS_INFINITY, max_h=PLUS_INFINITY;
  bool settings_layout= false, settings_tabs= false;
  void use_settings_layout ();
  void label_form_fields ();
  int columns=1, active=0, style=0;
  string name, text, field_label;
  tree background;
  color foreground=black;
  std::shared_ptr<winui_widget_menu> menu_info;
  std::function<void(winui_accessory&)> describe_native;

  explicit winui_widget_rep (winui_kind kind, array<widget> children= array<widget> ());
  void attach (winui_window_rep* owner);
  void set_children (array<widget> content);
  void changed ();
  virtual void measure (SI& width, SI& height);
  virtual void arrange (winui_frame bounds);
  virtual void paint (renderer ren, SI x1, SI y1, SI x2, SI y2);
  virtual void cancel_mouse_grab ();
  virtual void attached ();
  widget hit_test (SI x, SI y);
  void send (slot s, blackbox val) override;
  blackbox query (slot s, int type) override;
  widget read (slot s, blackbox index) override;
  void write (slot s, blackbox index, widget w) override;
  void notify (slot s, blackbox val) override;
};

inline winui_widget_rep* winui_rep (widget w) {
  return is_nil (w) ? nullptr : dynamic_cast<winui_widget_rep*> (w.rep);
}
