/******************************************************************************
* Native WinUI canvas for editable documents and typeset artwork.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_window.hpp"
#include "winui_simple_widget.hpp"
#include "winui_menu_model.hpp"
#include "winui_accessory_model.hpp"
#include "scheme.hpp"
#include "gui.hpp"
#include "wheel_steps.hpp"
#include <algorithm>
#include <cmath>

using pair_si= pair<SI,SI>;
using rect_si= quartet<SI,SI,SI,SI>;

simple_widget_rep::simple_widget_rep (): winui_widget_rep (winui_kind::canvas) {
  name= "canvas";
}

void
simple_widget_rep::handle_get_size_hint (SI& w, SI& h) { gui_root_extents (w,h); }

void
simple_widget_rep::measure (SI& w, SI& h) { handle_get_size_hint (w,h); }

void
simple_widget_rep::document_canvas_size (widget_rep* parent, SI& width, SI& height) {
  // A detached view and the headless stand-in may not yet have a canvas.
  widget canvas= parent? get_canvas (widget (parent)): widget ();
  width= height= 0;
  if (!is_nil (canvas)) get_size (canvas, width, height);
  else if (host) host->get_size (width, height);
}

winui_frame
simple_widget_rep::viewport () const {
  if (!has_extents || !show_bars) return widget_bounds;
  winui_frame v= {widget_bounds.x + PIXEL, widget_bounds.y - PIXEL,
    max (0, widget_bounds.w - 2*PIXEL), max (0, widget_bounds.h - 2*PIXEL)};
  SI ew= x_max-x_min, eh= y_max-y_min;
  if (ew > v.w || eh > v.h) {
    if (eh > v.h-18*PIXEL) v.w= max (0, v.w-18*PIXEL);
    if (ew > widget_bounds.w-20*PIXEL) v.h= max (0, v.h-18*PIXEL);
  }
  return v;
}

void
simple_widget_rep::clamp_scroll () {
  if (!has_extents) { left= top= 0; return; }
  auto v= viewport ();
  left= max (x_min, min (left, x_max-v.w));
  top= min (y_max, max (top, y_min+v.h));
}

void
simple_widget_rep::scroll_origin (SI x, SI y) {
  SI old_x= left, old_y= top;
  left= x; top= y;
  clamp_scroll ();
  if (host && (left != old_x || top != old_y)) {
    host->position_ime ();
    host->invalidate (widget_bounds.x, widget_bounds.y-widget_bounds.h, widget_bounds.x+widget_bounds.w, widget_bounds.y);
  }
}

void
simple_widget_rep::to_document (SI& x, SI& y) const {
  auto v= viewport ();
  x += left-v.x; y += top-v.y;
}

void
simple_widget_rep::from_document (SI& x, SI& y) const {
  auto v= viewport ();
  x += v.x-left; y += v.y-top;
}

void
simple_widget_rep::arrange (winui_frame bounds) {
  bool resized= bounds.w != widget_bounds.w || bounds.h != widget_bounds.h;
  widget_bounds= bounds;
  clamp_scroll ();
  if (resized) {
    if (host && is_editor_widget ()) host->canvas_resized= true;
    handle_notify_resize (bounds.w, bounds.h);
  }
}

void
simple_widget_rep::paint (renderer ren, SI x1, SI y1, SI x2, SI y2) {
  auto v= viewport ();
  SI cx1, cy1, cx2, cy2;
  ren->get_clipping (cx1, cy1, cx2, cy2);
  x1= max (x1, max (cx1,v.x)); y1= max (y1, max (cy1,v.y-v.h));
  x2= min (x2, min (cx2,v.x+v.w)); y2= min (y2, min (cy2,v.y));
  if (x1 >= x2 || y1 >= y2) return;
  SI ox= ren->ox, oy= ren->oy;
  ren->clip (x1, y1, x2, y2);
  ren->move_origin (v.x-left, v.y-top);
  to_document (x1, y1);
  to_document (x2, y2);
  try { handle_repaint (ren, x1,y1,x2,y2); }
  catch (...) { ren->set_origin (ox,oy); ren->unclip (); throw; }
  ren->set_origin (ox,oy);
  ren->unclip ();
}

void
simple_widget_rep::send (slot s, blackbox val) {
  switch (s) {
  case SLOT_EXTENTS: {
    auto p= open_box<rect_si> (val);
    if (has_extents && x_min==p.x1 && y_min==p.x2 && x_max==p.x3 && y_max==p.x4) return;
    x_min= p.x1; y_min= p.x2; x_max= p.x3; y_max= p.x4;
    if (!has_extents) { left= x_min; top= y_max; }
    has_extents= true; clamp_scroll ();
    if (host) host->invalidate (widget_bounds.x,widget_bounds.y-widget_bounds.h,widget_bounds.x+widget_bounds.w,widget_bounds.y);
    return;
  }
  case SLOT_SCROLL_POSITION: {
    auto p= open_box<pair_si> (val);
    auto v= viewport ();
    scroll_origin (p.x1-v.w/2, p.x2+v.h/2); return;
  }
  case SLOT_SCROLLBARS_VISIBILITY: {
    bool visible_bars= open_box<int> (val) != 0;
    if (visible_bars != show_bars) { show_bars= visible_bars; clamp_scroll (); changed (); }
    return;
  }
  case SLOT_NAME:
    if (is_embedded_widget () && !is_editor_widget ()) {
      winui_tag_artwork (this,open_box<string> (val));
      return;
    }
    winui_widget_rep::send (s,val); return;
  case SLOT_ZOOM_FACTOR: handle_set_zoom_factor (open_box<double> (val)); return;
  case SLOT_KEYBOARD: {
    auto k= open_box<pair<string,time_t>> (val);
    if (is_editor_widget () && (k.x1 == "menu" || k.x1 == "S-F10"))
      handle_mouse ("keyboard-menu", 0, 0, 0, k.x2);
    else handle_keypress (k.x1,k.x2);
    return;
  }
  case SLOT_MOUSE: {
    auto m= open_box<quintuple<string,SI,SI,int,time_t>> (val);
    SI x= m.x2, y= m.x3;
    to_document (x,y);
    handle_mouse (m.x1,x,y,m.x4,m.x5); return;
  }
  case SLOT_CURSOR: {
    auto p= open_box<pair_si> (val);
    if (host) host->set_input_cursor (this,p.x1,p.x2);
    return;
  }
  default: winui_widget_rep::send (s,val); return;
  }
}

blackbox
simple_widget_rep::query (slot s, int type) {
  auto v= viewport ();
  switch (s) {
  case SLOT_EXTENTS: return close_box (rect_si (x_min,y_min,x_max,y_max));
  case SLOT_VISIBLE_PART: return close_box (rect_si (left,top-v.h,left+v.w,top));
  case SLOT_SCROLL_POSITION: return close_box (pair_si (left+v.w/2,top-v.h/2));
  default: return winui_widget_rep::query (s,type);
  }
}

widget
simple_widget_rep::read (slot s, blackbox index) {
  if (s == SLOT_CANVAS || s == SLOT_SCROLLABLE) return this;
  return winui_widget_rep::read (s,index);
}

void
simple_widget_rep::notify (slot s, blackbox val) {
  if (s == SLOT_KEYBOARD_FOCUS)
    handle_keyboard_focus (open_box<bool> (val), texmacs_time ());
  else winui_widget_rep::notify (s,val);
}

void
simple_widget_rep::cancel_mouse_grab () {
  if (is_editor_widget ()) handle_mouse ("cancel-grab", 0, 0, 0, texmacs_time ());
}

void
simple_widget_rep::wheel (SI x, SI y, bool horizontal, int angle, SI distance,
                          int mods, time_t time) {
  if (!is_editor_widget ()) return;
  if (as_bool (call ("wheel-capture?"))) {
    array<double> delta;
    // The editor's wheel-event receives the displacement of the viewport
    // in document coordinates (Qt from_qpoint and Cocoa from_nspoint).
    if (distance == 0) return;
    delta << (horizontal ? double (distance) : 0.0)
          << (horizontal ? 0.0 : -double (distance));
    to_document (x,y);
    handle_mouse ("wheel",x,y,mods,time,delta);
    return;
  }
  int keys= ((mods & 256) ? QT_WHEEL_SHIFT : 0) |
            ((mods & 1024) ? QT_WHEEL_CONTROL : 0) |
            ((mods & 2048) ? QT_WHEEL_ALT : 0) |
            ((mods & 4096) ? QT_WHEEL_META : 0);
  if (qt_wheel_zooms (keys)) {
    if (!horizontal && distance != 0) {
      double factor= std::pow (1.2, std::min (1.0, std::abs (double (distance)) / (48.0 * PIXEL)));
      call (distance > 0 ? "zoom-in" : "zoom-out", object (factor));
      return;
    }
  }
  else if (qt_wheel_pages (keys)) {
    auto v= viewport ();
    double pages= std::clamp (angle / double (WHEEL_DELTA), -1.0, 1.0);
    distance= (SI) tm_round (pages * (horizontal ? v.w : v.h));
  }
  scroll_origin (left + (horizontal ? distance : 0), top + (horizontal ? 0 : distance));
}

void
simple_widget_rep::scrollbar (bool vertical, winui_accessory& m) {
  auto v= viewport ();
  m.type= vertical ? winui_accessory::kind::vertical_scroll : winui_accessory::kind::horizontal_scroll;
  m.name= vertical ? L"TeXmacsVerticalScroll" : L"TeXmacsHorizontalScroll";
  m.maximum= max (0.0, (vertical ? double (y_max-y_min-v.h) : double (x_max-x_min-v.w)) / PIXEL);
  m.viewport= double (vertical ? v.h : v.w) / PIXEL;
  m.value= double (vertical ? y_max-top : left-x_min) / PIXEL;
  m.id= reinterpret_cast<std::uintptr_t> (this) + (vertical ? 1 : 2);
  widget self (this);
  m.change= [self,vertical] (double value) {
    auto c= static_cast<simple_widget_rep*> (winui_rep (self));
    if (!c->host) return;
    SI distance= (SI) tm_round (value*PIXEL);
    if (vertical) c->scroll_origin (c->left,c->y_max-distance);
    else c->scroll_origin (c->x_min+distance,c->top);
  };
}

void
winui_canvas_scrollbars (widget canvas, winui_accessory_list& list,
                         SI x1, SI y1, SI x2, SI y2) {
  auto node= dynamic_cast<simple_widget_rep*> (canvas.rep);
  if (!node) return;
  auto v= node->viewport (), f= node->widget_bounds;
  for (bool vertical: {false,true}) {
    SI w= vertical ? f.w-v.w-2*PIXEL : v.w;
    SI h= vertical ? v.h : f.h-v.h-2*PIXEL;
    SI x= vertical ? v.x+v.w : v.x;
    SI y= vertical ? v.y : v.y-v.h;
    if (w<=0 || h<=0 || x+w<=x1 || x>=x2 || y<=y1 || y-h>=y2) continue;
    winui_accessory m;
    node->scrollbar (vertical,m);
    m.x= double (x)/PIXEL; m.y= -double (y)/PIXEL;
    m.width= double (w)/PIXEL; m.height= double (h)/PIXEL;
    m.clip_left= double (max (x,x1)-x)/PIXEL;
    m.clip_right= double (x+w-min (x+w,x2))/PIXEL;
    m.clip_top= double (y-min (y,y2))/PIXEL;
    m.clip_bottom= double (max (y-h,y1)-(y-h))/PIXEL;
    list.push_back (std::move (m));
  }
}
