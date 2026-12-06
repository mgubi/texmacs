/******************************************************************************
* WinUI editor canvas, input coordinates and focus without a desktop.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_gui.hpp"
#include "winui_simple_widget.hpp"
#include "winui_accessory_model.hpp"
#include "boot.hpp"
#include <cstdio>

class canvas_probe: public simple_widget_rep {
public:
  int focus_gains= 0, focus_losses= 0, cancelled= 0, mouse_events= 0;
  SI click_x= 0, click_y= 0;
  SI paint_x1=0, paint_y1=0, paint_x2=0, paint_y2=0;
  bool paint_matches_clip= false;
  string last_key, last_mouse;
  bool is_editor_widget () override { return true; }
  void handle_get_size_hint (SI& w, SI& h) override { w= 200*PIXEL; h= 140*PIXEL; }
  void handle_keyboard_focus (bool focused, time_t) override {
    if (focused) ++focus_gains;
    else ++focus_losses;
  }
  void handle_keypress (string key, time_t) override { last_key= key; }
  void handle_mouse (string type, SI x, SI y, int, time_t, array<double>) override {
    ++mouse_events; click_x= x; click_y= y; last_mouse= type;
  }
  void handle_repaint (renderer ren, SI x1, SI y1, SI x2, SI y2) override {
    ren->get_clipping (paint_x1,paint_y1,paint_x2,paint_y2);
    paint_matches_clip= x1 == paint_x1 && y1 == paint_y1 &&
                        x2 == paint_x2 && y2 == paint_y2;
  }
  void cancel_mouse_grab () override { ++cancelled; }
};

static bool
exercise (winui_gui_rep& gui) {
  auto a= tm_new<canvas_probe> (), b= tm_new<canvas_probe> ();
  array<widget> first, second;
  first << widget (a); second << widget (b);
  widget root_a= tm_new<winui_widget_rep> (winui_kind::window, first);
  widget root_b= tm_new<winui_widget_rep> (winui_kind::window, second);
  winui_window_rep wa (root_a,&gui,"a",false,0,0,240*PIXEL,180*PIXEL,0,0);
  winui_window_rep wb (root_b,&gui,"b",false,0,0,240*PIXEL,180*PIXEL,0,0);
  wa.initialize (); wb.initialize ();
  wa.set_visibility (true);
  wa.on_char ('a');
  if (wa.hwnd || a->focus_gains != 1 || a->last_key != "a") return false;
  wb.set_visibility (true);
  wb.on_char ('b');
  if (a->focus_losses != 1 || b->focus_gains != 1 || b->last_key != "b") return false;
  wa.set_visibility (true);
  if (b->focus_losses != 1 || a->focus_gains != 2) return false;

  // Put the first canvas at the same offset it would have in a tool panel.
  a->arrange ({30*PIXEL,-20*PIXEL,160*PIXEL,100*PIXEL});
  set_extents (a,0,-500*PIXEL,1000*PIXEL,0);
  set_scroll_position (a,300*PIXEL,-200*PIXEL);
  SI x1,y1,x2,y2;
  get_visible_part (a,x1,y1,x2,y2);
  auto v= a->viewport ();
  if (x1+x2 != 600*PIXEL || y1+y2 != -400*PIXEL ||
      x2-x1 != v.w || y2-y1 != v.h) return false;
  wa.on_mouse (WM_LBUTTONDOWN,MK_LBUTTON,{45,40});
  if (a->last_mouse != "press-left" || a->click_x != x1 + 45*PIXEL-v.x ||
      a->click_y != y2 - 40*PIXEL-v.y) return false;
  SI cx= a->click_x, cy= a->click_y;
  a->from_document (cx,cy);
  if (cx != 45*PIXEL || cy != -40*PIXEL) return false;

  // A control in the XAML island may own the press and expose the canvas
  // when it closes. Its trailing release must not place the text cursor.
  int events= a->mouse_events;
  wa.on_mouse (WM_RBUTTONUP,0,{45,40});
  if (a->mouse_events != events) return false;
  // Release to the original canvas even when the pointer moved outside it.
  wa.on_mouse (WM_LBUTTONUP,0,{4,4});
  if (a->mouse_events != ++events || a->last_mouse != "release-left") return false;
  wa.on_mouse (WM_LBUTTONUP,0,{45,40});
  if (a->mouse_events != events) return false;

  // Both a physically paired Apps key and an independent accessibility
  // request target the focused editor. A screen-point request has no button-up.
  if (!wa.on_key (VK_APPS,0) || !wa.on_key_up (VK_APPS) || a->last_mouse != "keyboard-menu") return false;
  a->last_mouse= "";
  wa.on_context_menu (-1);
  if (a->last_mouse != "keyboard-menu") return false;
  wa.on_context_menu (MAKELPARAM (45,40));
  if (a->last_mouse != "press-right") return false;
  events= a->mouse_events;
  wa.on_mouse (WM_RBUTTONUP,0,{45,40});
  if (a->mouse_events != events) return false;

  // The renderer receives a document-space clip intersected with the host's
  // clip, and is restored for a neighboring embedded editor after painting.
  wa.ren->set_origin (0,0);
  wa.ren->reset_zoom_factor ();
  wa.ren->set_clipping (35*PIXEL,-110*PIXEL,180*PIXEL,-22*PIXEL);
  a->paint (wa.ren,40*PIXEL,-120*PIXEL,120*PIXEL,-30*PIXEL);
  SI px1=40*PIXEL, py1=v.y-v.h, px2=120*PIXEL, py2=-30*PIXEL;
  a->to_document (px1,py1); a->to_document (px2,py2);
  SI bx1,by1,bx2,by2;
  wa.ren->get_clipping (bx1,by1,bx2,by2);
  if (!a->paint_matches_clip || a->paint_x1 != px1 || a->paint_x2 != px2 || a->paint_y1 != py1 ||
      a->paint_y2 != py2 || wa.ren->ox != 0 || wa.ren->oy != 0 ||
      bx1 != 35*PIXEL || by1 != -110*PIXEL || bx2 != 180*PIXEL || by2 != -22*PIXEL)
    return false;

  winui_accessory_list bars;
  winui_canvas_scrollbars (a,bars,0,-180*PIXEL,240*PIXEL,0);
  if (bars.size () != 2) return false;
  for (auto& bar: bars) if (bar.type == winui_accessory::kind::vertical_scroll) {
    bar.change (bar.maximum);
    get_visible_part (a,x1,y1,x2,y2);
    if (y1 != -500*PIXEL) return false;
  }
  wa.on_mouse (WM_LBUTTONDOWN,MK_LBUTTON,{45,40});
  send_mouse_grab (a,true);
  if (!wa.get_mouse_grab (a)) return false;
  events= a->mouse_events;
  wa.on_capture_lost ();
  wa.on_mouse (WM_LBUTTONUP,0,{45,40});
  if (a->mouse_events != events) return false;
  if (wa.get_mouse_grab (a) || a->cancelled != 1) return false;
  send_mouse_grab (b,true);
  send_mouse_grab (b,false);
  return !wb.get_mouse_grab (b) && b->cancelled == 0;
}

int
main () {
  headless_mode= true;
  winui_gui_rep gui;
  if (!exercise (gui)) {
    std::fputs ("WinUI canvas focus, scrolling, pointer or capture regression\n",stderr);
    return 1;
  }
  std::puts ("Native editor focus, scrolled canvas coordinates, scrollbars and capture passed");
  return 0;
}
