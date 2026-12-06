/******************************************************************************
* MODULE     : winui_window.hpp
* DESCRIPTION: Desktop window and input state for the WinUI backend
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef WINUI_WINDOW_HPP
#define WINUI_WINDOW_HPP
#include "config.h"

#ifdef WINUI_TEXMACS

#include "winrt_includes.hpp"
#include "window.hpp"
#include "widget.hpp"
#include "winui_renderer.hpp"
#include "winui_surface.hpp"
#include <map>
#include <functional>

class winui_gui_rep;
namespace winui_geometry { struct placement; }

class winui_window_rep: public window_rep {
public:
  int id;
  widget w;
  winui_gui_rep* gui;
  string orig_name, title;
  HWND hwnd= nullptr;
  HWND text_input= nullptr;
  winui_surface page;
  winui_renderer ren;
  bool popup, headless, attached= false, dirty= true;
  bool layout_dirty= true, canvas_resized= false;
  bool full_screen_flag= false, modified= false, resizing= false;
  bool owns_geometry_name= false, placing= false;
  HMONITOR geometry_monitor= nullptr;
  string geometry_device;
  bool has_focus= false, tracking_mouse= false;
  WINDOWPLACEMENT placement= {sizeof (WINDOWPLACEMENT)};
  LONG_PTR normal_style= 0;
  HCURSOR cursor= nullptr;
  SI Min_w, Min_h, Max_w, Max_h, win_w, win_h;
  SI win_x= 0, win_y= 0;
  widget kbd_focus;
  widget pointer_widget, pressed[3];
  bool releasing_capture= false;
  widget native_menu_source, custom_menu_anchor;
  bool native_menu_visible= false, alt_menu_pending= false;
  widget toolbar_source[4];
  bool toolbar_visible[4]= {}, toolbar_handled[4]= {};
  unsigned toolbar_theme[4]= {};
  int toolbar_tool_id= 0, toolbar_owner_id= 0;
  // Scheme-owned picker windows presented as dialogs on this window.
  std::map<int, std::function<void ()>> modal_children;
  widget ime_widget;
  SI ime_x= 0, ime_y= 0;
  bool composing= false;
  widget preedit_focus;
  unsigned int high_surrogate= 0;
  UINT dpi= 96, context_key= 0;

  winui_window_rep (widget w2, winui_gui_rep* gui2, string name, bool popup2,
                    SI min_w, SI min_h, SI def_w, SI def_h, SI max_w, SI max_h);
  ~winui_window_rep ();

  widget get_widget () override { return w; }
  void set_name (string name) override;
  void set_modified (bool flag) override;
  void set_visibility (bool flag) override;
  void set_full_screen (bool flag) override;
  void set_on_top (bool flag) override;
  void set_size (SI width, SI height) override;
  void set_size_limits (SI min_w, SI min_h, SI max_w, SI max_h) override;
  void get_size (SI& width, SI& height) override;
  void get_size_limits (SI& min_w, SI& min_h, SI& max_w, SI& max_h) override;
  void set_position (SI x, SI y) override;
  void get_position (SI& x, SI& y) override;
  void content_to_screen (SI& x, SI& y);
  void set_screen_position (POINT client);
  void place_on_monitor (HMONITOR monitor, const winui_geometry::placement& place);
  void invalidate (SI x1, SI y1, SI x2, SI y2) override;
  bool is_invalid () override;
  void translate (SI x1, SI y1, SI x2, SI y2, SI dx, SI dy) override;
  void set_keyboard_focus (widget wid, bool get_focus= true) override;
  bool get_keyboard_focus (widget wid) override;
  void set_mouse_grab (widget wid, bool grab) override;
  bool get_mouse_grab (widget wid) override;
  void set_mouse_pointer (widget wid, string name, string mask) override;
  void delayed_message (widget wid, string message, time_t delay) override;
  void set_input_cursor (const widget& wid, SI x, SI y);
  void position_ime (DWORD candidate_lists= 1);
  void create_text_input ();
  void update_composition (LPARAM flags);
  void clear_preedit ();

  void initialize ();
  void create_native_window ();
  void repaint ();
  void destroy ();
  void on_minmax (MINMAXINFO& info);
  void on_resize (int width, int height);
  void layout ();
  widget at_point (SI x, SI y);
  void on_move ();
  void on_focus (bool in);
  bool on_key (UINT vk, LPARAM flags);
  bool on_key_up (UINT vk);
  void on_context_menu (LPARAM position);
  void open_custom_menu (widget content, int screen_x, int screen_y);
  void open_toolbar_tool (widget content, const std::wstring& name, int sx, int sy);
  void close_toolbar_tool ();
  void on_char (unsigned int code);
  void on_mouse (UINT message, WPARAM flags, POINT pt);
  void forget_pointer_target (widget_rep* target);
  void on_capture_lost ();
  void release_window_grabs ();

  // Editor extents use TeXmacs units; Win32 client sizes are physical pixels.
  int to_pixels (SI length) const;
  SI to_units (int pixels) const;
};

extern hashmap<int, winui_window_rep*> winui_windows;

#endif
#endif
