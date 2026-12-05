/******************************************************************************
* MODULE     : winui_window.cpp
* DESCRIPTION: WinUI editor windows and popup windows
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "config.h"
#ifdef WINUI_TEXMACS

#include "winui_window.hpp"
#include "winui_geometry.hpp"
#include "winui_accessory_model.hpp"
#include <imm.h>
#include "winui_gui.hpp"
#include "winui_offscreen.hpp"
#include "boot.hpp"
#include "message.hpp"
#include "winui_widget.hpp"
#include "converter.hpp"
#include "analyze.hpp"
#include "windows64_encoding.hpp"
#include "winui_texmacs.hpp"

extern int nr_windows;
hashmap<int, winui_window_rep*> winui_windows (nullptr);
static int next_id= 1;

static winrt::hstring
native_title (string s) {
  string text= cork_to_utf8 (s);
  c_string bytes (text);
  return winrt::to_hstring (std::string_view ((const char*) bytes, N (text)));
}

winui_window_rep::winui_window_rep (widget w2, winui_gui_rep* gui2,
    string name, bool popup2, SI min_w, SI min_h, SI def_w, SI def_h,
    SI max_w, SI max_h):
  id (next_id++), w (w2), gui (gui2), orig_name (name), title (name),
  ren (tm_new<winui_renderer_rep> ()), popup (popup2),
  headless (headless_mode ||
            (getenv ("TEXMACS_WINUI_PNG") && !getenv ("TEXMACS_WINUI_SHOW"))),
  Min_w (min_w), Min_h (min_h), Max_w (max_w), Max_h (max_h),
  win_w (def_w), win_h (def_h), kbd_focus (w2)
{
  winui_windows (id)= this;
  nr_windows++;
}

winui_window_rep::~winui_window_rep () {
  destroy ();
  if (owns_geometry_name) notify_window_destroy (orig_name);
  winui_windows->reset (id);
  tm_delete (ren);
  nr_windows--;
}

int
winui_window_rep::to_pixels (SI length) const {
  return (int) tm_round ((double) length * dpi / (PIXEL * 96.0));
}

SI
winui_window_rep::to_units (int pixels) const {
  return (SI) tm_round ((double) pixels * 96.0 / dpi) * PIXEL;
}

static RECT
outer_rect (int client_w, int client_h, DWORD style, DWORD extra, UINT dpi) {
  RECT r= {0, 0, client_w, client_h};
  AdjustWindowRectExForDpi (&r, style, FALSE, extra, dpi);
  return r;
}

void
winui_window_rep::create_native_window () {
  HINSTANCE instance= GetModuleHandleW (nullptr);
  static ATOM window_class= 0;
  if (!window_class) {
    WNDCLASSEXW wc= {};
    wc.cbSize= sizeof (wc);
    wc.lpfnWndProc= winui_window_proc;
    wc.hInstance= instance;
    wc.hIcon= LoadIconW (instance, L"APPICON");
    wc.hCursor= LoadCursorW (nullptr, MAKEINTRESOURCEW (32512));
    wc.lpszClassName= L"TeXmacsWinUI";
    window_class= RegisterClassExW (&wc);
    if (!window_class) winrt::throw_last_error ();
  }

  HWND owner= popup && gui->focus_window ? gui->focus_window->hwnd : nullptr;
  dpi= owner ? GetDpiForWindow (owner) : GetDpiForSystem ();
  if (dpi == 0) dpi= 96;
  DWORD style= popup ? WS_POPUP : WS_OVERLAPPEDWINDOW;
  DWORD extra= WS_EX_NOREDIRECTIONBITMAP;
  if (popup) extra |= WS_EX_NOACTIVATE | WS_EX_TOOLWINDOW | WS_EX_TOPMOST;
  else extra |= WS_EX_ACCEPTFILES;
  RECT r= outer_rect (max (1, to_pixels (win_w)), max (1, to_pixels (win_h)),
                      style, extra, dpi);
  MONITORINFO mi= {sizeof (mi)};
  GetMonitorInfoW (MonitorFromWindow (owner, MONITOR_DEFAULTTOPRIMARY), &mi);
  int width= min ((int) (r.right-r.left), (int) (mi.rcWork.right-mi.rcWork.left));
  int height= min ((int) (r.bottom-r.top), (int) (mi.rcWork.bottom-mi.rcWork.top));
  int x= mi.rcWork.left + (mi.rcWork.right-mi.rcWork.left-width)/2;
  int y= mi.rcWork.top + (mi.rcWork.bottom-mi.rcWork.top-height)/2;
  auto name= native_title (title);
  hwnd= CreateWindowExW (extra, L"TeXmacsWinUI", name.c_str (), style,
                         x, y, width, height, owner, nullptr, instance, this);
  if (!hwnd) winrt::throw_last_error ();
  dpi= GetDpiForWindow (hwnd);
  if (dpi == 0) dpi= 96;
  string theme= get_user_preference ("gui theme", "default");
  page.attach (hwnd, theme == "dark" ? winui_surface::theme::dark :
                     theme == "light" ? winui_surface::theme::light : winui_surface::theme::system);
  if (!popup) create_text_input ();
}

void
winui_window_rep::initialize () {
  RECT client= {0, 0, max (1, to_pixels (win_w)), max (1, to_pixels (win_h))};
  if (!headless) {
    create_native_window ();
    GetClientRect (hwnd, &client);
  }
  attached= true;
  if (auto root= winui_rep (w)) root->attach (this);
  win_w= win_h= 0;
  on_resize (client.right, client.bottom);
}

void
winui_window_rep::destroy () {
  auto dialogs= std::move (modal_children);
  for (auto& child: dialogs) child.second ();
  close_toolbar_tool ();
  for (auto& button: pressed) button= widget ();
  release_window_grabs ();
  if (attached) {
    attached= false;
    if (auto root= winui_rep (w)) root->attach (nullptr);
  }
  if (gui->focus_window == this) gui->focus_window= nullptr;
  if (gui->mouse_window == this) gui->mouse_window= nullptr;
  if (hwnd) {
    page.close ();
    SetWindowLongPtrW (hwnd, GWLP_USERDATA, 0);
    DestroyWindow (hwnd);
    hwnd= nullptr;
  }
}

void
winui_window_rep::set_name (string name) {
  title= name;
  auto native= native_title (modified ? title * " *" : title);
  if (hwnd) SetWindowTextW (hwnd, native.c_str ());
}

void
winui_window_rep::set_modified (bool flag) {
  if (modified == flag) return;
  modified= flag;
  set_name (title);
}

void
winui_window_rep::set_visibility (bool visible) {
  if (headless) {
    if (visible && !popup && gui->focus_window != this) {
      if (gui->focus_window) gui->focus_window->on_focus (false);
      gui->focus_window= this;
      on_focus (true);
    }
    else if (!visible && gui->focus_window == this) {
      gui->focus_window= nullptr;
      on_focus (false);
    }
    return;
  }
  if (!hwnd) return;
  ShowWindow (hwnd, visible ? (popup ? SW_SHOWNOACTIVATE : SW_SHOW) : SW_HIDE);
}

void
winui_window_rep::set_on_top (bool flag) {
  if (hwnd) SetWindowPos (hwnd, flag || popup ? HWND_TOPMOST : HWND_NOTOPMOST,
                          0, 0, 0, 0, SWP_NOSIZE | SWP_NOMOVE | SWP_NOACTIVATE);
}

void
winui_window_rep::set_full_screen (bool flag) {
  if (!hwnd || popup || full_screen_flag == flag) return;
  full_screen_flag= flag;
  if (flag) {
    normal_style= GetWindowLongPtrW (hwnd, GWL_STYLE);
    GetWindowPlacement (hwnd, &placement);
    MONITORINFO mi= {sizeof (mi)};
    GetMonitorInfoW (MonitorFromWindow (hwnd, MONITOR_DEFAULTTONEAREST), &mi);
    RECT r= mi.rcMonitor;
    SetWindowLongPtrW (hwnd, GWL_STYLE, normal_style & ~WS_OVERLAPPEDWINDOW);
    SetWindowPos (hwnd, nullptr, r.left, r.top, r.right-r.left, r.bottom-r.top,
                  SWP_NOZORDER | SWP_FRAMECHANGED);
  }
  else {
    SetWindowLongPtrW (hwnd, GWL_STYLE, normal_style);
    SetWindowPlacement (hwnd, &placement);
    SetWindowPos (hwnd, nullptr, 0, 0, 0, 0,
                  SWP_NOMOVE | SWP_NOSIZE | SWP_NOZORDER | SWP_FRAMECHANGED);
  }
}

void
winui_window_rep::set_size (SI width, SI height) {
  if (resizing || (width == win_w && height == win_h + to_units (page.chrome_pixels ()))) return;
  if (headless) { on_resize (to_pixels (width), to_pixels (height)); return; }
  if (!hwnd) return;
  RECT r= outer_rect (to_pixels (width), to_pixels (height),
                      (DWORD) GetWindowLongPtrW (hwnd, GWL_STYLE),
                      (DWORD) GetWindowLongPtrW (hwnd, GWL_EXSTYLE), dpi);
  SetWindowPos (hwnd, nullptr, 0, 0, max (1, (int) (r.right-r.left)),
                max (1, (int) (r.bottom-r.top)), SWP_NOMOVE | SWP_NOZORDER |
                SWP_NOACTIVATE);
}

void
winui_window_rep::set_size_limits (SI min_w, SI min_h, SI max_w, SI max_h) {
  Min_w= min_w; Min_h= min_h; Max_w= max_w; Max_h= max_h;
}

void
winui_window_rep::get_size (SI& width, SI& height) {
  width= win_w; height= win_h + to_units (page.chrome_pixels ());
}

void
winui_window_rep::get_size_limits (SI& min_w, SI& min_h, SI& max_w, SI& max_h) {
  min_w= Min_w; min_h= Min_h; max_w= Max_w; max_h= Max_h;
}

void
winui_window_rep::on_minmax (MINMAXINFO& info) {
  if (!hwnd || full_screen_flag) return;
  DWORD style= (DWORD) GetWindowLongPtrW (hwnd, GWL_STYLE);
  DWORD extra= (DWORD) GetWindowLongPtrW (hwnd, GWL_EXSTYLE);
  RECT r= outer_rect (0, 0, style, extra, dpi);
  int fw= r.right-r.left, fh= r.bottom-r.top;
  if (Min_w > 0) info.ptMinTrackSize.x= to_pixels (Min_w)+fw;
  if (Min_h > 0) info.ptMinTrackSize.y= to_pixels (Min_h)+fh;
  if (Max_w > 0) info.ptMaxTrackSize.x= max ((int) info.ptMinTrackSize.x,
                              min ((int) info.ptMaxTrackSize.x, to_pixels (Max_w)+fw));
  if (Max_h > 0) info.ptMaxTrackSize.y= max ((int) info.ptMinTrackSize.y,
                              min ((int) info.ptMaxTrackSize.y, to_pixels (Max_h)+fh));
}

// Screen positions share a single coordinate space across the virtual desktop.
// Widget sizes and offsets use the DPI of their own window.
static POINT
desktop_pixels (SI x, SI y) {
  int dpi= GetDpiForSystem ();
  return {winui_geometry::scale (x, PIXEL * 96, dpi),
          winui_geometry::scale (-y, PIXEL * 96, dpi)};
}

static void
desktop_units (POINT pt, SI& x, SI& y) {
  int dpi= GetDpiForSystem ();
  x= winui_geometry::scale (pt.x, dpi, PIXEL * 96);
  y= -winui_geometry::scale (pt.y, dpi, PIXEL * 96);
}

void
winui_window_rep::set_screen_position (POINT client) {
  place_on_monitor (MonitorFromPoint (client, MONITOR_DEFAULTTONEAREST),
                    {-1, {int (client.x), int (client.y)}});
}

void
winui_window_rep::place_on_monitor (HMONITOR monitor, const winui_geometry::placement& place) {
  if (!hwnd) return;
  MONITORINFO mi= {sizeof (mi)};
  if (!GetMonitorInfoW (monitor, &mi)) return;
  RECT wr;
  if (!GetWindowRect (hwnd, &wr)) return;
  winui_geometry::frame work= {int (mi.rcWork.left), int (mi.rcWork.top),
    int (mi.rcWork.right-mi.rcWork.left), int (mi.rcWork.bottom-mi.rcWork.top)};
  UINT flags= SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE;
  bool transfer= monitor != MonitorFromWindow (hwnd, MONITOR_DEFAULTTONEAREST);
  RECT original_client= {};
  UINT original_dpi= dpi;
  if (transfer) {
    // Crossing monitors delivers WM_DPICHANGED and resizes the frame. Let
    // Windows supply the destination DPI before applying the final anchor.
    placing= true;
    GetClientRect (hwnd, &original_client);
    int old_w= wr.right-wr.left, old_h= wr.bottom-wr.top;
    int w= min (old_w, work.width), h= min (old_h, work.height);
    // An oversized window may still be assigned to its old monitor if only
    // its origin moves. Fit the temporary frame inside the destination.
    if (!place.fit_size) { w= old_w; h= old_h; }
    SetWindowPos (hwnd, nullptr, work.x + (work.width-w)/2, work.y + (work.height-h)/2,
                  w, h, (w==old_w && h==old_h) ? flags : flags & ~SWP_NOSIZE);
    GetWindowRect (hwnd, &wr);
  }
  auto client= place.screen_position ({int (mi.rcMonitor.left), int (mi.rcMonitor.top)}, dpi);
  RECT frame= outer_rect (0, 0, (DWORD) GetWindowLongPtrW (hwnd, GWL_STYLE),
                          (DWORD) GetWindowLongPtrW (hwnd, GWL_EXSTYLE), dpi);
  int width= wr.right-wr.left, height= wr.bottom-wr.top;
  int desired_w= width, desired_h= height;
  if (transfer && place.fit_size && original_client.right && original_client.bottom) {
    desired_w= winui_geometry::scale (original_client.right, original_dpi, dpi) + frame.right-frame.left;
    desired_h= winui_geometry::scale (original_client.bottom, original_dpi, dpi) + frame.bottom-frame.top;
  }
  auto box= winui_geometry::constrain ({int (client.x+frame.left), int (client.y+frame.top),
                                        desired_w, desired_h}, work, place.fit_size);
  if (box.width != width || box.height != height) flags &= ~SWP_NOSIZE;
  SetWindowPos (hwnd, nullptr, box.x, box.y, box.width, box.height, flags);
  if (transfer) { placing= false; on_move (); }
}

void
winui_window_rep::set_position (SI x, SI y) {
  if (headless) { win_x= x; win_y= y; return; }
  set_screen_position (desktop_pixels (x, y));
}

void
winui_window_rep::get_position (SI& x, SI& y) {
  if (headless) { x= win_x; y= win_y; return; }
  POINT pt= {};
  if (hwnd) ClientToScreen (hwnd, &pt);
  desktop_units (pt, x, y);
}

void
winui_window_rep::content_to_screen (SI& x, SI& y) {
  if (headless) { x += win_x; y += win_y; return; }
  POINT pt= {to_pixels (x), page.chrome_pixels () - to_pixels (y)};
  ClientToScreen (hwnd, &pt);
  desktop_units (pt, x, y);
}

static string
monitor_device (const MONITORINFOEXW& mi) {
  DISPLAY_DEVICEW device= {sizeof (device)};
  const wchar_t* name= mi.szDevice;
  if (EnumDisplayDevicesW (mi.szDevice, 0, &device, EDD_GET_DEVICE_INTERFACE_NAME) &&
      device.DeviceID[0]) name= device.DeviceID;
  // Backslash is an escape character in Scheme preferences.
  return replace (texmacs_wide_to_utf8 (name), "\\", "/");
}

struct native_display {
  string device;
  HMONITOR monitor;
};

static BOOL CALLBACK
list_display (HMONITOR monitor, HDC, LPRECT, LPARAM data) {
  auto& displays= *reinterpret_cast<std::vector<native_display>*> (data);
  MONITORINFOEXW mi= {};
  mi.cbSize= sizeof (mi);
  if (GetMonitorInfoW (monitor, &mi)) displays.push_back ({monitor_device (mi), monitor});
  return TRUE;
}

void
winui_position_document (widget wid, SI x, SI y, bool restore) {
  auto win= winui_rep (wid)->host;
  win->owns_geometry_name= true;
  if (restore && !win->headless && has_user_preference ("abscissa " * win->orig_name)) {
    string name= win->orig_name;
    string device= get_user_preference ("winui monitor " * name, "");
    string ox= get_user_preference ("winui monitor x " * name, "");
    string oy= get_user_preference ("winui monitor y " * name, "");
    std::vector<native_display> displays;
    if (device != "" && is_int (ox) && is_int (oy))
      EnumDisplayMonitors (nullptr, nullptr, list_display, reinterpret_cast<LPARAM> (&displays));
    POINT absolute= desktop_pixels (x, y);
    auto place= winui_geometry::restore (displays, device, {as_int (ox), as_int (oy)},
                                        {int (absolute.x), int (absolute.y)});
    HMONITOR monitor= place.monitor_index < 0 ? MonitorFromPoint (absolute, MONITOR_DEFAULTTONEAREST) :
                                               displays[place.monitor_index].monitor;
    win->place_on_monitor (monitor, place);
    return;
  }
  win->set_position (x, y);
}

static void
remember (string key, string value) {
  if (get_user_preference (key, "") != value) set_user_preference (key, value);
}

void
winui_window_rep::on_resize (int width, int height) {
  if (!attached || width <= 0 || height <= 0) return;
  if (!headless) page.resize (width, height);
  SI nw= max (PIXEL, to_units (width));
  SI nh= max (PIXEL, to_units (height - page.chrome_pixels ()));
  if (!resizing && (nw != win_w || nh != win_h)) {
    win_w= nw; win_h= nh;
    layout_dirty= true;
    layout ();
    if (hwnd && owns_geometry_name && !placing && !full_screen_flag &&
        !IsZoomed (hwnd) && IsWindowVisible (hwnd))
      notify_window_resize (orig_name, nw, to_units (height));
  }
  if (!headless) position_ime ();
  invalidate (0, -win_h, win_w, 0);
}

void
winui_window_rep::layout () {
  if (!attached || resizing || !layout_dirty) return;
  auto root= winui_rep (w);
  if (!root) return;
  layout_dirty= false;
  resizing= true;
  try { root->arrange ({0,0,win_w,win_h}); }
  catch (...) { resizing= false; layout_dirty= true; throw; }
  resizing= false;
}

widget
winui_window_rep::at_point (SI x, SI y) {
  layout ();
  auto root= winui_rep (w);
  return root ? root->hit_test (x,y) : w;
}

void
winui_window_rep::on_move () {
  if (!attached || placing || IsIconic (hwnd)) return;
  SI x, y;
  get_position (x, y);
  notify_position (w, x, y);
  if (!owns_geometry_name || full_screen_flag || IsZoomed (hwnd) || !IsWindowVisible (hwnd)) return;
  notify_window_move (orig_name, x, y);
  HMONITOR monitor= MonitorFromWindow (hwnd, MONITOR_DEFAULTTONEAREST);
  MONITORINFOEXW mi= {};
  mi.cbSize= sizeof (mi);
  POINT pt= {};
  if (!GetMonitorInfoW (monitor, &mi) || !ClientToScreen (hwnd, &pt)) return;
  if (monitor != geometry_monitor) {
    geometry_device= monitor_device (mi);
    geometry_monitor= monitor;
  }
  remember ("winui monitor " * orig_name, geometry_device);
  auto offset= winui_geometry::monitor_offset ({int (pt.x), int (pt.y)},
    {int (mi.rcMonitor.left), int (mi.rcMonitor.top)}, dpi);
  remember ("winui monitor x " * orig_name, as_string (offset.x));
  remember ("winui monitor y " * orig_name, as_string (offset.y));
}

void
winui_window_rep::invalidate (SI, SI, SI, SI) {
  if (!dirty) { dirty= true; gui->need_update (); }
}

bool
winui_window_rep::is_invalid () {
  // The server skips interactive typesetting in command-line mode.
  if (headless_mode && !getenv ("TEXMACS_WINUI_PNG")) return false;
  return attached && dirty && (headless || (hwnd && !IsIconic (hwnd)));
}

void
winui_window_rep::translate (SI, SI, SI, SI, SI, SI) {
  invalidate (0, -win_h, win_w, 0);
}

void
winui_window_rep::repaint () {
  if (!attached || (!headless && (!hwnd || IsIconic (hwnd)))) return;
  layout ();
  // A panel or an editor created during the server update may have just
  // received its first size. Its next update must precede its first paint.
  if (canvas_resized) { gui->need_update (); return; }
  dirty= false;
  ren->reset ();
  ren->set_origin (0, 0);
  ren->reset_zoom_factor ();
  ren->w= win_w / PIXEL;
  ren->h= win_h / PIXEL;
  ren->dpi_scale= dpi / 96.0;
  ren->set_clipping (0, -win_h, win_w, 0);
  if (auto root= winui_rep (w)) root->paint (ren, 0, -win_h, win_w, 0);
  if (gui_interrupted ()) { invalidate (0, -win_h, win_w, 0); return; }
  if (!headless && !page.draw (ren->ops, ren->dpi_scale)) {
    // Keep the frame pending when the graphics device was lost. The idle
    // loop will retry after its normal wait instead of spinning.
    dirty= true;
    return;
  }
  if (!headless) page.set_accessories (winui_collect_accessories (*this));
  const char* path= getenv ("TEXMACS_WINUI_PNG");
  if (path && *path && !popup)
    winui_render_png (ren->ops, ren->w, ren->h, path);
}

void
winui_window_rep::set_keyboard_focus (widget wid, bool get_focus) {
  widget next= get_focus ? wid : (kbd_focus == wid ? w : kbd_focus);
  if (next != kbd_focus) {
    if (composing && text_input) {
      HIMC context= ImmGetContext (text_input);
      if (context) {
        ImmNotifyIME (context, NI_COMPOSITIONSTR, CPS_CANCEL, 0);
        ImmReleaseContext (text_input, context);
      }
      clear_preedit ();
    }
    widget old= kbd_focus;
    kbd_focus= next;
    if (ime_widget == old) ime_widget= widget ();
    if (has_focus) {
      if (!is_nil (old)) notify_keyboard_focus (old, false);
      if (!is_nil (next)) notify_keyboard_focus (next, true);
    }
  }
  // Keep the keyboard in an open native menu during delayed Scheme focus requests.
  if (get_focus && !popup && !headless && !is_nil (wid)) {
    auto node= winui_rep (wid);
    if (node && node->kind == winui_kind::input) return;
  }
  if (get_focus && text_input && IsWindowVisible (hwnd) &&
      GetFocus () != text_input && !page.menu_open ())
    SetFocus (text_input);
}

bool
winui_window_rep::get_keyboard_focus (widget wid) {
  return has_focus && kbd_focus == wid;
}

void
winui_window_rep::set_mouse_pointer (widget, string name, string) {
  if (headless) return;
  if (N(name) > 3 && name (0, 3) == "XC_") name= name (3, N(name));
  int resource= 32512; // IDC_ARROW
  if (name == "text" || name == "xterm") resource= 32513;
  else if (name == "watch" || name == "wait") resource= 32514;
  else if (name == "cross" || name == "crosshair") resource= 32515;
  else if (name == "hand" || name == "hand2") resource= 32649;
  else if (name == "sb_h_double_arrow") resource= 32644;
  else if (name == "sb_v_double_arrow") resource= 32645;
  cursor= LoadCursorW (nullptr, MAKEINTRESOURCEW (resource));
  SetCursor (cursor);
}

void
winui_window_rep::delayed_message (widget wid, string message, time_t delay) {
  gui->delayed_message (id, wid, message, delay);
}

#endif
