/******************************************************************************
* MODULE     : winui_window_events.cpp
* DESCRIPTION: Translate native text, pointer and IME input to TeXmacs
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "config.h"
#ifdef WINUI_TEXMACS

#include <algorithm>
#include <vector>
#include "winui_window.hpp"
#include <commctrl.h>
#include <imm.h>
#include "winui_gui.hpp"
#include "winui_simple_widget.hpp"
#include "winui_layout.hpp"
#include "converter.hpp"
#include "analyze.hpp"
#include "windows64_encoding.hpp"
#include "message.hpp"
#include "tm_timer.hpp"
#include "winui_texmacs.hpp"

static LRESULT CALLBACK
text_input_proc (HWND input, UINT msg, WPARAM wp, LPARAM lp, UINT_PTR subclass,
                 DWORD_PTR data) {
  auto win= reinterpret_cast<winui_window_rep*> (data);
  switch (msg) {
  case WM_SETFOCUS:
    if (win->gui->focus_window && win->gui->focus_window != win)
      win->gui->focus_window->on_focus (false);
    win->gui->focus_window= win;
    win->on_focus (true);
    break;
  case WM_KILLFOCUS:
    if (wp && (reinterpret_cast<HWND> (wp) == win->hwnd ||
               IsChild (win->hwnd,reinterpret_cast<HWND> (wp)))) break;
    if (win->gui->focus_window == win) win->gui->focus_window= nullptr;
    win->on_focus (false);
    break;
  case WM_NCHITTEST: return HTTRANSPARENT;
  case WM_MOUSEHWHEEL:
    return SendMessageW (win->hwnd, msg, wp, lp);
  case WM_CONTEXTMENU:
    win->on_context_menu (lp);
    return 0;
  case WM_KEYDOWN: case WM_SYSKEYDOWN:
    if (!win->composing && win->on_key ((UINT) wp, lp)) return 0;
    break;
  case WM_KEYUP: case WM_SYSKEYUP:
    if (!win->composing && win->on_key_up ((UINT) wp)) return 0;
    break;
  case WM_CHAR: case WM_SYSCHAR: case WM_UNICHAR:
    return SendMessageW (win->hwnd, msg, wp, lp);
  case WM_IME_SETCONTEXT:
    lp &= ~static_cast<LPARAM> (ISC_SHOWUICOMPOSITIONWINDOW);
    break;
  case WM_IME_STARTCOMPOSITION:
    win->composing= true;
    win->position_ime ();
    break;
  case WM_IME_COMPOSITION:
    win->update_composition (lp);
    return 0;
  case WM_IME_ENDCOMPOSITION:
    win->composing= false;
    win->clear_preedit ();
    break;
  case WM_IME_NOTIFY:
    if (wp == IMN_OPENCANDIDATE) win->position_ime ((DWORD) lp);
    break;
  case WM_NCDESTROY:
    RemoveWindowSubclass (input, text_input_proc, subclass);
    win->text_input= nullptr;
    break;
  }
  return DefSubclassProc (input, msg, wp, lp);
}

void
winui_window_rep::create_text_input () {
  // A Win32 EDIT supplies the focused text-services document that Pinyin
  // needs. The editor draws the document and its insertion point.
  text_input= CreateWindowExW (WS_EX_TRANSPARENT, L"EDIT", L"",
    WS_CHILD | WS_VISIBLE | ES_AUTOHSCROLL, 0, 0, 1, 1, hwnd, nullptr,
    GetModuleHandleW (nullptr), nullptr);
  if (!text_input || !SetWindowSubclass (text_input, text_input_proc, 1,
                                        reinterpret_cast<DWORD_PTR> (this)))
    winrt::throw_last_error ();
  SetWindowPos (text_input, HWND_BOTTOM, 0, 0, 0, 0,
                SWP_NOMOVE | SWP_NOSIZE | SWP_NOACTIVATE);
}

static std::wstring
ime_string (HIMC context, DWORD kind) {
  LONG bytes= ImmGetCompositionStringW (context, kind, nullptr, 0);
  if (bytes <= 0) return {};
  std::wstring text (bytes / sizeof (wchar_t), L'\0');
  bytes= ImmGetCompositionStringW (context, kind, text.data (), bytes);
  if (bytes <= 0) return {};
  text.resize (bytes / sizeof (wchar_t));
  return text;
}

void
winui_window_rep::clear_preedit () {
  widget focus= preedit_focus;
  preedit_focus= widget ();
  if (!is_nil (focus) && is_attached (focus))
    send_keyboard (focus, "pre-edit:", texmacs_time ());
}

void
winui_window_rep::update_composition (LPARAM flags) {
  HIMC context= ImmGetContext (text_input);
  if (!context) return;
  std::wstring result, pending;
  LONG cursor= -1;
  if (flags & GCS_RESULTSTR) result= ime_string (context, GCS_RESULTSTR);
  if (flags & (GCS_COMPSTR | GCS_CURSORPOS)) {
    pending= ime_string (context, GCS_COMPSTR);
    cursor= ImmGetCompositionStringW (context, GCS_CURSORPOS, nullptr, 0);
  }
  ImmReleaseContext (text_input, context);
  int window_id= id;
  if (flags == 0 || (flags & GCS_RESULTSTR) ||
      ((flags & GCS_COMPSTR) && pending.empty ())) clear_preedit ();
  for (wchar_t unit: result) {
    if (!winui_windows->contains (window_id)) return;
    on_char (unit);
  }
  if (!winui_windows->contains (window_id) || pending.empty () || is_nil (kbd_focus)) return;
  if (cursor < 0 || (size_t) cursor > pending.size ()) cursor= (LONG) pending.size ();
  string text= utf8_to_cork (texmacs_wide_to_utf8 (pending));
  string prefix= utf8_to_cork (texmacs_wide_to_utf8 (pending.substr (0, cursor)));
  preedit_focus= kbd_focus;
  send_keyboard (preedit_focus, "pre-edit:" * as_string (tm_string_length (prefix))
                 * ":" * text, texmacs_time ());
}

void
winui_window_rep::on_focus (bool in) {
  if (!attached || in == has_focus) return;
  if (in && kbd_focus == w) {
    widget initial= get_canvas (w);
    auto canvas= dynamic_cast<simple_widget_rep*> (initial.rep);
    if (canvas && canvas->host == this && canvas->is_editor_widget ())
      kbd_focus= initial;
  }
  has_focus= in;
  high_surrogate= 0;
  if (!in) {
    context_key= 0;
    for (auto& button: pressed) button= widget ();
    release_window_grabs ();
    composing= false; clear_preedit ();
  }
  if (!is_nil (kbd_focus)) notify_keyboard_focus (kbd_focus, in);
}

void
winui_window_rep::set_input_cursor (const widget& wid, SI x, SI y) {
  if (headless || (wid.rep != kbd_focus.rep && dynamic_cast<simple_widget_rep*> (kbd_focus.rep))) return;
  ime_widget= wid;
  ime_x= x; ime_y= y;
  position_ime ();
}

void
winui_window_rep::position_ime (DWORD candidate_lists) {
  if (!hwnd || is_nil (ime_widget)) return;
  // Read the widget origin at composition time: scrolling and zooming can
  // move the page since the editor last sent its local insertion point.
  auto owner= winui_rep (ime_widget);
  if (!owner || owner->host != this) return;
  SI x= ime_x, y= ime_y;
  if (auto canvas= dynamic_cast<simple_widget_rep*> (owner)) canvas->from_document (x,y);
  else { x += owner->widget_bounds.x; y += owner->widget_bounds.y; }
  RECT bounds;
  if (!GetClientRect (hwnd, &bounds) || bounds.right <= 0 || bounds.bottom <= 0) return;
  POINT pt= {max (0, min (to_pixels (x), (int) bounds.right-1)),
             max (0, min (page.chrome_pixels () - to_pixels (y),
                          (int) bounds.bottom-1))};
  HWND input= text_input ? text_input : hwnd;
  if (text_input) {
    POINT current= {0, 0};
    MapWindowPoints (text_input, hwnd, &current, 1);
    if (current.x != pt.x || current.y != pt.y)
      SetWindowPos (text_input, nullptr, pt.x, pt.y, 0, 0,
                    SWP_NOSIZE | SWP_NOACTIVATE | SWP_NOZORDER);
    pt= {0, 0};
  }
  if (!composing) return;
  HIMC context= ImmGetContext (input);
  if (!context) return;
  COMPOSITIONFORM form= {};
  form.dwStyle= CFS_POINT;
  form.ptCurrentPos= pt;
  ImmSetCompositionWindow (context, &form);
  int extent= max (1, to_pixels (5 * PIXEL));
  for (DWORD i= 0; i < 4; ++i) {
    if (!(candidate_lists & (1u << i))) continue;
    CANDIDATEFORM candidate= {};
    candidate.dwIndex= i;
    candidate.dwStyle= CFS_EXCLUDE;
    candidate.ptCurrentPos= pt;
    candidate.rcArea= {pt.x, pt.y, pt.x+extent, pt.y+extent};
    ImmSetCandidateWindow (context, &candidate);
  }
  ImmReleaseContext (input, context);
}

static bool
key_down (int vk) {
  return (GetKeyState (vk) & 0x8000) != 0;
}

static bool
altgr () {
  return key_down (VK_RMENU) && key_down (VK_CONTROL);
}

static string
special_key (UINT vk, bool extended) {
  if (vk >= VK_F1 && vk <= VK_F24) return "F" * as_string ((int) (vk-VK_F1+1));
  switch (vk) {
  case VK_RETURN: return extended ? "enter" : "return";
  case VK_BACK: return "backspace";
  case VK_TAB: return "tab";
  case VK_ESCAPE: return "escape";
  case VK_DELETE: return "delete";
  case VK_INSERT: return "insert";
  case VK_HOME: return "home";
  case VK_END: return "end";
  case VK_PRIOR: return "pageup";
  case VK_NEXT: return "pagedown";
  case VK_LEFT: return "left";
  case VK_RIGHT: return "right";
  case VK_UP: return "up";
  case VK_DOWN: return "down";
  case VK_APPS: return "menu";
  case VK_PAUSE: return "pause";
  default: return "";
  }
}

static string
character_key (unsigned int code) {
  if (code == 32) return "space";
  if (code <= 126) return string ((char) code);
  string key= utf8_to_cork (encode_as_utf8 (code));
  int n= N (key);
  if (n >= 3 && key[0] == '<' && key[1] != '#' && key[n-1] == '>')
    key= key (1, n-1);
  return key;
}

bool
winui_window_rep::on_key (UINT vk, LPARAM flags) {
  if (!attached || is_nil (kbd_focus)) return false;
  bool ctrl= key_down (VK_CONTROL), alt= key_down (VK_MENU);
  bool shift= key_down (VK_SHIFT);
  if (!alt && !ctrl && ((vk == VK_APPS && !shift) || (vk == VK_F10 && shift))) {
    // Open on release so key repeats cannot open a second context menu.
    context_key= vk;
    return true;
  }
  bool menu_key= vk == VK_MENU || vk == VK_LMENU || vk == VK_RMENU;
  alt_menu_pending= menu_key && !ctrl && !shift && page.menu_pixels () > 0;
  if (alt_menu_pending) return true;
  if (vk == VK_F10 && !alt && !ctrl && !shift && page.focus_menu ()) return true;
  // Let DefWindowProc implement the standard close/system-menu shortcuts.
  if (alt && !ctrl && (vk == VK_F4 || vk == VK_SPACE)) return false;
  string key= special_key (vk, (flags & (1L << 24)) != 0);
  if (key == "") {
    // TranslateMessage delivers ordinary text, dead keys and IME commits
    // through WM_CHAR. Only modified printable shortcuts belong here.
    if ((!ctrl && !alt) || altgr ()) return false;
    if (vk == VK_SPACE) key= "space";
    else {
      BYTE state[256];
      if (!GetKeyboardState (state)) return false;
      state[VK_CONTROL]= state[VK_LCONTROL]= state[VK_RCONTROL]= 0;
      state[VK_MENU]= state[VK_LMENU]= state[VK_RMENU]= 0;
      state[VK_CAPITAL]= 0;
      wchar_t chars[8];
      int count= ToUnicodeEx (vk, (UINT) (flags >> 16) & 255, state,
                               chars, 8, 4, GetKeyboardLayout (0));
      if (count != 1 || chars[0] < 32) return false;
      key= character_key (chars[0]);
      shift= false; // reflected in the translated character (e.g. C-S vs C-s)
    }
  }
  if (shift) key= "S-" * key;
  if (alt) key= "A-" * key;
  if (ctrl) key= "C-" * key;
  if (key_down (VK_LWIN) || key_down (VK_RWIN)) key= "M-" * key;
  widget focus= kbd_focus;
  send_keyboard (focus, key, texmacs_time ());
  return true;
}

bool
winui_window_rep::on_key_up (UINT vk) {
  if (context_key && vk == context_key) {
    context_key= 0;
    on_context_menu (-1);
    return true;
  }
  if (!alt_menu_pending || (vk != VK_MENU && vk != VK_LMENU && vk != VK_RMENU))
    return false;
  alt_menu_pending= false;
  return page.focus_menu ();
}

void
winui_window_rep::on_context_menu (LPARAM position) {
  if (!attached || page.menu_open ()) return;
  if (position == -1) {
    if (!context_key && !is_nil (kbd_focus)) send_keyboard (kbd_focus, "menu", texmacs_time ());
    return;
  }
  POINT p= {static_cast<short> (LOWORD (position)), static_cast<short> (HIWORD (position))};
  if (hwnd) ScreenToClient (hwnd, &p);
  WPARAM state= MK_RBUTTON | (key_down (VK_SHIFT) ? MK_SHIFT : 0) |
                             (key_down (VK_CONTROL) ? MK_CONTROL : 0);
  on_mouse (WM_CONTEXTMENU, state, p);
}

void
winui_window_rep::on_char (unsigned int code) {
  if (!attached || is_nil (kbd_focus)) return;
  if (code >= 0xd800 && code < 0xdc00) { high_surrogate= code; return; }
  if (code >= 0xdc00 && code <= 0xdfff) {
    if (!high_surrogate) return;
    code= 0x10000 + ((high_surrogate-0xd800) << 10) + code-0xdc00;
  }
  high_surrogate= 0;
  if (code < 32 || code == 127 || code > 0x10ffff) return;
  widget focus= kbd_focus;
  string key= character_key (code);
  if (code == 32 && key_down (VK_SHIFT) && !altgr ()) key= "S-space";
  send_keyboard (focus, key, texmacs_time ());
}

// Win32 has one mouse capture per GUI thread. Keep the editor alive until
// the corresponding native release or cancellation has been delivered.
static winui_window_rep* capture_owner= nullptr;
static widget capture_target;

static int
mouse_modifiers (WPARAM flags) {
  return ((flags & MK_LBUTTON) ? 1 : 0) | ((flags & MK_MBUTTON) ? 2 : 0) |
         ((flags & MK_RBUTTON) ? 4 : 0) | ((flags & MK_XBUTTON1) ? 8 : 0) |
         ((flags & MK_XBUTTON2) ? 16 : 0) | ((flags & MK_SHIFT) ? 256 : 0) |
         ((flags & MK_CONTROL) ? 1024 : 0) | (key_down (VK_MENU) ? 2048 : 0) |
         ((key_down (VK_LWIN) || key_down (VK_RWIN)) ? 4096 : 0);
}

void
winui_window_rep::set_mouse_grab (widget wid, bool grab) {
  if (!grab) {
    if (!get_mouse_grab (wid)) return;
    capture_owner= nullptr; capture_target= widget ();
    if (hwnd && GetCapture () == hwnd) {
      // A normal button release may leave another button held.
      releasing_capture= true;
      ReleaseCapture ();
      releasing_capture= false;
    }
    notify_mouse_grab (wid, false);
    return;
  }
  if (get_mouse_grab (wid)) return;
  if (capture_owner) capture_owner->on_capture_lost ();
  capture_owner= this; capture_target= wid;
  if (hwnd) SetCapture (hwnd);
  notify_mouse_grab (wid, true);
}

bool
winui_window_rep::get_mouse_grab (widget wid) {
  return capture_owner == this && capture_target == wid;
}

void
winui_window_rep::forget_pointer_target (widget_rep* target) {
  for (auto& button: pressed) if (button.rep == target) button= widget ();
  if (pointer_widget.rep == target) pointer_widget= widget ();
}

void
winui_window_rep::on_capture_lost () {
  if (releasing_capture) return;
  for (auto& button: pressed) button= widget ();
  if (capture_owner != this) return;
  widget old= capture_target;
  capture_owner= nullptr; capture_target= widget ();
  auto node= winui_rep (old);
  if (node && node->host == this) {
    notify_mouse_grab (old, false);
    node->cancel_mouse_grab ();
  }
}

void
winui_window_rep::release_window_grabs () {
  if (capture_owner != this) return;
  on_capture_lost ();
  if (hwnd && GetCapture () == hwnd) ReleaseCapture ();
}

void
winui_window_rep::on_mouse (UINT message, WPARAM flags, POINT pt) {
  if (!attached) return;
  if (capture_owner) {
    auto node= winui_rep (capture_target);
    if (!node || node->host != capture_owner) capture_owner->release_window_grabs ();
  }
  auto win= capture_owner ? capture_owner : this;
  bool wheel= message == WM_MOUSEWHEEL || message == WM_MOUSEHWHEEL;
  if (wheel || message == WM_MOUSELEAVE) ScreenToClient (win->hwnd, &pt);
  else if (win != this) MapWindowPoints (hwnd, win->hwnd, &pt, 1);
  SI x= win->to_units (pt.x);
  SI y= -win->to_units (pt.y - win->page.chrome_pixels ());
  widget target= capture_owner ? capture_target : win->at_point (x,y);
  int mods= mouse_modifiers (LOWORD (flags));
  time_t now= texmacs_time ();
  if (wheel) {
    bool horizontal= message == WM_MOUSEHWHEEL;
    int angle= GET_WHEEL_DELTA_WPARAM (flags);
    if (!horizontal && (mods & 2048)) {
      // Alt + wheel up scrolls left on Windows; a real tilt keeps its sign.
      horizontal= true;
      angle= -angle;
    }
    UINT count= 3;
    SystemParametersInfoW (horizontal ? SPI_GETWHEELSCROLLCHARS : SPI_GETWHEELSCROLLLINES,
                           0, &count, 0);
    double extent= horizontal ? win->win_w : win->win_h;
    double amount= count == WHEEL_PAGESCROLL ? extent :
      std::min (extent, double (count) * (horizontal ? 8 : 16) * PIXEL);
    SI distance= (SI) tm_round (angle * amount / WHEEL_DELTA);
    auto canvas= dynamic_cast<simple_widget_rep*> (target.rep);
    if (canvas && canvas->is_editor_widget ())
      canvas->wheel (x, y, horizontal, angle, distance, mods, now);
    else if (distance != 0)
      winui_scroll_at (win->w, x, y, horizontal ? distance : 0, horizontal ? 0 : -distance);
    return;
  }
  string type;
  int button= -1;
  bool down= false;
  switch (message) {
  case WM_MOUSEMOVE: {
    if (!tracking_mouse) {
      TRACKMOUSEEVENT t= {sizeof (t), TME_LEAVE, hwnd, 0};
      tracking_mouse= TrackMouseEvent (&t) != FALSE;
      gui->mouse_window= this;
    }
    if (target != pointer_widget) {
      widget old= pointer_widget;
      pointer_widget= target;
      if (!is_nil (old) && is_attached (old)) send_mouse (old,"leave",x,y,mods,now);
      if (!is_nil (target) && is_attached (target)) send_mouse (target,"enter",x,y,mods,now);
    }
    type= "move"; break;
  }
  case WM_MOUSELEAVE:
    tracking_mouse= false;
    if (gui->mouse_window == this) gui->mouse_window= nullptr;
    target= pointer_widget; pointer_widget= widget ();
    type= "leave"; break;
  case WM_LBUTTONDOWN: type= "press-left";   button= 0; down= true; break;
  case WM_LBUTTONUP:   type= "release-left"; button= 0; break;
  case WM_MBUTTONDOWN: type= "press-middle";   button= 1; down= true; break;
  case WM_MBUTTONUP:   type= "release-middle"; button= 1; break;
  case WM_RBUTTONDOWN: type= "press-right";   button= 2; down= true; break;
  case WM_RBUTTONUP:   type= "release-right"; button= 2; break;
  case WM_CONTEXTMENU: type= "press-right"; break;
  default: return;
  }
  if (button >= 0 && !down) {
    // XAML can move a pointer onto the editor with a released button after
    // closing a flyout. Only the widget that received its press owns the up.
    target= win->pressed[button];
    win->pressed[button]= widget ();
  }
  auto node= winui_rep (target);
  if (!node || node->host != win) return;
  if (down) win->pressed[button]= target;
  if (down || message == WM_CONTEXTMENU) {
    auto canvas= dynamic_cast<simple_widget_rep*> (target.rep);
    if (canvas && canvas->is_editor_widget ()) win->set_keyboard_focus (target,true);
  }
  if (is_attached (target)) send_mouse (target,type,x,y,mods,now);
}

#endif
