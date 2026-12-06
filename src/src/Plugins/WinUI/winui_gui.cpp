/******************************************************************************
* MODULE     : winui_gui.cpp
* DESCRIPTION: the main loop, the events and the clipboard of the WinUI port
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*
******************************************************************************/

#include "config.h"

#if defined (WINUI_TEXMACS)

#include "winui_gui.hpp"
#include "winui_drop.hpp"
#include "winui_menu_model.hpp"
#include "winui_widget.hpp"
#include <imm.h>
#include "winui_offscreen.hpp"
#include "gui.hpp"
#include "message.hpp"
#include "iterator.hpp"
#include "tm_link.hpp"
#include "scheme.hpp"
#include "convert.hpp"
#include "analyze.hpp"
#include "windows64_encoding.hpp"
#include "editor.hpp"
#include "new_view.hpp"
#include "file.hpp"
#include "winui_texmacs.hpp"
#include <climits>
#include <cstring>

winui_gui_rep* the_winui_gui= NULL;
extern bool headless_mode;

winui_gui_rep::winui_gui_rep ():
  interpose (NULL), interrupted (false), interrupt_time (0),
  focus_window (NULL), mouse_window (NULL), needing_update (true),
  balloon_x (0), balloon_y (0), balloon_due (0), clipboard_owner (NULL),
  selection_tree ("none"), selection_string ("")
{
  if (!headless_mode)
    clipboard_owner= CreateWindowExW (0, L"STATIC", NULL, 0, 0, 0, 0, 0,
                                      HWND_MESSAGE, NULL, NULL, NULL);
  the_winui_gui= this;
}

winui_gui_rep::~winui_gui_rep () {
  if (clipboard_owner) DestroyWindow (clipboard_owner);
  the_winui_gui= NULL;
}

void
winui_gui_rep::delayed_message (int id, widget wid, string message, time_t delay) {
  alarms.emplace (texmacs_time () + delay, alarm {id, wid, message});
  need_update ();
}

void
winui_gui_rep::event_loop () {
  do {
    // Drain a bounded batch, then apply edits and repaint once.  The timeout
    // gives idle Scheme commands, pipes and animations a turn without input.
    MSG msg;
    for (int i= 0; i < 100 && PeekMessageW (&msg, NULL, 0, 0, PM_REMOVE); ++i) {
      if (msg.message == WM_QUIT) return;
      if ((msg.message >= WM_KEYFIRST && msg.message <= WM_KEYLAST) ||
          (msg.message >= WM_MOUSEFIRST && msg.message <= WM_MOUSELAST))
        dismiss_balloon ();
      // The focused Win32 text editor owns its context shortcut, including
      // the key-up. The XAML island handles keys targeted at native controls.
      bool editor_context= focus_window &&
        (msg.hwnd == focus_window->text_input || msg.hwnd == focus_window->hwnd) &&
        (msg.message == WM_KEYDOWN || msg.message == WM_KEYUP ||
         msg.message == WM_SYSKEYDOWN || msg.message == WM_SYSKEYUP) &&
        (msg.wParam == VK_APPS || (msg.wParam == VK_F10 &&
          (GetKeyState (VK_SHIFT) < 0 || focus_window->context_key == VK_F10)));
      if (winui_surface::pretranslate (msg, editor_context)) continue;
      TranslateMessage (&msg);
      DispatchMessageW (&msg);
    }
    needing_update= false;
    interrupted= false;
    interrupt_time= texmacs_time () + 50;
    time_t now= texmacs_time ();
    // Remove due messages before delivery.  A handler may enqueue another
    // alarm or close the window of the next alarm.
    auto end= alarms.upper_bound (now);
    std::multimap<time_t, alarm> due (alarms.begin (), end);
    alarms.erase (alarms.begin (), end);
    for (auto const& item: due) {
      auto const& pending= item.second;
      if (winui_windows->contains (pending.id) &&
          get_identifier (pending.wid) == pending.id)
        send_delayed_message (pending.wid, pending.message, item.first);
    }

    if (!is_nil (balloon) && !balloon_owner && is_nil (balloon_window) && now >= balloon_due) {
      auto tip= winui_rep (balloon);
      auto data= tip ? tip->menu_info : nullptr;
      auto owner= mouse_window ? mouse_window : focus_window;
      if (owner && owner->hwnd && data && data->text != "") {
        balloon_owner= owner->id;
        owner->page.show_tooltip (texmacs_utf8_to_wide (cork_to_utf8 (data->text)));
      }
      else {
        balloon_window= popup_window_widget (balloon, "Balloon");
        set_position (balloon_window, balloon_x, balloon_y);
        set_visibility (balloon_window, true);
      }
    }

    // Resizing an editor invalidates its typeset tree. Give the server the
    // final canvas dimensions before it applies changes to all attached views.
    array<int> windows;
    for (iterator<int> it= iterate (winui_windows); it->busy (); ) windows << it->next ();
    for (int i=0; i<N(windows); ++i) if (winui_windows->contains (windows[i])) {
      auto win= winui_windows[windows[i]];
      win->layout ();
      if (winui_windows->contains (windows[i])) win->canvas_resized= false;
    }
    if (interpose) interpose ();

    array<int> dirty;
    for (iterator<int> it= iterate (winui_windows); it->busy (); ) {
      int id= it->next ();
      if (winui_windows[id]->is_invalid ()) dirty << id;
    }
    for (int i= 0; i < N(dirty); ++i)
      if (winui_windows->contains (dirty[i])) winui_windows[dirty[i]]->repaint ();

    if (nr_windows == 0 && number_of_servers () == 0) break;
    time_t delay= needing_update? 0: 40;
    now= texmacs_time ();
    if (!alarms.empty ()) delay= min (delay, max ((time_t) 0, alarms.begin ()->first - now));
    if (!is_nil (balloon) && !balloon_owner && is_nil (balloon_window))
      delay= min (delay, max ((time_t) 0, balloon_due - now));
    if (delay > 0)
      MsgWaitForMultipleObjectsEx (0, NULL, (DWORD) delay, QS_ALLINPUT,
                                   MWMO_INPUTAVAILABLE);
  } while (true);
}

void
winui_gui_rep::need_update () {
  needing_update= true;
}

bool
winui_gui_rep::check_event (int type) {
  MSG msg;
  if (type == ANY_EVENT)
    return PeekMessageW (&msg, NULL, WM_KEYFIRST, WM_KEYLAST, PM_NOREMOVE) ||
           PeekMessageW (&msg, NULL, WM_MOUSEFIRST, WM_MOUSELAST, PM_NOREMOVE);
  if (type == INTERRUPTED_EVENT) return interrupted;
  if (type == INTERRUPT_EVENT) {
    if (!interrupted && texmacs_time () >= interrupt_time) {
      interrupt_time= texmacs_time () + 50;
      interrupted= PeekMessageW (&msg, NULL, WM_KEYDOWN, WM_KEYDOWN, PM_NOREMOVE) ||
                   PeekMessageW (&msg, NULL, WM_LBUTTONDOWN, WM_LBUTTONDOWN, PM_NOREMOVE);
    }
    return interrupted;
  }
  bool motion= PeekMessageW (&msg, NULL, WM_MOUSEMOVE, WM_MOUSEMOVE, PM_NOREMOVE);
  if (type == MOTION_EVENT) return motion;
  bool drag= motion && (msg.wParam & (MK_LBUTTON | MK_MBUTTON | MK_RBUTTON));
  if (type == DRAG_EVENT) return drag;
  if (type == MENU_EVENT)
    return drag || PeekMessageW (&msg, NULL, WM_LBUTTONUP, WM_LBUTTONUP, PM_NOREMOVE) ||
                   PeekMessageW (&msg, NULL, WM_RBUTTONUP, WM_RBUTTONUP, PM_NOREMOVE);
  return false;
}

/******************************************************************************
* Clipboard
******************************************************************************/

static bool
open_clipboard (HWND owner) {
  for (int i= 0; i < 5; ++i) {
    if (OpenClipboard (owner)) return true;
    Sleep (5);
  }
  return false;
}

static UINT
texmacs_format () {
  static UINT cf= RegisterClipboardFormatW (L"application/x-texmacs-clipboard");
  return cf;
}

static UINT
html_format () {
  static UINT cf= RegisterClipboardFormatW (L"HTML Format");
  return cf;
}

static bool
publish (UINT format, const void* data, size_t size) {
  if (!format) return false;
  HGLOBAL mem= GlobalAlloc (GMEM_MOVEABLE, size);
  if (!mem) return false;
  void* p= GlobalLock (mem);
  if (p) {
    memcpy (p, data, size);
    GlobalUnlock (mem);
    if (SetClipboardData (format, mem)) return true;
  }
  GlobalFree (mem);
  return false;
}

bool
winui_put_graphics_on_clipboard (url file) {
  if (!the_winui_gui || !the_winui_gui->clipboard_owner) return false;
  string ext= locase_all (suffix (file)), data;
  UINT format= 0;
  if (ext == "svg") format= RegisterClipboardFormatW (L"image/svg+xml");
  else if (ext == "pdf") format= RegisterClipboardFormatW (L"application/pdf");
  else if (ext == "eps" || ext == "ps")
    format= RegisterClipboardFormatW (L"application/postscript");
  else if (ext == "png") format= RegisterClipboardFormatW (L"PNG");
  if (format && (load_string (file, data, false) || !N(data))) return false;

  string dib;
  if (!format || ext == "png") {
    // CF_DIBV5 is understood by Windows drawing and office applications,
    // including those which cannot consume the registered PNG format.
    winui_imaging imaging;
    winrt::com_ptr<IWICBitmapDecoder> decoder;
    winrt::com_ptr<IWICBitmapFrameDecode> frame;
    winrt::com_ptr<IWICBitmapSource> pixels;
    auto path= texmacs_utf8_to_wide (concretize (file));
    UINT w= 0, h= 0;
    if (!imaging.factory || FAILED (imaging.factory->CreateDecoderFromFilename (
          path.c_str (), NULL, GENERIC_READ, WICDecodeMetadataCacheOnLoad, decoder.put ())) ||
        FAILED (decoder->GetFrame (0, frame.put ())) ||
        FAILED (WICConvertBitmapSource (GUID_WICPixelFormat32bppBGRA, frame.get (), pixels.put ())) ||
        FAILED (pixels->GetSize (&w, &h)) || !w || !h ||
        w > (INT_MAX - sizeof (BITMAPV5HEADER)) / 4 / h) return false;
    BITMAPV5HEADER header {};
    header.bV5Size= sizeof (header);
    header.bV5Width= (LONG) w;
    header.bV5Height= -(LONG) h; // WIC's first scan line is at the top
    header.bV5Planes= 1;
    header.bV5BitCount= 32;
    header.bV5Compression= BI_BITFIELDS;
    header.bV5SizeImage= 4*w*h;
    header.bV5RedMask= 0x00ff0000;
    header.bV5GreenMask= 0x0000ff00;
    header.bV5BlueMask= 0x000000ff;
    header.bV5AlphaMask= 0xff000000;
    header.bV5CSType= LCS_sRGB;
    dib= string ((int) (sizeof (header) + header.bV5SizeImage));
    memcpy (&dib[0], &header, sizeof (header));
    if (FAILED (pixels->CopyPixels (NULL, 4*w, header.bV5SizeImage,
                                    (BYTE*) &dib[sizeof (header)]))) return false;
  }
  if (!open_clipboard (the_winui_gui->clipboard_owner)) return false;
  bool ok= false;
  if (EmptyClipboard ()) {
    if (N(data)) ok= publish (format, &data[0], N(data));
    if (N(dib)) ok= publish (CF_DIBV5, &dib[0], N(dib)) || ok;
  }
  CloseClipboard ();
  return ok;
}

static string
html_payload (string fragment) {
  string prefix= "<html><body><!--StartFragment-->";
  string suffix= "<!--EndFragment--></body></html>";
  const char* fmt= "Version:1.0\r\nStartHTML:%010d\r\nEndHTML:%010d\r\n"
                   "StartFragment:%010d\r\nEndFragment:%010d\r\n";
  char header[180];
  int start= snprintf (header, sizeof (header), fmt, 0, 0, 0, 0);
  if (N(fragment) > INT_MAX - start - N(prefix) - N(suffix)) return "";
  int first= start + N(prefix), last= first + N(fragment);
  snprintf (header, sizeof (header), fmt, start, last + N(suffix), first, last);
  return string (header) * prefix * fragment * suffix;
}

bool
winui_gui_rep::set_selection (string key, tree t, string s, string sv,
                              string sh, string format) {
  if (key == "primary" && clipboard_owner) {
    if (!open_clipboard (clipboard_owner)) return false;
    bool ok= EmptyClipboard () != FALSE;
    if (ok) {
      std::wstring plain= texmacs_utf8_to_wide (format == "default"? sv: s);
      ok= publish (CF_UNICODETEXT, plain.c_str (), (plain.size () + 1) * sizeof (wchar_t));
      if (format == "default")
        ok= publish (texmacs_format (), (c_string) s, N(s) + 1) || ok;
      string html= format == "html"? s: sh;
      if (N(html)) {
        string wire= html_payload (html);
        if (N(wire)) ok= publish (html_format (), (c_string) wire, N(wire) + 1) || ok;
      }
    }
    CloseClipboard ();
    if (!ok) return false;
  }
  selection_tree (key)= copy (t);
  selection_string (key)= copy (s);
  return true;
}

static bool
read_text (UINT format, string& result) {
  HANDLE mem= format? GetClipboardData (format): NULL;
  if (!mem) return false;
  size_t size= GlobalSize (mem);
  if (size == 0 || size > INT_MAX) return false;
  const char* p= (const char*) GlobalLock (mem);
  if (!p) return false;
  if (format == CF_UNICODETEXT) {
    const wchar_t* w= (const wchar_t*) p;
    size_t n= wcsnlen (w, size / sizeof (wchar_t));
    result= texmacs_wide_to_utf8 (std::wstring (w, n));
  }
  else result= string (p, (int) strnlen (p, size));
  GlobalUnlock (mem);
  return true;
}

static int
html_offset (string text, string key) {
  int i= search_forwards (key, text);
  if (i < 0) return -1;
  i += N(key);
  while (i < N(text) && text[i] == ' ') ++i;
  if (i >= N(text) || !is_digit (text[i])) return -1;
  int value= 0;
  while (i < N(text) && is_digit (text[i])) {
    int digit= text[i++] - '0';
    if (value > (INT_MAX - digit) / 10) return -1;
    value= value * 10 + digit;
  }
  return value;
}

static string
html_fragment (string text) {
  int first= html_offset (text, "StartFragment:");
  int last= html_offset (text, "EndFragment:");
  if (first >= 0 && first <= last && last <= N(text)) return text (first, last);
  string marker= "<!--StartFragment-->";
  first= search_forwards (marker, text);
  last= search_forwards ("<!--EndFragment-->", text);
  if (first >= 0 && first + N(marker) <= last) return text (first + N(marker), last);
  first= html_offset (text, "StartHTML:");
  last= html_offset (text, "EndHTML:");
  if (first >= 0 && first <= last && last <= N(text)) return text (first, last);
  return text;
}

// Windows also synthesizes CF_BITMAP for packed DIB clipboard formats.
// Prefer an encoded PNG when offered, preserving its alpha channel.
static bool
read_picture (string& png, UINT& width, UINT& height) {
  UINT cf_png= RegisterClipboardFormatW (L"PNG");
  bool have_png= cf_png && IsClipboardFormatAvailable (cf_png);
  if (!have_png && !IsClipboardFormatAvailable (CF_BITMAP)) return false;
  winui_imaging imaging;
  if (!imaging.factory) return false;
  winrt::com_ptr<IWICBitmapSource> source;
  winrt::com_ptr<IStream> input;
  if (have_png) {
    HANDLE mem= GetClipboardData (cf_png);
    winrt::com_ptr<IWICBitmapDecoder> decoder;
    winrt::com_ptr<IWICBitmapFrameDecode> frame;
    if (mem && SUCCEEDED (CreateStreamOnHGlobal (mem, FALSE, input.put ())) &&
        SUCCEEDED (imaging.factory->CreateDecoderFromStream (
          input.get (), NULL, WICDecodeMetadataCacheOnLoad, decoder.put ())) &&
        SUCCEEDED (decoder->GetFrame (0, frame.put ())))
      source= frame.as<IWICBitmapSource> ();
  }
  if (!source) {
    HBITMAP bitmap= (HBITMAP) GetClipboardData (CF_BITMAP);
    winrt::com_ptr<IWICBitmap> dib;
    if (!bitmap || FAILED (imaging.factory->CreateBitmapFromHBITMAP (
          bitmap, NULL, WICBitmapIgnoreAlpha, dib.put ()))) return false;
    source= dib.as<IWICBitmapSource> ();
  }
  winrt::com_ptr<IStream> stream;
  if (FAILED (source->GetSize (&width, &height)) ||
      FAILED (CreateStreamOnHGlobal (NULL, TRUE, stream.put ())) ||
      !winui_encode_png (imaging.factory.get (), source.get (), stream.get ()))
    return false;
  STATSTG stat {};
  HGLOBAL mem;
  if (FAILED (stream->Stat (&stat, STATFLAG_NONAME)) ||
      stat.cbSize.QuadPart == 0 || stat.cbSize.QuadPart > INT_MAX ||
      FAILED (GetHGlobalFromStream (stream.get (), &mem))) return false;
  const char* bytes= (const char*) GlobalLock (mem);
  if (!bytes) return false;
  png= string (bytes, (int) stat.cbSize.QuadPart);
  GlobalUnlock (mem);
  return true;
}

bool
winui_gui_rep::get_selection (string key, tree& t, string& s, string format) {
  bool direct= key == "extern";
  if (direct) key= "primary";
  t= "none";
  s= "";
  bool local= key != "primary" || !clipboard_owner;
  if (!local) {
    if (!open_clipboard (clipboard_owner)) return false;
    local= !direct && GetClipboardOwner () == clipboard_owner &&
           IsClipboardFormatAvailable (texmacs_format ());
    if (local) CloseClipboard ();
  }
  if (local) {
    if (!selection_tree->contains (key)) return false;
    t= copy (selection_tree[key]);
    s= copy (selection_string[key]);
    return true;
  }

  string kind;
  bool found= false;
  UINT width= 0, height= 0;
  if (format == "default" && read_text (texmacs_format (), s)) {
    kind= "texmacs-snippet";
    found= true;
  }
  else if (format == "default" && read_picture (s, width, height)) {
    kind= "picture";
    found= true;
  }
  else if ((format == "default" || format == "html") && read_text (html_format (), s)) {
    s= html_fragment (s);
    kind= "html-snippet";
    found= true;
  }
  else if (read_text (CF_UNICODETEXT, s)) {
    kind= "verbatim-snippet";
    found= true;
  }
  CloseClipboard ();
  if (!found) return false;
  if (kind == "picture") {
    string w, h;
    winui_image_dimensions ((int) width, (int) height, w, h);
    tree img (IMAGE, tuple (tree (RAW_DATA, s), "png"), w, h, "", "");
    s= as_string (call ("convert", img, "texmacs-tree", "texmacs-snippet"));
  }
  else if (!direct && format == "default" && kind != "texmacs-snippet") {
    s= as_string (call ("convert", s, kind, "texmacs-snippet"));
    if (kind == "html-snippet") {
      tree doc= as_tree (call ("convert", s, "texmacs-snippet", "texmacs-tree"));
      s= as_string (call ("convert", default_with_simplify (doc),
                          "texmacs-tree", "texmacs-snippet"));
    }
  }
  t= tuple ("extern", s);
  return true;
}

void
winui_gui_rep::clear_selection (string key) {
  selection_tree->reset (key);
  selection_string->reset (key);
  if (key == "primary" && clipboard_owner && open_clipboard (clipboard_owner)) {
    if (GetClipboardOwner () == clipboard_owner) EmptyClipboard ();
    CloseClipboard ();
  }
}

/******************************************************************************
* Widgets and screen geometry
******************************************************************************/

void
winui_image_dimensions (int width, int height, string& w, string& h) {
  w= "1par";
  h= "";
  if (width <= 0 || height <= 0 || is_none (get_current_view_safe ())) return;
  auto ed= get_current_editor ();
  SI pt= ed->as_length ("1pt"), par= ed->as_length ("1par");
  if (pt > 0 && width <= par / pt) {
    w= as_string (width) * "pt";
    h= as_string (height) * "pt";
  }
}

void
winui_gui_rep::show_wait_indicator (widget base, string message, string arg) {
  if (is_nil (base)) return;
  auto win= (winui_window_rep*) get_window (get_identifier (base));
  if (!win || !win->hwnd) return;
  if (message != "" && arg != "") message= message * " " * arg * "...";
  win->page.show_progress (texmacs_utf8_to_wide (cork_to_utf8 (message)));
}

void
winui_gui_rep::show_help_balloon (widget wid, SI x, SI y) {
  dismiss_balloon ();
  balloon= wid;
  balloon_x= x;
  balloon_y= y;
  balloon_due= texmacs_time () + 666;
}

void
winui_gui_rep::dismiss_balloon () {
  if (balloon_owner && winui_windows->contains (balloon_owner))
    winui_windows[balloon_owner]->page.show_tooltip (L"");
  balloon_owner= 0;
  if (!is_nil (balloon_window)) {
    destroy_window_widget (balloon_window);
    balloon_window= widget ();
  }
  balloon= widget ();
}

void
winui_gui_rep::get_extents (SI& width, SI& height) {
  if (headless_mode) {
    width= 800 * PIXEL;
    height= 600 * PIXEL;
    return;
  }
  UINT dpi= GetDpiForSystem ();
  width= (SI) ((double) GetSystemMetrics (SM_CXSCREEN) * PIXEL * 96 / dpi);
  height= (SI) ((double) GetSystemMetrics (SM_CYSCREEN) * PIXEL * 96 / dpi);
}

void
winui_gui_rep::get_max_size (SI& width, SI& height) {
  get_extents (width, height);
}

/******************************************************************************
* The events of the system
******************************************************************************/

LRESULT
winui_gui_rep::dispatch (winui_window_rep* win, HWND hwnd, UINT message,
                         WPARAM wparam, LPARAM lparam) {
  switch (message) {
  case WM_SIZE:
    if (wparam != SIZE_MINIMIZED)
      win->on_resize (LOWORD (lparam), HIWORD (lparam));
    return 0;
  case WM_DPICHANGED: {
    win->dpi= LOWORD (wparam);
    RECT* rect= reinterpret_cast<RECT*> (lparam);
    SetWindowPos (hwnd, nullptr, rect->left, rect->top, rect->right-rect->left,
                  rect->bottom-rect->top, SWP_NOZORDER | SWP_NOACTIVATE);
  }
  [[fallthrough]];
  case winui_surface::chrome_size_changed: {
    RECT client;
    if (GetClientRect (hwnd, &client)) win->on_resize (client.right, client.bottom);
    return 0;
  }
  case WM_GETMINMAXINFO:
    win->on_minmax (*reinterpret_cast<MINMAXINFO*> (lparam));
    return 0;
  case WM_MOVE:
    win->on_move ();
    return 0;
  case WM_PAINT: {
    PAINTSTRUCT ps;
    BeginPaint (hwnd, &ps);
    EndPaint (hwnd, &ps);
    win->invalidate (0, -win->win_h, win->win_w, 0);
    return 0;
  }
  case WM_ERASEBKGND:
    return 1;
  case WM_CONTEXTMENU:
    if ((HWND) wparam == hwnd || (HWND) wparam == win->text_input) {
      win->on_context_menu (lparam);
      return 0;
    }
    break;
  case WM_SETFOCUS:
    // A dismissing XAML flyout can activate its host before focus settles.
    // Its Closed handler returns focus to the editor after that handoff.
    if (win->page.context_menu_owns_focus ()) return 0;
    if (win->text_input) { SetFocus (win->text_input); return 0; }
    focus_window= win;
    win->on_focus (true);
    return 0;
  case WM_KILLFOCUS:
    if (win->text_input && (HWND) wparam == win->text_input) return 0;
    if (focus_window == win) focus_window= nullptr;
    win->on_focus (false);
    return 0;
  case WM_KEYDOWN: case WM_SYSKEYDOWN:
    if (win->on_key ((UINT) wparam, lparam)) return 0;
    break;
  case WM_KEYUP: case WM_SYSKEYUP:
    if (win->on_key_up ((UINT) wparam)) return 0;
    break;
  case WM_UNICHAR:
    if (wparam == UNICODE_NOCHAR) return TRUE;
    win->on_char ((unsigned int) wparam);
    return 0;
  case WM_IME_STARTCOMPOSITION:
    win->composing= true;
    win->position_ime ();
    break;
  case WM_IME_NOTIFY:
    if (wparam == IMN_OPENCANDIDATE) win->position_ime ((DWORD) lparam);
    break;
  case WM_IME_ENDCOMPOSITION:
    win->composing= false;
    break;
  case WM_CHAR:
    // Ctrl shortcuts were handled on key down. AltGr is a text modifier.
    if ((GetKeyState (VK_CONTROL) & 0x8000) && !(GetKeyState (VK_RMENU) & 0x8000))
      return 0;
    {
      const int id= win->id;
      for (int n= max (1, (int) LOWORD (lparam)); n > 0; --n) {
        if (!winui_windows->contains (id)) break;
        win->on_char ((unsigned int) wparam);
      }
    }
    return 0;
  case WM_SYSCHAR:
    if (wparam != L' ') return 0;
    break;
  case WM_MOUSEMOVE: case WM_LBUTTONDOWN: case WM_LBUTTONUP:
  case WM_RBUTTONDOWN: case WM_RBUTTONUP: case WM_MBUTTONDOWN: case WM_MBUTTONUP:
  case WM_MOUSEWHEEL: case WM_MOUSEHWHEEL: case WM_MOUSELEAVE: {
    if (message == WM_LBUTTONDOWN && !win->popup && win->text_input &&
        GetFocus () != win->text_input)
      SetFocus (win->text_input);
    POINT pt= {(short) LOWORD (lparam), (short) HIWORD (lparam)};
    if (message == WM_MOUSELEAVE) GetCursorPos (&pt);
    win->on_mouse (message, wparam, pt);
    return 0;
  }
  case WM_CAPTURECHANGED:
    if (reinterpret_cast<HWND> (lparam) != hwnd) win->on_capture_lost ();
    return 0;
  case WM_DISPLAYCHANGE:
    win->geometry_monitor= nullptr;
    break;
  case WM_CANCELMODE:
    win->on_capture_lost ();
    break;
  case WM_MOUSEACTIVATE:
    if (win->popup) return MA_NOACTIVATE;
    break;
  case WM_SETCURSOR:
    if (LOWORD (lparam) == HTCLIENT && win->cursor) {
      SetCursor (win->cursor);
      return TRUE;
    }
    break;
  case WM_DROPFILES:
    winui_handle_drop (win, reinterpret_cast<HDROP> (wparam));
    return 0;
  case WM_CLOSE: {
    if (win->toolbar_owner_id && winui_windows->contains (win->toolbar_owner_id)) {
      winui_windows[win->toolbar_owner_id]->close_toolbar_tool ();
      return 0;
    }
    // The Scheme quit command can ask the user to save or cancel the close.
    // The widget owns the lifetime of the native window.
    widget target= win->w;
    send_destroy (target);
    return 0;
  }
  case WM_NCDESTROY:
    SetWindowLongPtrW (hwnd, GWLP_USERDATA, 0);
    win->hwnd= nullptr;
    if (focus_window == win) focus_window= nullptr;
    if (mouse_window == win) mouse_window= nullptr;
    break;
  }
  return DefWindowProcW (hwnd, message, wparam, lparam);
}

LRESULT CALLBACK
winui_window_proc (HWND hwnd, UINT message, WPARAM wparam, LPARAM lparam) {
  auto win= reinterpret_cast<winui_window_rep*> (
    GetWindowLongPtrW (hwnd, GWLP_USERDATA));
  if (message == WM_NCCREATE) {
    auto cs= reinterpret_cast<CREATESTRUCTW*> (lparam);
    win= static_cast<winui_window_rep*> (cs->lpCreateParams);
    win->hwnd= hwnd;
    SetWindowLongPtrW (hwnd, GWLP_USERDATA, reinterpret_cast<LONG_PTR> (win));
  }
  if (win && the_winui_gui)
    return the_winui_gui->dispatch (win, hwnd, message, wparam, lparam);
  return DefWindowProcW (hwnd, message, wparam, lparam);
}

#endif // WINUI_TEXMACS
