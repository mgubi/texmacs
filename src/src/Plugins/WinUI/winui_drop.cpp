/******************************************************************************
* Windows Explorer file drops, delivered as ordinary TeXmacs mouse events.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_drop.hpp"
#include "winui_window.hpp"
#include "winui_icons.hpp"
#include "winui_simple_widget.hpp"
#include "Windows64/windows64_encoding.hpp"
#include "converter.hpp"
#include "analyze.hpp"
#include "editor.hpp"
#include "message.hpp"
#include "tm_timer.hpp"
#include <climits>

// call_drop_event consumes these tickets synchronously on the editor thread.
hashmap<int,tree> payloads;

static tree
winui_drop_files (HDROP drop, SI paragraph_width_pt, url base) {
  tree doc (CONCAT);
  UINT count= DragQueryFileW (drop, 0xffffffff, nullptr, 0);
  for (UINT i= 0; i < count; ++i) {
    UINT n= DragQueryFileW (drop, i, nullptr, 0);
    if (!n || n >= INT_MAX) continue;
    std::wstring path (size_t (n)+1, L'\0');
    if (DragQueryFileW (drop, i, path.data (), n+1) != n) continue;
    path.resize (n);
    string name= texmacs_wide_to_utf8 (path);
    url u= url_system_literal (name);
    string ext= locase_all (suffix (u));
    // The shared Scheme drop handler recognizes //server/share as a local
    // document. Windows also accepts this spelling for a UNC path.
    tree item= utf8_to_cork (starts (name, "\\\\") ? replace (name, "\\", "/") : name);
    if (ext == "eps" || ext == "ps" || ext == "pdf" || ext == "svg" ||
        ext == "png" || ext == "jpg" || ext == "jpeg" || ext == "bmp" ||
        ext == "gif" || ext == "tif" || ext == "tiff") {
      string w, h;
      int iw, ih;
      if (ext != "pdf" && ext != "ps" && ext != "eps" &&
          winui_image_size (u, iw, ih, true)) {
        if (paragraph_width_pt > 0 && iw > paragraph_width_pt) w= "1par";
        else { w= as_string (iw) * "pt"; h= as_string (ih) * "pt"; }
      }
      // A local file URL survives reparsing by the typesetter, even with
      // a dollar-prefixed directory, a semicolon, non-ASCII or a UNC path.
      string image= as_standard_string (reroot (u, "file"));
      if (!is_none (base) && descends (u, head (base))) {
        string rel= as_unix_string (delta (base, u));
        if (relative (base, url_unix (rel)) == u) image= rel;
      }
      item= tree (IMAGE, utf8_to_cork (image), w, h, "", "");
    }
    if (N (doc)) doc << " ";
    doc << item;
  }
  return N (doc) == 1 ? doc[0] : doc;
}

void
winui_handle_drop (winui_window_rep* win, HDROP drop) {
  struct drop_owner {
    HDROP value;
    ~drop_owner () { DragFinish (value); }
  } owner {drop};
  POINT pt {};
  if (!win->attached || win->popup || !DragQueryPoint (drop, &pt)) return;
  int chrome= win->page.chrome_pixels ();
  if (pt.y < chrome) return;
  SI x= win->to_units (pt.x), y= -win->to_units (pt.y - chrome);
  widget target= win->at_point (x,y);
  if (is_nil (target)) return;
  SI width= 0;
  url base= url_none ();
  if (auto ed= dynamic_cast<editor_rep*> (target.rep)) {
    win->set_keyboard_focus (target,true);
    SI point= ed->as_length ("1pt");
    if (point > 0) width= ed->as_length ("1par") / point;
    base= ed->get_name ();
  }
  else if (winui_rep (target)) return;
  tree data= winui_drop_files (drop, width, base);
  if (is_func (data, CONCAT, 0)) return;
  static int serial= 0;
  serial= serial == INT_MAX ? 1 : serial + 1;
  int ticket= serial;
  payloads (ticket)= data;
  struct drop_ticket {
    int id;
    ~drop_ticket () { payloads->reset (id); }
  } pending {ticket};
  send_mouse (target, "drop", x, y, ticket, texmacs_time ());
}
