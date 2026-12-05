/******************************************************************************
* Windows shell drop data delivered to the editor widget without a desktop.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_drop.hpp"
#include <shlobj.h>
#include "winui_gui.hpp"
#include "Windows64/windows64_encoding.hpp"
#include "boot.hpp"
#include "analyze.hpp"
#include "converter.hpp"
#include "message.hpp"
#include <cstdio>

extern hashmap<int,tree> payloads;

class drop_capture: public widget_rep {
public:
  tree data;
  int ticket= 0;
  SI x= 0, y= 0;
  void send (slot s, blackbox val) override {
    if (s != SLOT_MOUSE) return;
    auto m= open_box<quintuple<string,SI,SI,int,time_t>> (val);
    if (m.x1 != "drop") return;
    x= m.x2; y= m.x3; ticket= m.x4;
    data= payloads[ticket];
  }
};

int
main () {
  headless_mode= true;
  winui_gui_rep gui;
  auto capture= tm_new<drop_capture> ();
  widget target (capture);
  winui_window_rep window (target, &gui, "test", false, 0,0,0,0,0,0);
  window.attached= true;
  window.dpi= 144;

  const std::wstring doc= L"C:\\notes;2026\\$draft\\résumé 中文.tm";
  const std::wstring image= L"\\\\server\\pictures\\$literal; x\\résumé 中文.PDF";
  const std::wstring network_doc= L"\\\\server\\share\\$draft;notes\\résumé 中文.tm";
  std::wstring names= doc + wchar_t (0) + image + wchar_t (0) + network_doc + wchar_t (0);
  size_t bytes= (names.size ()+1)*sizeof (wchar_t);
  HGLOBAL handle= GlobalAlloc (GHND, sizeof (DROPFILES)+bytes);
  auto drop= static_cast<DROPFILES*> (GlobalLock (handle));
  if (!drop) return 1;
  drop->pFiles= sizeof (DROPFILES);
  drop->pt= {60,30};
  drop->fWide= TRUE;
  memcpy (drop+1, names.c_str (), bytes);
  GlobalUnlock (handle);
  gui.dispatch (&window, nullptr, WM_DROPFILES, reinterpret_cast<WPARAM> (handle), 0);
  window.attached= false;

  tree data= capture->data;
  bool ok= capture->x == 40*PIXEL && capture->y == -20*PIXEL &&
           capture->ticket && !payloads->contains (capture->ticket) &&
           is_func (data, CONCAT, 5) && is_atomic (data[0]) && data[1] == " " &&
           cork_to_utf8 (data[0]->label) == texmacs_wide_to_utf8 (doc) &&
           is_func (data[2], IMAGE, 5) && data[3] == " " && is_atomic (data[4]);
  if (ok) {
    // Reparse the image label as the typesetter does when a document is opened.
    url parsed= url_unix (cork_to_utf8 (data[2][0]->label));
    string network_name= cork_to_utf8 (data[4]->label);
    ok= as_system_string (reroot (parsed, "default")) == texmacs_wide_to_utf8 (image) &&
        starts (network_name, "//") &&
        as_system_string (url_system_literal (network_name)) == texmacs_wide_to_utf8 (network_doc);
  }
  if (!ok) { std::fputs ("Explorer file drop did not round-trip\n", stderr); return 1; }
  std::puts ("Explorer drop document, image, coordinates and ticket passed");
  return 0;
}
