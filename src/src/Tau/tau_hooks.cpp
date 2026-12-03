
/******************************************************************************
* MODULE     : tau_hooks.cpp
* DESCRIPTION: What the core of Tau tells the interface
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The core has no windows (Texmacs/tm_window.hpp): a view is shown at a
* place, which is a number, and the bars around the views are of the page.
* What the editor and the windows of the core say of them (tm_frame.cpp,
* tm_window.cpp, new_view.cpp, edit_mouse.cpp) is given to Scheme
* (kernel/gui/tau-turn.scm), which tells the page at the end of the turn.
******************************************************************************/

#include "Tau/tau_core.hpp"
#include "editor.hpp"

// What is shown of the interface, and the footer, are decided by Scheme
// (kernel/gui/tau-turn.scm), which tells the page at the end of the turn
bool
tau_get_visible (string part) {
  return as_bool (call ("tau-get-visible", object (part)));
}

void
tau_set_visible (string part, bool flag) {
  call ("tau-set-visible", object (part), object (flag));
}

void
tau_fullscreen (bool on) {
  call ("tau-fullscreen", object (on));
}

void
tau_footer (string side, string text) {
  call ("tau-footer", object (side), object (text));
}

// A view is shown at a place, or not any more (attach_view and detach_view
// in Texmacs/Data/new_view.cpp). The page is told of the views of its
// panes; where a view in a dialog is, the description of the dialog says.
void
tau_view_shown (editor_rep* ed, int place, bool shown) {
  simple_widget_rep* v= dynamic_cast<simple_widget_rep*> (ed->canvas);
  if (v == NULL) return;
  v->shown= shown;
  // (and when it is no longer shown: the other side then sends it nothing)
  if (place > 0) tau_host_view (v->id, place, shown? "shown": "hidden");
}

void
tau_place_deleted (int place) {
  // (the page learns it from the state of the buffers and the places)
  (void) place;
}

// a menu, an icon bar or the tools of a window, described to the page:
// which is -1 for the menu bar, 0 to 3 for the icon bars, 10 and more for
// the side tools, 20 and more for the bottom tools (tm_window.cpp)
void
tau_chrome (int which, object menu) {
  call ("tau-chrome", object (which), menu);
}

// the context menu of a view: a part as the others, which the page shows
// under the pointer
void
tau_popup (string menu, int view) {
  call ("tau-popup", object (menu), object (view));
}

// the context menu of an editor (Texmacs/Server/tm_editor_host.cpp)
void
tau_editor_popup (editor_rep* ed, string menu) {
  simple_widget_rep* v= dynamic_cast<simple_widget_rep*> (ed->canvas);
  if (v != NULL) tau_popup (menu, v->id);
}

// The other side is gone (tau_native.cpp): the documents which are not
// saved are saved aside, as at the regular intervals of TeXmacs, and are
// proposed at the next start
void
tau_native_rescue () {
  static bool done= false;
  if (done) return;
  done= true;
  try {
    eval ("(catch #t (lambda () (tau-rescue)) (lambda args #f))");
  }
  catch (...) {}
}

// the parts of the interface of a given kind are described again
void
tau_refresh (string kind) {
  call ("tau-refresh", object (kind));
}

