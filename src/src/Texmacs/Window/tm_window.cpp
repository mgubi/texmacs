
/******************************************************************************
* MODULE     : tm_window.cpp
* DESCRIPTION: The views in dialogs, and what is left of the windows
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_window.hpp"
#include "tm_data.hpp"
#include "message.hpp"
#include "dictionary.hpp"
#include "merge_sort.hpp"
#include "iterator.hpp"
#include "boot.hpp"
#include "drd_std.hpp"
#include "patch.hpp"

int geometry_w= 800, geometry_h= 600;
int geometry_x= 0  , geometry_y= 0;

// The core has no windows (tm_window.hpp): a view is shown at a place, and
// the bars and the menus around it are of the page (tm_frame.cpp). What is
// here is the view in a dialog, which has a place of its own, and the
// functions of the windows which Scheme still calls.

double
get_doc_zoom_factor (tree doc) {
  // (embedded-document-zoom, kernel/texmacs/tm-fields.scm)
  return as_double (call ("embedded-document-zoom", object (doc)));
}

/******************************************************************************
* A view in a dialog: a document which is edited there (texmacs-input)
******************************************************************************/

// Which buffers are edited in dialogs, in which window, which view a field
// takes over, and what is done when the field or its window goes are kept
// in Scheme (embedded-open, embedded-view, embedded-close, window-end:
// kernel/texmacs/tm-registry.scm)

class close_embedded_command_rep: public command_rep {
  // The command keeps the name of the buffer and the place of its view,
  // not the view: the buffer may have been closed before the dialog (its
  // view is deleted then), or be shown by an embedded view made later with
  // the same name, which takes over its view (#775)
  url name;
  int place;     // the place of the view in the dialog
  url main_foc;  // the place of the view which was current at creation
public:
  close_embedded_command_rep (url n2, int place2, url foc2):
    name (n2), place (place2), main_foc (foc2) {}
  void apply () {
    // (run at a safe point, never during a collection: tau_stubs.cpp; it
    // does nothing when the window of the field ended it before)
    call ("embedded-close", object (name), object (place),
          object (main_foc)); }
  tm_ostream& print (tm_ostream& out) {
    return out << "<command close_embedded>"; }
};

url
embedded_name (url name) {
  static int nr= 0;
  if (!is_none (name)) return name;
  nr++;
  return url (string ("tmfs://aux/TeXmacs-input-" * as_string (nr)));
}

tree
enrich_embedded_document (tree body, tree style) {
  // the document around the content of a field or of a box of a dialog
  // (embedded-document, kernel/texmacs/tm-fields.scm)
  return as_tree (call ("embedded-document", object (body), object (style),
                        object (retina_zoom)));
}

// the history version of the editor of a field after its last build, or -1
// when the step on top is not the step of a build (#776)
static hashmap<string,int> field_built (-1);

static void
set_embedded_content (tm_view vw, url name, tree doc) {
  // A new content of a field made again is an edit which can be undone;
  // when nothing was typed since the former build (a field which shows
  // results), it joins the step of the former content instead of adding
  // one, so that the history does not pile up the contents (#776, as in
  // the other ports, where it is kept per opening of the field)
  string key= as_string (name);
  editor ed = vw->ed;
  if (!field_built->contains (key)) {
    // (a buffer made by Scheme before the field)
    set_buffer_tree (name, doc);
    ed->confirm_changes ();
    field_built (key)= ed->history_version ();
    return;
  }
  ed->confirm_changes ();
  bool   typed = (ed->history_version () != field_built [key]);
  double author= get_author ();
  set_author (ed->this_author ());
  if (typed) {
    // a new step, unless the content is the same; in that case the step on
    // top is still the typing, which a later build must not retract
    int v= ed->history_version ();
    set_buffer_tree (name, doc);
    ed->confirm_changes ();
    field_built (key)= (ed->history_version () != v)? ed->history_version (): -1;
  }
  else {
    bool had= (ed->undo_possibilities () > 0);
    if (had) ed->retract_change ();
    int v= ed->history_version ();
    set_buffer_tree (name, doc);
    ed->confirm_changes ();
    // (a field without history keeps none)
    if (!had) ed->clear_undo_history ();
    // the step on top is the step of this build, unless the new content
    // undid the retracted step: the step on top is then an older one
    field_built (key)= (!had || ed->history_version () != v)?
                       ed->history_version (): -1;
  }
  set_author (author);
}

widget
texmacs_input_widget (tree doc, tree style, url wname) {
  // the widget is the editor itself, which is a view as that of a pane
  // (Tau/tau_stubs.cpp); what is done when the dialog goes is kept with it
  doc= enrich_embedded_document (doc, style);
  url       base = get_master_buffer (get_current_buffer ());
  tm_view   curvw= concrete_view (get_current_view ());
  url       name = embedded_name (wname);
  bool      exists= contains (name, get_all_buffers ());
  if (!exists) create_buffer (name, doc);
  // the view of a widget made before with the same name (a texmacs-input
  // made again: an editor in a tool which is refreshed) is taken over, so
  // that its editor keeps its history, as the other ports do (there, the
  // view of an embedded editor is in no window, and get_passive_view gives
  // it); its former place goes with the former widget (close_embedded)
  url u= as_url (call ("embedded-view", object (name)));
  tm_view   vw   = concrete_view (u);
  if (exists) set_embedded_content (vw, name, doc);
  else field_built (as_string (name))= vw->ed->history_version ();
  int       place= new_place (true);
  double    zoom = retina_zoom * get_doc_zoom_factor (doc);
  if (zoom > 0.0) set_place_zoom (place, zoom);
  set_master_buffer (name, base);
  url temp= get_current_view_safe ();
  attach_view (place_url (place), u);
  set_current_view (temp);
  vw->ed->mvw= curvw;
  url main_foc= url_none ();
  if (curvw != NULL && curvw->place != 0) main_foc= place_url (curvw->place);
  call ("embedded-open", object (name), object (place), object (main_foc));
  command close_cmd= tm_new<close_embedded_command_rep> (name, place,
                                                         main_foc);
  return wrapped_widget (vw->cv, close_cmd);
}

/******************************************************************************
* Windows and the openings of embedded widgets (#776)
*
* In the other ports, a named texmacs-input has one editor per opening of
* the dialog or the tool which shows it (window_handle, the tool slots of a
* window), and the refreshables are made again in the opening in which they
* were made. The windows, their openings and the fields made in each are
* kept in Scheme (kernel/texmacs/tm-registry.scm): a window ends its fields
* when it is deleted or its build fails. The page shows the dialogs
* (kernel/gui/menu-serial.scm), and the windows made of a menu as dialogs;
* the others (a popup, a tooltip, the printer) only keep their fields.
* The core of Tau has no tool slots: a tool is in the current opening.
******************************************************************************/

int
embedded_opening () {
  return as_int (call ("opening-current"));
}

bool
embedded_opening_set (int op) {
  return as_bool (call ("opening-set", object (op)));
}

int
embedded_tool_opening (string tool) {
  (void) tool;
  return embedded_opening ();
}

void
embedded_opening_abort (int win) {
  call ("window-end", object (win));
}

int
window_handle () {
  return as_int (call ("window-handle-new"));
}

// A window made of a menu is shown by the page as a dialog (window-made,
// kernel/texmacs/tm-registry.scm), and @quit is run when the user closes it
void window_create (int win, widget wid, string name, command quit) {
  (void) wid;
  call ("window-made", object (win), object (name), command_object (quit)); }
void window_create_plain (int win, widget wid, string name) {
  (void) wid;
  call ("window-made", object (win), object (name)); }
void window_create_popup (int win, widget wid, string name) {
  (void) wid; (void) name;
  call ("window-made", object (win)); }
void window_create_tooltip (int win, widget wid, string name) {
  (void) wid; (void) name;
  call ("window-made", object (win)); }
void window_delete (int win) {
  call ("window-delete", object (win)); }
void window_show (int win) { (void) win; }
// (the page keeps nothing of a dialog it does not show: window-hide)
void window_hide (int win) { call ("window-hide", object (win)); }
void window_set_on_top (int win, bool flag) { (void) win; (void) flag; }
void window_set_size (int win, int w, int h) { (void) win; (void) w; (void) h; }
void window_set_position (int win, int x, int y) {
  (void) win; (void) x; (void) y; }

scheme_tree
window_get_size (int win) {
  (void) win;
  return tuple ("0", "0");
}

scheme_tree
window_get_position (int win) {
  (void) win;
  return tuple ("0", "0");
}

/******************************************************************************
* Refreshing
******************************************************************************/

static time_t refresh_time= 0;

void
windows_delayed_refresh (int ms) {
  refresh_time= texmacs_time () + ms;
}

void
windows_refresh (string kind) {
  // the parts of the interface of a given kind are described again
  // (refresh-now); "auto" is the turn of the menus, which the editors
  // look after themselves
  void tau_refresh (string kind);
  if (kind == "auto") {
    if (texmacs_time () < refresh_time) return;
    windows_delayed_refresh (1000000000);
  }
  else tau_refresh (kind);
}
