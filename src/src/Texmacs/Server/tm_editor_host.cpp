
/******************************************************************************
* MODULE     : tm_editor_host.cpp
* DESCRIPTION: the application as the host of its editors
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// What the editor asks of the application (Edit/editor_host.hpp): the
// keyboard tables of tm_config, the windows of the views, the footers and
// the bars. A call for the window of an editor is made with its view as
// the current one, as the editor did before (its macro SERVER).

#include "tm_server.hpp"
#include "tm_window.hpp"
#include "editor_host.hpp"
#include "canvas_widget.hpp"
#include "window.hpp"
#include "new_bibliography.hpp"

void box_broadcast (string msg);  // Texmacs/Window/tm_button.cpp

#ifdef TAUTEXMACS
// the page of Tau shows the menu, under the pointer (Tau/tau_hooks.cpp)
void tau_editor_popup (editor_rep* ed, string menu);
#endif

// the context menu of an editor, as a window of the GUI
static widget      popup_win;
static editor_rep* popup_editor= NULL;

static inline editor_rep*
as_rep (editor ed) {
  return is_nil (ed)? (editor_rep*) NULL: ed.operator-> ();
}

#define IN_VIEW(ed, cmd) {             \
  url temp= get_current_view_safe ();  \
  ::focus_on_editor (editor (ed));     \
  get_server () -> cmd;                \
  set_current_view (temp);             \
}

class tm_editor_host_rep: public editor_host_rep {
public:
  editor_rep* current_editor () {
    return as_rep (get_current_editor ()); }
  editor_rep* passive_editor (url name) {
    url vw= get_passive_view (name);
    if (is_none (vw)) return NULL;
    return as_rep (view_to_editor (vw)); }
  void focus_on_editor (editor_rep* ed) {
    ::focus_on_editor (editor (ed)); }

  bool kbd_get_command (string s, string& help, command& cmd) {
    return get_server () -> kbd_get_command (s, help, cmd); }
  string kbd_post_rewrite (string l, bool var_flag) {
    return get_server () -> kbd_post_rewrite (l, var_flag); }
  tree kbd_system_rewrite (string l) {
    return get_server () -> kbd_system_rewrite (l); }
  void get_keycomb (string& s, int& status,
                    command& cmd, string& sh, string& help) {
    get_server () -> get_keycomb (s, status, cmd, sh, help); }

  url editor_window (editor_rep* ed) {
    array<url> a= buffer_to_windows (ed->get_name ());
    return N(a) > 0? a[0]: url_none (); }
  void menu_main (editor_rep* ed, string menu) {
    IN_VIEW (ed, menu_main (menu)); }
  void menu_icons (editor_rep* ed, int which, string menu) {
    IN_VIEW (ed, menu_icons (which, menu)); }
  void side_tools (editor_rep* ed, int which, string menu) {
    IN_VIEW (ed, side_tools (which, menu)); }
  void bottom_tools (editor_rep* ed, int which, string menu) {
    IN_VIEW (ed, bottom_tools (which, menu)); }
  void popup_menu (editor_rep* ed, string menu, SI x, SI y) {
#ifdef TAUTEXMACS
    (void) x; (void) y;
    tau_editor_popup (ed, menu);
#else
    if (!is_nil (popup_win)) return;
    widget me= canvas_widget_of (ed);
    if (is_nil (me)) return;
    SI wx, wy;
    ed->canvas->window_position (wx, wy);
    widget wid;
    IN_VIEW (ed, menu_widget ("(vertical (link " * menu * "))", wid));
    widget popup_wid= ::popup_widget (wid);
    popup_win= ::popup_window_widget (popup_wid, "Popup menu");
    popup_editor= ed;
    SI ox, oy, sx, sy;
    ::get_position (me, ox, oy);
    ::get_scroll_position (me, sx, sy);
    ox -= sx; oy -= sy;
    set_position (popup_win, wx+ ox+ x, wy+ oy+ y);
    set_visibility (popup_win, true);
    send_keyboard_focus (me);
    send_mouse_grab (popup_wid, true);
#endif
  }
  void close_popup_menu (editor_rep* ed) {
    if (is_nil (popup_win) || ed != popup_editor) return;
    set_visibility (popup_win, false);
    destroy_window_widget (popup_win);
    popup_win= widget ();
    popup_editor= NULL; }
  void set_left_footer (editor_rep* ed, string s) {
    IN_VIEW (ed, set_left_footer (s)); }
  void set_right_footer (editor_rep* ed, string s) {
    IN_VIEW (ed, set_right_footer (s)); }
  void get_visible (editor_rep* ed, SI& x1, SI& y1, SI& x2, SI& y2) {
    IN_VIEW (ed, get_visible (x1, y1, x2, y2)); }
  void scroll_where (editor_rep* ed, SI& x, SI& y) {
    IN_VIEW (ed, scroll_where (x, y)); }
  void scroll_to (editor_rep* ed, SI x, SI y) {
    IN_VIEW (ed, scroll_to (x, y)); }
  void set_extents (editor_rep* ed, SI x1, SI y1, SI x2, SI y2) {
    IN_VIEW (ed, set_extents (x1, y1, x2, y2)); }

  bool has_current_window () {
    return ::has_current_window (); }
  void windows_delayed_refresh (int ms) {
    ::windows_delayed_refresh (ms); }
  bool in_full_screen_mode () {
    return get_server () -> in_full_screen_mode (); }
  void set_scrollbars (int sb) {
    get_server () -> set_scrollbars (sb); }
  void show_header (bool flag) {
    get_server () -> show_header (flag); }
  void show_footer (bool flag) {
    get_server () -> show_footer (flag); }
  double get_default_zoom_factor () {
    return get_server () -> get_default_zoom_factor (); }

  void broadcast (string msg) {
    box_broadcast (msg); }
  tree compile_bibliography (url doc, tree bib_t, string bib, string style,
                             string fname, string& error, bool& from_bib) {
    return ::compile_bibliography (doc, bib_t, bib, style, fname,
                                   error, from_bib); }
};

void
init_editor_host () {
  static tm_editor_host_rep host;
  set_editor_host (&host);
}
