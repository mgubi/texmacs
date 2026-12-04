
/******************************************************************************
* MODULE     : editor_host.cpp
* DESCRIPTION: the host of the editor when no application sets one
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "editor_host.hpp"

editor_rep* editor_host_rep::current_editor () { return NULL; }
editor_rep* editor_host_rep::passive_editor (url name) {
  (void) name; return NULL; }
void editor_host_rep::focus_on_editor (editor_rep* ed) { (void) ed; }

bool
editor_host_rep::kbd_get_command (string s, string& help, command& cmd) {
  (void) s; (void) help; (void) cmd; return false; }
string
editor_host_rep::kbd_post_rewrite (string l, bool var_flag) {
  (void) var_flag; return l; }
tree
editor_host_rep::kbd_system_rewrite (string l) { return l; }
void
editor_host_rep::get_keycomb (string& s, int& status,
                              command& cmd, string& sh, string& help) {
  (void) cmd; status= 0; sh= s; help= ""; }

url  editor_host_rep::editor_window (editor_rep* ed) {
  (void) ed; return url_none (); }
void editor_host_rep::menu_main (editor_rep* ed, string menu) {
  (void) ed; (void) menu; }
void editor_host_rep::menu_icons (editor_rep* ed, int which, string menu) {
  (void) ed; (void) which; (void) menu; }
void editor_host_rep::side_tools (editor_rep* ed, int which, string menu) {
  (void) ed; (void) which; (void) menu; }
void editor_host_rep::bottom_tools (editor_rep* ed, int which, string menu) {
  (void) ed; (void) which; (void) menu; }
void editor_host_rep::popup_menu (editor_rep* ed, string menu, SI x, SI y) {
  (void) ed; (void) menu; (void) x; (void) y; }
void editor_host_rep::close_popup_menu (editor_rep* ed) { (void) ed; }
void editor_host_rep::set_left_footer (editor_rep* ed, string s) {
  (void) ed; (void) s; }
void editor_host_rep::set_right_footer (editor_rep* ed, string s) {
  (void) ed; (void) s; }
void editor_host_rep::get_visible (editor_rep* ed,
                                   SI& x1, SI& y1, SI& x2, SI& y2) {
  (void) ed; x1= y1= x2= y2= 0; }
void editor_host_rep::scroll_where (editor_rep* ed, SI& x, SI& y) {
  (void) ed; x= y= 0; }
void editor_host_rep::scroll_to (editor_rep* ed, SI x, SI y) {
  (void) ed; (void) x; (void) y; }
void editor_host_rep::set_extents (editor_rep* ed,
                                   SI x1, SI y1, SI x2, SI y2) {
  (void) ed; (void) x1; (void) y1; (void) x2; (void) y2; }

bool   editor_host_rep::has_current_window () { return false; }
void   editor_host_rep::windows_delayed_refresh (int ms) { (void) ms; }
bool   editor_host_rep::in_full_screen_mode () { return false; }
void   editor_host_rep::set_scrollbars (int sb) { (void) sb; }
void   editor_host_rep::show_header (bool flag) { (void) flag; }
void   editor_host_rep::show_footer (bool flag) { (void) flag; }
double editor_host_rep::get_default_zoom_factor () { return 1.0; }

void editor_host_rep::broadcast (string msg) { (void) msg; }
tree editor_host_rep::compile_bibliography (url doc, tree bib_t, string bib,
                                            string style, string fname,
                                            string& error, bool& from_bib) {
  (void) doc; (void) bib_t; (void) bib; (void) style; (void) fname;
  error= "Could not find bibliography file"; from_bib= false;
  return tree (); }

static editor_host_rep  the_default_host;
static editor_host_rep* the_host= &the_default_host;

editor_host_rep* editor_host () { return the_host; }

void
set_editor_host (editor_host_rep* host) {
  the_host= (host == NULL? &the_default_host: host);
}
