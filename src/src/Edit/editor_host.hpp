
/******************************************************************************
* MODULE     : editor_host.hpp
* DESCRIPTION: what the editor asks of the application which holds it
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef EDITOR_HOST_H
#define EDITOR_HOST_H
#include "tree.hpp"
#include "url.hpp"
#include "command.hpp"

// The editor (layer L3, misc/tau/layers.txt) does not know the server, the
// windows nor the views of the application: it asks them through this
// interface, which the application (Texmacs/Server/tm_editor_host.cpp)
// implements and sets when it starts. Without it, the default does
// nothing: no keyboard tables, no window (docs/tau-design.md, stage F).

class editor_rep;

class editor_host_rep {
public:
  inline virtual ~editor_host_rep () {}

  // the editors
  virtual editor_rep* current_editor ();            // NULL when there is none
  virtual editor_rep* passive_editor (url name);    // of a buffer, maybe
                                                    // without a window
  virtual void focus_on_editor (editor_rep* ed);    // its view the current one
  // the keyboard tables (a hot path: in C++)
  virtual bool   kbd_get_command (string s, string& help, command& cmd);
  virtual string kbd_post_rewrite (string l, bool var_flag= true);
  virtual tree   kbd_system_rewrite (string l);
  virtual void   get_keycomb (string& s, int& status,
                              command& cmd, string& sh, string& help);

  // the window of an editor: each call is made with its view as the
  // current one
  virtual url  editor_window (editor_rep* ed);      // url_none () if none
  virtual void menu_main (editor_rep* ed, string menu);
  virtual void menu_icons (editor_rep* ed, int which, string menu);
  virtual void side_tools (editor_rep* ed, int which, string menu);
  virtual void bottom_tools (editor_rep* ed, int which, string menu);
  virtual void popup_menu (editor_rep* ed, string menu, SI x, SI y);
  virtual void close_popup_menu (editor_rep* ed);   // if it has one
  virtual void set_left_footer (editor_rep* ed, string s);
  virtual void set_right_footer (editor_rep* ed, string s);
  virtual void get_visible (editor_rep* ed, SI& x1, SI& y1, SI& x2, SI& y2);
  virtual void scroll_where (editor_rep* ed, SI& x, SI& y);
  virtual void scroll_to (editor_rep* ed, SI x, SI y);
  virtual void set_extents (editor_rep* ed, SI x1, SI y1, SI x2, SI y2);

  // the windows
  virtual bool   has_current_window ();
  virtual void   windows_delayed_refresh (int ms);
  // the window of the current view
  virtual bool   in_full_screen_mode ();
  virtual void   set_scrollbars (int sb);
  virtual void   show_header (bool flag);
  virtual void   show_footer (bool flag);
  virtual double get_default_zoom_factor ();
  // the work of the application for the editor
  virtual void broadcast (string msg);              // to the boxes shown
                                                    // outside the editors
  virtual tree compile_bibliography (url doc, tree bib_t, string bib,
                                     string style, string fname,
                                     string& error, bool& from_bib);
};

editor_host_rep* editor_host ();
void set_editor_host (editor_host_rep* host);

#endif // defined EDITOR_HOST_H
