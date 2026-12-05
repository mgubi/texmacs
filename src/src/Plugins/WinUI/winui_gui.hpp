/******************************************************************************
* MODULE     : winui_gui.hpp
* DESCRIPTION: the main loop, the events and the clipboard of the WinUI port
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef WINUI_GUI_HPP
#define WINUI_GUI_HPP

#include "config.h"

#if defined (WINUI_TEXMACS)

#include "winui_window.hpp"
#include "hashmap.hpp"
#include <map>

/******************************************************************************
* The GUI of the program: its windows, its loop, its events
******************************************************************************/

class winui_gui_rep {
public:
  void (*interpose) ();
  bool     interrupted;
  time_t   interrupt_time;

  /* the window which has the focus, and the one under the mouse */
  winui_window_rep* focus_window;
  winui_window_rep* mouse_window;

  bool     needing_update;
  struct alarm { int id; widget wid; string message; };
  std::multimap<time_t, alarm> alarms;
  widget   balloon, balloon_window;
  SI       balloon_x, balloon_y;
  time_t   balloon_due;
  int balloon_owner= 0;
  HWND     clipboard_owner;
  hashmap<string,tree> selection_tree;
  hashmap<string,string> selection_string;

public:
  winui_gui_rep ();
  ~winui_gui_rep ();

  void event_loop ();
  void need_update ();
  void delayed_message (int id, widget wid, string message, time_t delay);
  void dismiss_balloon ();

  bool set_selection (string cb, tree t, string s, string sv, string sh,
                      string format);
  bool get_selection (string cb, tree& t, string& s, string format);
  void clear_selection (string cb);

  void show_wait_indicator (widget base, string message, string argument);
  void show_help_balloon (widget wid, SI x, SI y);
  bool check_event (int type);
  void get_extents (SI& width, SI& height);
  void get_max_size (SI& width, SI& height);

  /* the event of the system for a window, which the window procedure calls */
  LRESULT dispatch (winui_window_rep* win, HWND hwnd, UINT message,
                    WPARAM wparam, LPARAM lparam);
};

/* the window procedure of the class of the windows (winui_gui.cpp) */
LRESULT CALLBACK winui_window_proc (HWND hwnd, UINT message, WPARAM wparam,
                                    LPARAM lparam);

extern winui_gui_rep* the_winui_gui;
extern int nr_windows;

void winui_image_dimensions (int width, int height, string& w, string& h);

#endif // WINUI_TEXMACS

#endif // WINUI_GUI_HPP
