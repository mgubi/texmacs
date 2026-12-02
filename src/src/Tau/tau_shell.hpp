
/******************************************************************************
* MODULE     : tau_shell.hpp
* DESCRIPTION: What the files of the desktop shell of Tau share
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The shell (docs/tau-design.md, "On the desktop") is made of:
*
*   tau_link.cpp        the core: a process, its pipes, its frames
*   tau_shell_view.cpp  a view of the core: a canvas of Vue which shows its
*                       pixels or its commands, and sends the input
*   tau_shell_glue.cpp  the primitives of Scheme which only the shell has,
*                       and the JSON of the core as data of Scheme
*   tau_shell_main.cpp  the program: the window, the turn of the loop, the
*                       frames handed to the views and to Scheme
*
* What is decided rather than done is Scheme's (TeXmacs/progs/tau-shell):
* the menus and the bars made from their descriptions, the dialogs, the
* panes and the tabs, what each message of the core does.
******************************************************************************/

#ifndef TAU_SHELL_H
#define TAU_SHELL_H

#include "Tau/tau_link.hpp"
#include "widget.hpp"
#include "scheme.hpp"

/******************************************************************************
* The views (tau_shell_view.cpp)
******************************************************************************/

// A canvas for the view of number view of the core (0: none yet), in a
// dialog (embedded) or not, which takes the keyboard (input) or not, with
// the size which it asks for (hw x hh)
widget shell_view_new (int view= 0, bool embedded= false, bool input= true,
                       SI hw= 0, SI hh= 0);

// A canvas, or NULL
class tau_view_rep;
tau_view_rep* shell_view_of (widget w);

// Its serial number (one for each canvas made), and the number of the view
// of the core which it shows (0: none)
int shell_view_serial (tau_view_rep* v);
int shell_view_number (tau_view_rep* v);

// It shows another view of the core
void shell_view_set (tau_view_rep* v, int view);

// Whether it is laid out in a window
bool shell_view_placed (tau_view_rep* v);

// A frame of the core for the views: PANT, DLST, a VIEW which is hidden, a
// PONG of a view
void shell_view_frame (core_frame& f);

/******************************************************************************
* The shell (tau_shell_main.cpp, tau_shell_glue.cpp)
******************************************************************************/

extern widget the_window;       // the window of the shell
extern widget the_frame;        // the widget of TeXmacs inside it

// The canvas of the pane which has the keyboard, as Scheme says it
tau_view_rep* shell_current_view ();

// A canvas got the keyboard (Scheme makes its place the current one)
void shell_view_focused (tau_view_rep* v);

// The menu of a view: the pointer was pressed for it; it is closed (true:
// it was open)
void shell_pointer_pressed ();
bool shell_close_context_menu ();

// The text which the clipboard of the system has
std::string shell_clipboard_text ();

// The core is busy (it has not answered a ping for a while)
bool shell_core_busy ();

// The primitives of Scheme of the shell
void shell_install_glue ();

// What the core says in JSON, given to Scheme (shell-message)
void shell_message (std::string kind, std::string part,
                    const char* json, size_t n);

#endif // TAU_SHELL_H
