
/******************************************************************************
* MODULE     : tau_shell_glue.cpp
* DESCRIPTION: The primitives of Scheme which only the desktop shell of Tau
*              has, and what the core says as data of Scheme
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The interface of the shell is made in Scheme (TeXmacs/progs/tau-shell):
* the menus and the bars from their descriptions, with the widgets of
* TeXmacs (widget-hmenu, widget-menu-button...), the dialogs, the panes and
* the tabs. What it needs beyond those is here: the core (shell-say,
* shell-expand), the canvases of its views, the places of the window of
* TeXmacs (the menus, the bars, the footer), the windows of the dialogs,
* of the menu of a view and of the tooltips, the slots which a part which
* is sent again fills, the clipboard, the files of the system.
*
* What the core says in JSON becomes data: an object is a list of pairs
* (key . value) with symbols as keys, an array a list, a string a string
* (in UTF-8, as the core says it: shell-text makes a text for the screen
* of it), true and false #t and #f, null #f.
******************************************************************************/

#ifdef TAU_SHELL

#include "hashset.hpp"
#include "hashmap.hpp"
#include "Tau/tau_shell.hpp"
#include "Vue/vue_widget.hpp"
#include "Vue/vue_gui.hpp"
#include "Scheme/glue.hpp"
#include "blackbox.hpp"
#include "boot.hpp"
#include "convert.hpp"
#include "converter.hpp"
#include "message.hpp"
#include "gui.hpp"
#include "analyze.hpp"
#include <SDL3/SDL.h>
#include <sys/wait.h>
#include <unistd.h>
#include <map>
#include <vector>
#include <algorithm>

void vue_commit_inputs ();                     // vue_widget.cpp
extern bool vue_committing_inputs;             // vue_widget.cpp
void vue_focus_input (widget frame, widget input); // vue_widget.cpp
void shell_set_footer (string side, string text);   // tau_shell_main.cpp
void shell_set_footer_menus (bool on, widget env, widget path);
void shell_focus_pending ();
void shell_set_current_view (widget w);

/******************************************************************************
* The JSON of the core as data of Scheme
******************************************************************************/

// (nested deeper than this, a description is none: the parser and the
// conversion below go down as deep as it is)
static bool
json_too_deep (const char* p, size_t n, int most) {
  int depth= 0;
  bool in_string= false;
  for (size_t i= 0; i < n; i++) {
    char c= p[i];
    if (in_string) {
      if (c == '\\') i++;
      else if (c == '"') in_string= false;
    }
    else if (c == '"') in_string= true;
    else if (c == '[' || c == '{') { if (++depth > most) return true; }
    else if (c == ']' || c == '}') depth--;
  }
  return false;
}

static tmscm
json_tmscm (tree t) {
  if (is_atomic (t)) return string_to_tmscm (t->label);
  if (is_compound (t, "json-number", 1) && is_atomic (t[0])) {
    string s= t[0]->label;
    if (is_int (s) && N(s) < 10) return int_to_tmscm (as_int (s));
    return double_to_tmscm (as_double (s));
  }
  if (is_compound (t, "json-boolean", 1))
    return bool_to_tmscm (t[0] == "true");
  if (is_func (t, TUPLE)) {
    tmscm r= tmscm_null ();
    for (int i= N(t) - 1; i >= 0; i--) r= tmscm_cons (json_tmscm (t[i]), r);
    return r;
  }
  if (is_func (t, ATTR)) {
    tmscm r= tmscm_null ();
    for (int i= N(t) - 2; i >= 0; i -= 2)
      if (is_atomic (t[i]))
        r= tmscm_cons (tmscm_cons (symbol_to_tmscm (t[i]->label),
                                   json_tmscm (t[i+1])), r);
    return r;
  }
  return tmscm_false (); // (null)
}

static object
json_object (const char* json, size_t n) {
  if (json == NULL || json_too_deep (json, n, 256)) return object (false);
  tree t= json_to_tree (string (json, (int) n),
                        JSON_NULL | JSON_BOOLEAN | JSON_NUMBER);
  tmscm_builder building;
  return tmscm_to_object (json_tmscm (t));
}

void
shell_message (std::string kind, std::string part, const char* json, size_t n) {
  object data= json_object (json, n);
  call ("shell-message", object (string (kind.c_str ())),
        object (string (part.c_str ())), data);
}

// The text of a string of the core, in the encoding of TeXmacs. What is
// not ASCII is written by its number, <#2318>: utf8_to_cork gives the names
// of the universal encoding where it has one ("<place of interest sign>"
// for the command key of a Mac), which the fonts of the interface show
// letter by letter
static string
shell_text (string s) {
  string r;
  int i= 0, n= N(s);
  while (i < n) {
    unsigned c= (unsigned char) s[i];
    int extra= c < 0x80? 0: c < 0xE0? 1: c < 0xF0? 2: 3;
    if (extra == 0) {
      if (c == '<') r << "<less>";
      else if (c == '>') r << "<gtr>";
      else r << (char) c;
      i++;
      continue;
    }
    c &= (0x3F >> extra);
    i++;
    for (int k= 0; k < extra && i < n && (((unsigned char) s[i]) & 0xC0) == 0x80; k++, i++)
      c= (c << 6) | (((unsigned char) s[i]) & 0x3F);
    r << "<#" << upcase_all (as_hexadecimal ((int) c)) << ">";
  }
  return r;
}

/******************************************************************************
* The slots of the parts which are sent again
******************************************************************************/

// A part which the core sends again ("refresh"): a place for widgets
// which are replaced, in the layout of Vue, which is made anew at each pass
// (a slot goes with the widgets around it, when a menu closes or a part
// which holds it is itself sent again: the core may still refresh it). A
// refreshable may be in more than one place at a time, a bar and a menu
// which is open: each slot is refreshed. The slots of number 0 are those of
// the submenus whose contents did not come yet, which Scheme keeps.
class tau_slot_rep;
struct slot_info { tau_slot_rep* slot; int how; };
static std::map<int, std::vector<slot_info> > slots; // number -> its slots

static void
slot_forget (int number, tau_slot_rep* slot) {
  auto it= slots.find (number);
  if (it == slots.end ()) return;
  std::vector<slot_info>& l= it->second;
  l.erase (std::remove_if (l.begin (), l.end (),
                           [slot] (const slot_info& i) { return i.slot == slot; }), l.end ());
  if (l.empty ()) slots.erase (it);
}

class tau_slot_rep: public vue_widget_rep {
public:
  widget content;
  int number;
  tau_slot_rep (int number2): vue_widget_rep ("tau-slot"), number (number2) {}
  ~tau_slot_rep () { slot_forget (number, this); }
  void do_layout () { if (!is_nil (content)) concrete (content)->do_layout (); }
  bool post_layout () {
    return !is_nil (content) && concrete (content)->post_layout (); }
};

/******************************************************************************
* The menu of a view, the tooltips, the files
******************************************************************************/

// The menu of a view, where the pointer was pressed for it (a busy core
// answers late: the menu then opened wherever the pointer had gone)
static widget context_menu;
static float  pressed_x= 0, pressed_y= 0;
static Uint64 pressed_at= 0;

void
shell_pointer_pressed () {
  SDL_GetGlobalMouseState (&pressed_x, &pressed_y);
  pressed_at= SDL_GetTicks ();
}

bool
shell_close_context_menu () {
  if (is_nil (context_menu)) return false;
  // (Vue hides the menu by itself, when an item is chosen or the pointer
  // is pressed elsewhere: it was open only if it is still shown, and a key
  // is taken for it only then)
  bool was_open= query<bool> (context_menu, SLOT_VISIBILITY);
  set_visibility (context_menu, false);
  destroy_window_widget (context_menu);
  context_menu= widget ();
  return was_open;
}

static void
show_context_menu (widget menu) {
  shell_close_context_menu ();
  context_menu= popup_window_widget (popup_widget (menu), "Popup menu");
  float x= 0, y= 0;
  // (a menu which the core opens by itself, without a click: at the pointer)
  if (pressed_at != 0 && SDL_GetTicks () - pressed_at < 10000) {
    x= pressed_x; y= pressed_y; pressed_at= 0; }
  else SDL_GetGlobalMouseState (&x, &y);
  set_position (context_menu, (SI) (x * PIXEL), (SI) (-y * PIXEL));
  set_visibility (context_menu, true);
}

// A right click on a tag of the interactive footer (vue_widget.cpp): the
// tag is selected by its command, which went first, and the core is asked
// for the context menu of the view which has the keyboard
void
tau_shell_footer_popup () {
  tau_view_rep* v= shell_current_view ();
  shell_pointer_pressed ();
  if (v != NULL && shell_view_number (v))
    core_say ("popup " + std::to_string (shell_view_number (v)));
}

// A tooltip of the core: a view in a small window over the current view
static hashmap<string,widget> tooltips;

static void
show_tooltip (string id, int view, int x, int y, int tw, int th) {
  if (tooltips->contains (id)) {
    widget old= tooltips [id];
    tooltips->reset (id);
    set_visibility (old, false);
    destroy_window_widget (old);
  }
  tau_view_rep* over= shell_current_view ();
  if (view == 0 || over == NULL) return;
  widget v= shell_view_new (view, true, false, tw * PIXEL, th * PIXEL);
  widget win= tooltip_window_widget (v, "Tooltip");
  SI wx= 0, wy= 0, cx= 0, cy= 0;
  get_position (the_window, wx, wy);
  get_position (widget ((widget_rep*) over), cx, cy);
  // (inside the window, as the page keeps it inside its own)
  SI ww= 0, wh= 0;
  get_size (the_window, ww, wh);
  SI tx= cx + (SI) x * PIXEL, ty= -cy + (SI) y * PIXEL;
  tx= max ((SI) 0, min (tx, ww - (SI) tw * PIXEL));
  ty= max ((SI) 0, min (ty, wh - (SI) th * PIXEL));
  set_position (win, wx + tx, wy - ty);
  set_visibility (win, true);
  tooltips (id)= win;
}

std::string
shell_clipboard_text () {
  if (!SDL_HasClipboardText ()) return "";
  char* t= SDL_GetClipboardText ();
  std::string r (t == NULL? "": t);
  SDL_free (t);
  return r;
}

// A file which the core asks for: the dialog of the system. (The page
// has a panel on the files which it keeps; here the files are those of the
// computer.)
class file_chosen_command_rep: public command_rep {
public:
  int ticket;
  widget chooser;
  file_chosen_command_rep (int t): ticket (t) {}
  void apply () {
    vue_chooser_widget_rep* ch= dynamic_cast<vue_chooser_widget_rep*> (chooser.rep);
    string file= (ch == NULL? string ("#f"): ch->file);
    // (the chooser gives the file as Scheme: (system->url "..."), or #f)
    string path;
    int i= search_forwards ("\"", 0, file);
    if (i >= 0) path= scm_unquote (file (i, search_backwards ("\"", N(file), file) + 1));
    c_string c (path);
    core_say ("chosen " + std::to_string (ticket) + " " + core_escaped ((char*) c));
    chooser= widget (); // (the two refer to each other)
  }
  void apply (const object& args) { (void) args; apply (); }
  tm_ostream& print (tm_ostream& out) { return out << "file " << ticket; }
};

static void
choose_file (int ticket, bool save, string dir, string name, string title) {
  file_chosen_command_rep* rep= tm_new<file_chosen_command_rep> (ticket);
  command cmd (rep);
  // (not "image": the chooser of Vue then asks the editor for sizes)
  widget ch= file_chooser_widget (cmd, "generic", save? string ("Save"): string (""));
  rep->chooser= ch;
  // (the folder and the name as the system has them, in UTF-8: the
  // chooser gives them to the dialog of the system as they are)
  send<string> (ch, SLOT_DIRECTORY, dir);
  if (save) send<string> (ch, SLOT_FILE, name);
  widget win= plain_window_widget (ch, title);
  set_visibility (win, true);
}

// Print and Preview write a PDF: the program of the system shows it
// (started by a child which ends at once and is waited for: the program
// belongs to nobody here, and leaves nothing behind)
static void
open_file (string path) {
  c_string c (path);
  std::string p ((char*) c);
  pid_t pid= fork ();
  if (pid == 0) {
    if (fork () == 0) {
#ifdef __APPLE__
      execlp ("open", "open", p.c_str (), (char*) NULL);
#else
      execlp ("xdg-open", "xdg-open", p.c_str (), (char*) NULL);
#endif
      _exit (127);
    }
    _exit (0);
  }
  if (pid > 0) { int status= 0; waitpid (pid, &status, 0); }
}

/******************************************************************************
* The primitives
******************************************************************************/

#define ARG_STRING(x,i,name) TMSCM_ASSERT (tmscm_is_string (x), x, i, name)
#define ARG_INT(x,i,name) TMSCM_ASSERT (tmscm_is_int (x), x, i, name)
#define ARG_WIDGET(x,i,name) TMSCM_ASSERT (tmscm_is_widget (x), x, i, name)

static tmscm
widget_tmscm (widget w) {
  return blackbox_to_tmscm (close_box<widget> (w));
}

static widget
maybe_widget (tmscm x) {
  return tmscm_is_widget (x)? tmscm_to_widget (x): widget ();
}

static std::string
std_string (tmscm x) {
  c_string c (tmscm_to_string (x));
  return std::string ((char*) c);
}

// (shell-say line): a line for the core
static tmscm
shell_say_tm (tmscm line) {
  ARG_STRING (line, TMSCM_ARG1, "shell-say");
  core_say (std_string (line));
  return TMSCM_UNSPECIFIED;
}

// (shell-debug text): what the shell does, with TAU_SHELL_DEBUG
static tmscm
shell_debug_tm (tmscm text) {
  ARG_STRING (text, TMSCM_ARG1, "shell-debug");
  static bool debug= (getenv ("TAU_SHELL_DEBUG") != NULL);
  if (debug) {
    c_string c (tmscm_to_string (text));
    fprintf (stderr, "tau_shell] %s\n", (char*) c);
  }
  return TMSCM_UNSPECIFIED;
}

// (shell-text s): a string of the core as a text for the screen
static tmscm
shell_text_tm (tmscm s) {
  ARG_STRING (s, TMSCM_ARG1, "shell-text");
  return string_to_tmscm (shell_text (tmscm_to_string (s)));
}

// (shell-expand number wait-ms): the contents of a submenu, asked from the
// core and waited for (a little: Vue wants them when the submenu opens,
// and the window does not wait longer for the core), or #f
static tmscm
shell_expand_tm (tmscm number, tmscm wait) {
  ARG_INT (number, TMSCM_ARG1, "shell-expand");
  ARG_INT (wait, TMSCM_ARG2, "shell-expand");
  std::string json;
  int n= tmscm_to_int (number);
  if (!core_wait_contents (n, tmscm_to_int (wait), json))
    return tmscm_false ();
  if (getenv ("TAU_SHELL_DEBUG") != NULL)
    fprintf (stderr, "tau_shell] contents %d %.*s\n", n,
             (int) std::min ((size_t) 1800, json.size ()), json.c_str ());
  return object_to_tmscm (json_object (json.c_str (), json.size ()));
}

// (shell-busy?): the core has not answered for a while
static tmscm
shell_busy_tm () {
  return bool_to_tmscm (shell_core_busy ());
}

// (shell-view-new view embedded? input? width height): a canvas for a
// view of the core (the size in pixels which it asks for)
static tmscm
shell_view_new_tm (tmscm view, tmscm emb, tmscm inp, tmscm w, tmscm h) {
  ARG_INT (view, TMSCM_ARG1, "shell-view-new");
  ARG_INT (w, TMSCM_ARG4, "shell-view-new");
  ARG_INT (h, TMSCM_ARG5, "shell-view-new");
  return widget_tmscm (shell_view_new (tmscm_to_int (view), tmscm_to_bool (emb),
                                       tmscm_to_bool (inp),
                                       tmscm_to_int (w) * PIXEL,
                                       tmscm_to_int (h) * PIXEL));
}

// (shell-view-serial w): the serial number of a canvas, or #f
static tmscm
shell_view_serial_tm (tmscm w) {
  tau_view_rep* v= shell_view_of (maybe_widget (w));
  if (v == NULL) return tmscm_false ();
  return int_to_tmscm (shell_view_serial (v));
}

// (shell-view-number w): the number of the view of the core which a
// canvas shows (0: none), or #f
static tmscm
shell_view_number_tm (tmscm w) {
  tau_view_rep* v= shell_view_of (maybe_widget (w));
  if (v == NULL) return tmscm_false ();
  return int_to_tmscm (shell_view_number (v));
}

// (shell-current-view! w): the canvas of the pane which has the keyboard
static tmscm
shell_current_view_tm (tmscm w) {
  shell_set_current_view (maybe_widget (w));
  return TMSCM_UNSPECIFIED;
}

// (shell-focus-view): the canvas of the pane which has the keyboard takes
// it, once it is laid out (given to the frame, it went to the line between
// the panes, and the keys went nowhere until a pane was clicked)
static tmscm
shell_focus_view_tm () {
  shell_focus_pending ();
  return TMSCM_UNSPECIFIED;
}

// (shell-slot number how content): a slot for a part which the core may
// send again, with what it holds; how is what Scheme needs to make it
// again (shell-slots), number 0 a slot which is not refreshed
static tmscm
shell_slot_tm (tmscm number, tmscm how, tmscm content) {
  ARG_INT (number, TMSCM_ARG1, "shell-slot");
  ARG_INT (how, TMSCM_ARG2, "shell-slot");
  int nr= tmscm_to_int (number);
  tau_slot_rep* slot= tm_new<tau_slot_rep> (nr);
  slot->content= maybe_widget (content);
  if (nr != 0) slots[nr].push_back (slot_info { slot, tmscm_to_int (how) });
  return widget_tmscm (widget (slot));
}

// (shell-slot-set! slot content): what a slot holds; the window is laid
// out again
static tmscm
shell_slot_set_tm (tmscm slot, tmscm content) {
  ARG_WIDGET (slot, TMSCM_ARG1, "shell-slot-set!");
  widget w= tmscm_to_widget (slot);
  tau_slot_rep* s= dynamic_cast<tau_slot_rep*> (w.rep);
  if (s != NULL) {
    s->content= maybe_widget (content);
    gui_needs_relayout= true;
    needs_update ();
  }
  return TMSCM_UNSPECIFIED;
}

// (shell-slots number): the slots of a number, as pairs (slot . how)
static tmscm
shell_slots_tm (tmscm number) {
  ARG_INT (number, TMSCM_ARG1, "shell-slots");
  auto it= slots.find (tmscm_to_int (number));
  tmscm_builder building;
  tmscm r= tmscm_null ();
  if (it == slots.end ()) return r;
  for (const slot_info& i : it->second)
    r= tmscm_cons (tmscm_cons (widget_tmscm (widget (i.slot)),
                               int_to_tmscm (i.how)), r);
  return r;
}

// (shell-frame-set part w): a part of the window of TeXmacs ("menu",
// "icons-0".. "icons-3", "side-0", "side-1", "bottom-0", "bottom-1", and
// "main": what it shows under the bars)
static tmscm
shell_frame_set_tm (tmscm part, tmscm w) {
  ARG_STRING (part, TMSCM_ARG1, "shell-frame-set");
  ARG_WIDGET (w, TMSCM_ARG2, "shell-frame-set");
  string p= tmscm_to_string (part);
  widget x= tmscm_to_widget (w);
  if (p == "menu") set_main_menu (the_frame, x);
  else if (p == "icons-0") set_main_icons (the_frame, x);
  else if (p == "icons-1") set_mode_icons (the_frame, x);
  else if (p == "icons-2") set_focus_icons (the_frame, x);
  else if (p == "icons-3") set_user_icons (the_frame, x);
  else if (p == "side-0") set_side_tools (the_frame, x);
  else if (p == "side-1") set_left_tools (the_frame, x);
  else if (p == "bottom-0") set_bottom_tools (the_frame, x);
  else if (p == "bottom-1") set_extra_tools (the_frame, x);
  else if (p == "main") set_scrollable (the_frame, x);
  return TMSCM_UNSPECIFIED;
}

// (shell-frame-visible part flag): a part shown or hidden ("footer" too)
static tmscm
shell_frame_visible_tm (tmscm part, tmscm flag) {
  ARG_STRING (part, TMSCM_ARG1, "shell-frame-visible");
  string p= tmscm_to_string (part);
  bool f= tmscm_to_bool (flag);
  if (p == "menu") set_header_visibility (the_frame, f);
  else if (p == "icons-0") set_main_icons_visibility (the_frame, f);
  else if (p == "icons-1") set_mode_icons_visibility (the_frame, f);
  else if (p == "icons-2") set_focus_icons_visibility (the_frame, f);
  else if (p == "icons-3") set_user_icons_visibility (the_frame, f);
  else if (p == "footer") set_footer_visibility (the_frame, f);
  else if (p == "side-0") set_side_tools_visibility (the_frame, f);
  else if (p == "side-1") set_left_tools_visibility (the_frame, f);
  else if (p == "bottom-0") set_bottom_tools_visibility (the_frame, f);
  else if (p == "bottom-1") set_extra_tools_visibility (the_frame, f);
  return TMSCM_UNSPECIFIED;
}

// (shell-footer side text): the text of the left or the right footer
static tmscm
shell_footer_tm (tmscm side, tmscm text) {
  ARG_STRING (side, TMSCM_ARG1, "shell-footer");
  ARG_STRING (text, TMSCM_ARG2, "shell-footer");
  shell_set_footer (tmscm_to_string (side), tmscm_to_string (text));
  return TMSCM_UNSPECIFIED;
}

// (shell-footer-menus on env path): the menus of the interactive footer
// (env, path: #f for those which stay)
static tmscm
shell_footer_menus_tm (tmscm on, tmscm env, tmscm path) {
  shell_set_footer_menus (tmscm_to_bool (on), maybe_widget (env),
                          maybe_widget (path));
  return TMSCM_UNSPECIFIED;
}

// (shell-focus-input w): a field takes the keyboard, once it is laid out
static tmscm
shell_focus_input_tm (tmscm w) {
  ARG_WIDGET (w, TMSCM_ARG1, "shell-focus-input");
  vue_focus_input (the_frame, tmscm_to_widget (w));
  return TMSCM_UNSPECIFIED;
}

// (shell-title text): the title of the window
static tmscm
shell_title_tm (tmscm text) {
  ARG_STRING (text, TMSCM_ARG1, "shell-title");
  set_name (the_window, tmscm_to_string (text));
  return TMSCM_UNSPECIFIED;
}

// (shell-window body title quit): a window of a dialog, shown; quit is
// the command of its closing
static tmscm
shell_window_tm (tmscm body, tmscm title, tmscm quit) {
  ARG_WIDGET (body, TMSCM_ARG1, "shell-window");
  ARG_STRING (title, TMSCM_ARG2, "shell-window");
  widget win= plain_window_widget (tmscm_to_widget (body),
                                   tmscm_to_string (title),
                                   tmscm_to_command (quit));
  set_visibility (win, true);
  return widget_tmscm (win);
}

// (shell-window-close win): a window of a dialog goes
static tmscm
shell_window_close_tm (tmscm win) {
  ARG_WIDGET (win, TMSCM_ARG1, "shell-window-close");
  widget w= tmscm_to_widget (win);
  set_visibility (w, false);
  destroy_window_widget (w);
  return TMSCM_UNSPECIFIED;
}

// (shell-popup menu): the menu of a view, where the pointer was pressed
static tmscm
shell_popup_tm (tmscm menu) {
  ARG_WIDGET (menu, TMSCM_ARG1, "shell-popup");
  show_context_menu (tmscm_to_widget (menu));
  return TMSCM_UNSPECIFIED;
}

// (shell-tooltip id view x y width height): a tooltip of the core over
// the current view (view 0: it goes)
static tmscm
shell_tooltip_tm (tmscm id, tmscm view, tmscm x, tmscm y, tmscm w, tmscm h) {
  ARG_STRING (id, TMSCM_ARG1, "shell-tooltip");
  ARG_INT (view, TMSCM_ARG2, "shell-tooltip");
  ARG_INT (x, TMSCM_ARG3, "shell-tooltip");
  ARG_INT (y, TMSCM_ARG4, "shell-tooltip");
  ARG_INT (w, TMSCM_ARG5, "shell-tooltip");
  ARG_INT (h, TMSCM_ARG6, "shell-tooltip");
  show_tooltip (tmscm_to_string (id), tmscm_to_int (view),
                tmscm_to_int (x), tmscm_to_int (y),
                max (0, min (tmscm_to_int (w), 16384)),
                max (0, min (tmscm_to_int (h), 16384)));
  return TMSCM_UNSPECIFIED;
}

// (shell-choose-file ticket save? dir name title): the dialog of the system
// for a file which the core asks for
static tmscm
shell_choose_file_tm (tmscm ticket, tmscm save, tmscm dir, tmscm name,
                      tmscm title) {
  ARG_INT (ticket, TMSCM_ARG1, "shell-choose-file");
  ARG_STRING (dir, TMSCM_ARG3, "shell-choose-file");
  ARG_STRING (name, TMSCM_ARG4, "shell-choose-file");
  ARG_STRING (title, TMSCM_ARG5, "shell-choose-file");
  choose_file (tmscm_to_int (ticket), tmscm_to_bool (save),
               tmscm_to_string (dir), tmscm_to_string (name),
               tmscm_to_string (title));
  return TMSCM_UNSPECIFIED;
}

// (shell-clipboard-set text), (shell-clipboard-text): the clipboard of the
// system, in UTF-8
static tmscm
shell_clipboard_set_tm (tmscm text) {
  ARG_STRING (text, TMSCM_ARG1, "shell-clipboard-set");
  SDL_SetClipboardText (std_string (text).c_str ());
  return TMSCM_UNSPECIFIED;
}

static tmscm
shell_clipboard_text_tm () {
  std::string t= shell_clipboard_text ();
  return string_to_tmscm (string (t.c_str (), (int) t.size ()));
}

// (shell-preference name value): a preference which Vue reads (the place
// of the icon bars, the theme, the icons), as the core says it
static tmscm
shell_preference_tm (tmscm name, tmscm value) {
  ARG_STRING (name, TMSCM_ARG1, "shell-preference");
  ARG_STRING (value, TMSCM_ARG2, "shell-preference");
  string n= tmscm_to_string (name), v= tmscm_to_string (value);
  if (get_user_preference (n, "") != v) {
    set_user_preference (n, v);
    if (n == "gui theme") set_vue_theme (v);
    gui_needs_relayout= true;
    needs_update ();
  }
  return TMSCM_UNSPECIFIED;
}

// (shell-open-file path): the program of the system shows a file
static tmscm
shell_open_file_tm (tmscm path) {
  ARG_STRING (path, TMSCM_ARG1, "shell-open-file");
  open_file (tmscm_to_string (path));
  return TMSCM_UNSPECIFIED;
}

// (shell-fullscreen on)
static tmscm
shell_fullscreen_tm (tmscm on) {
  set_full_screen (the_window, tmscm_to_bool (on));
  return TMSCM_UNSPECIFIED;
}

// (shell-commit-inputs): what was typed in the fields and not given yet
// is given (before "Ok"); (shell-committing-inputs?): it is being given
static tmscm
shell_commit_inputs_tm () {
  vue_commit_inputs ();
  return TMSCM_UNSPECIFIED;
}

static tmscm
shell_committing_inputs_tm () {
  return bool_to_tmscm (vue_committing_inputs);
}

void
shell_install_glue () {
  tooltips= hashmap<string,widget> ();
  tmscm_install_procedure ("shell-say", shell_say_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-debug", shell_debug_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-text", shell_text_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-expand", shell_expand_tm, 2, 0, 0);
  tmscm_install_procedure ("shell-busy?", shell_busy_tm, 0, 0, 0);
  tmscm_install_procedure ("shell-view-new", shell_view_new_tm, 5, 0, 0);
  tmscm_install_procedure ("shell-view-serial", shell_view_serial_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-view-number", shell_view_number_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-current-view!", shell_current_view_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-focus-view", shell_focus_view_tm, 0, 0, 0);
  tmscm_install_procedure ("shell-slot", shell_slot_tm, 3, 0, 0);
  tmscm_install_procedure ("shell-slot-set!", shell_slot_set_tm, 2, 0, 0);
  tmscm_install_procedure ("shell-slots", shell_slots_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-frame-set", shell_frame_set_tm, 2, 0, 0);
  tmscm_install_procedure ("shell-frame-visible", shell_frame_visible_tm, 2, 0, 0);
  tmscm_install_procedure ("shell-footer", shell_footer_tm, 2, 0, 0);
  tmscm_install_procedure ("shell-footer-menus", shell_footer_menus_tm, 3, 0, 0);
  tmscm_install_procedure ("shell-focus-input", shell_focus_input_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-title", shell_title_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-window", shell_window_tm, 3, 0, 0);
  tmscm_install_procedure ("shell-window-close", shell_window_close_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-popup", shell_popup_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-tooltip", shell_tooltip_tm, 6, 0, 0);
  tmscm_install_procedure ("shell-choose-file", shell_choose_file_tm, 5, 0, 0);
  tmscm_install_procedure ("shell-clipboard-set", shell_clipboard_set_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-clipboard-text", shell_clipboard_text_tm, 0, 0, 0);
  tmscm_install_procedure ("shell-preference", shell_preference_tm, 2, 0, 0);
  tmscm_install_procedure ("shell-open-file", shell_open_file_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-fullscreen", shell_fullscreen_tm, 1, 0, 0);
  tmscm_install_procedure ("shell-commit-inputs", shell_commit_inputs_tm, 0, 0, 0);
  tmscm_install_procedure ("shell-committing-inputs?", shell_committing_inputs_tm, 0, 0, 0);
}

#endif // TAU_SHELL
