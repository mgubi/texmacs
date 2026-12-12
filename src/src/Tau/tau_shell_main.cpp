
/******************************************************************************
* MODULE     : tau_shell_main.cpp
* DESCRIPTION: The desktop program of Tau: Vue for the interface, and the
*              core in a process of its own
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* What the page is in a browser (docs/tau-design.md, "On the desktop"): the
* windows, the menus, the bars, the keyboard and the pointer, with the core
* of Tau (tau_core, the editor and the typesetter) in another process which
* is told what the user does and says what to show (tau_native.cpp has the
* messages). The interface is Vue, the GUI of TeXmacs on SDL (Plugins/Vue),
* built with the rest of TeXmacs as usual (misc/tau/shell/Makefile, the
* switch TAU_SHELL), of which the shell uses the kernel, the fonts, the
* renderer, the widgets and the kernel of Scheme, not the editor.
*
* The views of the core are canvases (tau_shell_view.cpp); the rest of the
* interface is made by Scheme (TeXmacs/progs/tau-shell) from what the core
* says, with the primitives of tau_shell_glue.cpp. Here: the window, the
* turn of the loop of Vue, the frames handed to the views and to Scheme, a
* core which is busy or gone, the end.
******************************************************************************/

#ifdef TAU_SHELL

#include "hashset.hpp"
#include "hashmap.hpp"
#include "Tau/tau_shell.hpp"
#include "Vue/vue_widget.hpp"
#include "Vue/vue_gui.hpp"
#include "Vue/vue_gpu.hpp"
#include "Scheme/glue.hpp"
#include "blackbox.hpp"
#include "boot.hpp"
#include "message.hpp"
#include "gui.hpp"
#include "command.hpp"
#include "sys_utils.hpp"
#include "url.hpp"
#include "file.hpp"
#include <unistd.h>
#include <fcntl.h>
#include <sys/stat.h>
#include <string.h>

/******************************************************************************
* What the rest of TeXmacs asks of the GUI of Tau and of its windows, which
* are not here
******************************************************************************/

class editor_rep;
void tau_refresh (string kind) { (void) kind; }
void tau_view_shown (editor_rep* ed, int place, bool shown) {
  (void) ed; (void) place; (void) shown; }
widget make_menu_widget (object wid) { (void) wid; return empty_widget (); }
bool menu_caching= true;
void notify_window_move (string name, SI x, SI y) {
  (void) name; (void) x; (void) y; }
void notify_window_resize (string name, SI w, SI h) {
  (void) name; (void) w; (void) h; }
void notify_window_destroy (string name) { (void) name; }

/******************************************************************************
* The window and its current view
******************************************************************************/

widget the_window;       // the window of the shell
widget the_frame;        // the widget of TeXmacs inside it

widget tau_shell_window () { return the_window; }

static object
widget_object (widget w) {
  return tmscm_to_object (blackbox_to_tmscm (close_box<widget> (w)));
}

// the canvas of the pane which has the keyboard (Scheme says which)
static widget current_view;

void shell_set_current_view (widget w) { current_view= w; }
tau_view_rep* shell_current_view () { return shell_view_of (current_view); }

static bool focus_pending= false;
void shell_focus_pending () { focus_pending= true; }

void
shell_view_focused (tau_view_rep* v) {
  call ("shell-view-focused", object (shell_view_serial (v)));
}

/******************************************************************************
* The footer, and a core which is busy
******************************************************************************/

// When the core is busy (a document is loaded, a long one typeset) it
// answers nothing, and the shell stays alive: it says so. As the page
// does, it asks the core a few times a second whether it is there (a
// ping); an answer which is late is the core at work. The right footer
// then says "Working", with the seconds once they count, and has its text
// back with the answer. A timer turns the loop of Vue meanwhile.
static string right_footer;    // what the core said last
static bool   footer_menus_on= false;
static bool   busy_asked= false;
static Uint64 busy_asked_at= 0, busy_last= 0;
static int    busy_shown= -1;   // the seconds which the footer shows, or -1

void vue_set_footer_menus (widget tm, bool on, widget env, widget path); // vue_widget.cpp
float vue_footer_room (widget tm);

void
shell_set_footer (string side, string text) {
  if (side == "left") set_left_footer (the_frame, text);
  else {
    right_footer= text;
    if (busy_shown < 0) set_right_footer (the_frame, right_footer);
  }
}

void
shell_set_footer_menus (bool on, widget env, widget path) {
  footer_menus_on= on;
  vue_set_footer_menus (the_frame, on, env, path);
}

static void
busy_answered () {
  busy_asked= false;
  if (busy_shown >= 0) {
    busy_shown= -1;
    set_right_footer (the_frame, right_footer);
    if (footer_menus_on)
      vue_set_footer_menus (the_frame, true, widget (), widget ());
    needs_update ();
  }
}

// the core has not answered for a while: it is at work, or stuck
static Uint64
busy_for () {
  return busy_asked? SDL_GetTicks () - busy_asked_at: 0;
}

bool
shell_core_busy () {
  return busy_for () >= 500;
}

static void
busy_check () {
  if (core_is_gone () || is_nil (the_frame)) return;
  Uint64 now= SDL_GetTicks ();
  if (!busy_asked) {
    if (now - busy_last < 150) return;
    // (only while something was told lately: a core which was told nothing
    // is not woken a few times a second for nothing)
    if (now - core_said_at () > 5000) return;
    busy_last= now;
    busy_asked= true; busy_asked_at= now;
    core_say ("ping busy");
    return;
  }
  Uint64 late= now - busy_asked_at;
  if (late < 300) return;
  // (one dot, two, three, and again: it is alive)
  int seconds= (int) (late / 1000), dots= 1 + (int) ((late / 400) % 3);
  int shown= 4 * seconds + dots;
  if (shown == busy_shown) return;
  // (the menus of the footer make way for the words)
  if (busy_shown < 0 && footer_menus_on)
    vue_set_footer_menus (the_frame, false, widget (), widget ());
  busy_shown= shown;
  string text= "Working";
  for (int i= 0; i < dots; i++) text << ".";
  for (int i= dots; i < 3; i++) text << " ";
  if (seconds >= 2) text << " " << as_string (seconds) << " s";
  set_right_footer (the_frame, text);
  needs_update ();
  if (getenv ("TAU_SHELL_DEBUG") != NULL && dots == 1)
    fprintf (stderr, "tau_shell] the core is busy (%d s)\n", seconds);
}

static Uint32
busy_timer (void* data, SDL_TimerID id, Uint32 interval) {
  (void) data; (void) id;
  SDL_Event e; SDL_zero (e); e.type= core_frame_event ();
  SDL_PushEvent (&e);
  return interval;
}

// the room which the tags of the footer have, in characters (some 7
// points each), for the core, which folds the outer tags which do not fit
static void
footer_budget () {
  static int told= 0;
  if (!footer_menus_on) return;
  float room= vue_footer_room (the_frame);
  if (room <= 0) return;
  int budget= max ((int) (room / 7.0f), 12);
  if (budget == told) return;
  told= budget;
  core_say ("scheme (footer-set-budget " + std::to_string (budget) + ")");
}

// the colour around the pages, which the core draws, follows the theme of
// the widgets (set_vue_theme sets tm_background here: at the start, when the
// preference changes, when the system changes its appearance)
static void
surround_theme () {
  static int told= -1;
  int r, g, b, a;
  get_rgb_color (tm_background, r, g, b, a);
  int dark= (r + g + b < 3 * 100)? 1: 0;
  if (dark == told) return;
  told= dark;
  core_say ("scheme (tau-theme " + std::to_string (dark) + ")");
}

/******************************************************************************
* What the core says, at each turn of the loop of Vue
******************************************************************************/

static bool hello_seen= false;

static void
handle_frame (core_frame& f) {
  if (!strcmp (f.tag, "HELO")) {
    // what the core is: the messages of the same version, or nothing
    hello_seen= true;
    int version= atoi (std::string (f.body.begin (), f.body.end ()).c_str ());
    if (version != TAU_PROTOCOL)
      core_set_wrong ("it speaks version " + std::to_string (version) +
                      " of the messages, the shell version " +
                      std::to_string (TAU_PROTOCOL));
    // the views as commands, which the GPU draws (TAU_GPU=1, with the GPU
    // renderer of Vue: misc/tau/shell/Makefile, THORVG)
    else if (vue_gpu_windows () && getenv ("TAU_GPU") != NULL &&
             strcmp (getenv ("TAU_GPU"), "0") != 0)
      core_say ("gpu 1");
    return;
  }
  if (!hello_seen) {
    // (a core from before the versions)
    core_set_wrong ("it did not say which messages it speaks");
    return;
  }
  if (!strcmp (f.tag, "VIEW")) {
    int view= 0, window= 0;
    char what[16]= "shown";
    sscanf (std::string (f.body.begin (), f.body.end ()).c_str (), "%d %d %15s",
            &view, &window, what);
    if (!strcmp (what, "hidden")) { shell_view_frame (f); return; }
    // the canvas of the pane of the place (Scheme makes the pane when the
    // place is new)
    if (window <= 0) return; // (not a place: a frame which is wrong)
    object w= call ("shell-place-view", object (window));
    tau_view_rep* v= is_widget (w)? shell_view_of (as_widget (w)): NULL;
    if (v != NULL) shell_view_set (v, view);
  }
  else if (!strcmp (f.tag, "PONG") && f.body.size () == 4 &&
           !memcmp (f.body.data (), "busy", 4))
    busy_answered ();
  else if (!strcmp (f.tag, "JSON")) {
    std::string kind, part;
    const char* js; size_t n;
    if (!core_json_parts (f, kind, part, js, n)) return;
    // TAU_SHELL_DEBUG: what the core says, as it comes
    static bool debug= (getenv ("TAU_SHELL_DEBUG") != NULL);
    if (debug)
      fprintf (stderr, "tau_shell] %s %s %.*s\n", kind.c_str (), part.c_str (),
               (int) std::min ((size_t) 1500, n), js);
    // (the contents of a submenu which came after the shell had stopped
    // waiting: only the answer to the last request)
    if (kind == "contents" && !core_contents_answer (atoi (part.c_str ())))
      return;
    shell_message (kind, part, js, n);
  }
  else shell_view_frame (f);
}

static void
shell_turn () {
  // the delayed commands of the Scheme of the shell (the scripts of the
  // tests, gui_test_start), which the server runs in TeXmacs
  exec_pending_commands ();
  busy_check ();
  footer_budget ();
  surround_theme ();
  if (focus_pending) {
    tau_view_rep* v= shell_current_view ();
    if (v == NULL) focus_pending= false;
    else if (shell_view_placed (v)) {
      focus_pending= false;
      send_keyboard_focus (current_view, true);
    }
  }
  std::deque<core_frame> got;
  bool gone;
  core_take_frames (got, gone);
  for (core_frame& f : got) handle_frame (f);
  if (!got.empty ()) needs_update ();
  bool wrong= (core_wrong () != "");
  if (is_nil (the_window)) return;
  int status= 0; bool known= false;
  // (the process is looked at too: a program which the core started may
  // keep its pipe open after it, with an older core)
  bool alive= core_alive (status, known);
  if (wrong) core_ended (status, known, hello_seen);
  else if (gone || !alive) {
    if (alive) {
      // the pipe is closed: the process ends, or is about to
      for (int i= 0; i < 100 && core_alive (status, known); i++) usleep (10000);
    }
    core_ended (status, known, hello_seen);
  }
}

// The window is closed: the core is asked to quit, which it does after a
// question when documents are not saved; the shell ends with it. A core
// which does not answer is asked whether to wait for it: quitting then
// ends it as it is.
class quit_command_rep: public command_rep {
public:
  void apply () {
    if (core_is_gone ()) shell_exit (0);
    Uint64 late= busy_for ();
    if (late >= 3000) {
      std::string text= "The core of Tau has not answered for " +
        std::to_string (late / 1000) + " seconds.\n\n"
        "Quitting now loses what was changed since the documents were last "
        "saved or auto-saved.";
      const SDL_MessageBoxButtonData buttons[]= {
        { SDL_MESSAGEBOX_BUTTON_ESCAPEKEY_DEFAULT |
          SDL_MESSAGEBOX_BUTTON_RETURNKEY_DEFAULT, 0, "Wait" },
        { 0, 1, "Quit now" } };
      SDL_MessageBoxData box;
      SDL_zero (box);
      box.flags= SDL_MESSAGEBOX_WARNING;
      box.title= "Tau";
      box.message= text.c_str ();
      box.numbuttons= 2;
      box.buttons= buttons;
      cerr << "tau_shell] the core does not answer: wait or end it?" << LF;
      int chosen= 0;
      if (SDL_ShowMessageBox (&box, &chosen) && chosen == 1) {
        core_kill ();
        shell_exit (0);
      }
      return;
    }
    // (with a ping after it: a core which got stuck by itself, while
    // nothing was told, is seen when the window is closed again)
    core_say ("scheme (safely-quit-TeXmacs)");
  }
  void apply (const object& args) { (void) args; apply (); }
  tm_ostream& print (tm_ostream& out) { return out << "quit"; }
};

/******************************************************************************
* The program
******************************************************************************/

// Where things are when nothing says so: the files of TeXmacs and the
// core next to the place of the shell (as the builds of misc/tau leave
// them), and a home directory of its own, which TeXmacs is not to share
void
tau_shell_defaults (const char* argv0) {
  std::string self (argv0 == NULL? "": argv0), dir (".");
  if (self.find ('/') != std::string::npos) dir= self.substr (0, self.rfind ('/'));
  auto first= [] (std::vector<std::string> l) {
    for (auto& p : l) if (access (p.c_str (), R_OK) == 0) return p;
    return std::string (); };
  if (getenv ("TEXMACS_PATH") == NULL) {
    std::string p= first ({ dir + "/../TeXmacs", dir + "/../share/TeXmacs", dir + "/TeXmacs" });
    if (p != "") setenv ("TEXMACS_PATH", p.c_str (), 1);
  }
  if (getenv ("TEXMACS_HOME_PATH") == NULL && getenv ("HOME") != NULL)
    setenv ("TEXMACS_HOME_PATH", (std::string (getenv ("HOME")) + "/.TauTeXmacs").c_str (), 1);
  if (getenv ("TAU_CORE") == NULL) {
    std::string p= first ({ dir + "/tau_core", dir + "/../build-tau-native/tau_core" });
    if (p != "") setenv ("TAU_CORE", p.c_str (), 1);
  }
  // Started from the desktop (the Dock, a file manager) what both programs
  // print went nowhere, and a crash left no trace: it goes to a log in the
  // home directory, made anew when it grows large
  if (!isatty (2) && getenv ("TEXMACS_HOME_PATH") != NULL) {
    std::string log= std::string (getenv ("TEXMACS_HOME_PATH")) + "/system/tau.log";
    struct stat st;
    bool large= stat (log.c_str (), &st) == 0 && st.st_size > (1 << 20);
    int fd= open (log.c_str (), O_WRONLY | O_CREAT | O_APPEND | (large? O_TRUNC: 0), 0644);
    if (fd >= 0) { dup2 (fd, 1); dup2 (fd, 2); close (fd); }
  }
}

void
tau_shell_main (int argc, char** argv) {
  initialize_scheme ();
  // The kernel of the Scheme of TeXmacs (its modules, tm-define, the
  // markup of the interface), without the editor, which is in the core:
  // the interface of the shell (tau-shell) and the scripts of the tests
  // (check gui-script, started by gui_test_start) run in it
  exec_file ("$TEXMACS_PATH/progs/init-s7-kernel.scm");
  // the interface of the shell (TeXmacs/progs/tau-shell), and what Vue
  // asks of the editor, which is in the core
  shell_install_glue ();
  eval ("(use-modules (tau-shell shell-messages))");
  exec_file ("$TEXMACS_PATH/progs/tau-shell/shell-stubs.scm");
  // the fonts as the documents have them (found among the files, with
  // those of mathematics: the symbols of the palettes), not by the rules
  // which Scheme sets up in TeXmacs
  void set_new_fonts (bool new_fonts);
  set_new_fonts (true);
  // the clipboard of the machine is UTF-8, for the fields of the dialogs
  // (the encodings are preferences of the core, which are not here)
  set_user_preference ("verbatim->texmacs:encoding", "utf-8");
  set_user_preference ("texmacs->verbatim:encoding", "utf-8");
  gui_open (argc, argv);

  // The core, next to the shell unless TAU_CORE says where. Both programs
  // have the same home directory: the shell has made what it writes there
  // when it starts (TeXmacs set up, the fonts found) before the core is
  // started, and writes nothing there afterwards (it ends with _exit,
  // without saving its caches); the preferences are the core's. (Two
  // instances of Tau share it as two of TeXmacs do.)
  string core= get_env ("TAU_CORE");
  if (core == "") {
    string self (argv[0]);
    int i= N(self) - 1;
    while (i >= 0 && self[i] != '/') i--;
    core= (i < 0? string ("."): self (0, i)) * "/tau_core";
  }

  command quit= tm_new<quit_command_rep> ();
  the_frame= texmacs_widget (0, quit);
  widget first= shell_view_new ();
  the_window= plain_window_widget (the_frame, "Tau", quit);
  set_size (the_window, 1000 * PIXEL, 700 * PIXEL);
  set_scrollable (the_frame, first);
  set_visibility (the_window, true);
  // (the panes of Scheme start with this view)
  call ("shell-start", widget_object (first));

  c_string prog (as_string (url_system (core)));
  if (!core_start (std::string ((char*) prog), argc, argv)) {
    cerr << "tau_shell] cannot start " << core << LF;
    shell_exit (1);
  }
  shell_remember (argv);
  // the preferences which Vue reads are the core's (tau-files.scm): asked
  // at once, so that the window does not first show those of the shell
  core_say ("scheme (tau-say-preferences)");
  SDL_AddTimer (150, busy_timer, NULL);
  gui_interpose (shell_turn);
  gui_start_loop ();
  shell_exit (0);
}

#endif // TAU_SHELL
