
/******************************************************************************
* MODULE     : tm_server.cpp
* DESCRIPTION: The TeXmacs server
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "config.h"
#ifdef __EMSCRIPTEN__
#include <emscripten.h>
#endif
#include "boot.hpp"
#include "tm_server.hpp"
#include "drd_std.hpp"
#include "convert.hpp"
#include "connect.hpp"
#include "sys_utils.hpp"
#include "file.hpp"
#include "analyze.hpp"
#include "dictionary.hpp"
#include "tm_link.hpp"
#include "socket_notifier.hpp"
#include "new_style.hpp"
#include "Database/database.hpp"
#include "web_files.hpp"

server* the_server= NULL;
url tm_init_file= url_none ();
url my_init_file= url_none ();
string my_init_cmds= "";

/******************************************************************************
* Execution of commands
******************************************************************************/

void reset_inclusions ();
bool refresh_inclusions ();
extern string printing_dpi;
extern string printing_on;

#ifdef QTTEXMACS
void del_obj_qt_renderer(void);
#endif
#if defined(QTTEXMACS) && !defined(QTWKTEXMACS)
void qt_forget_deferred_deletes ();
void qt_delete_deferred ();
#endif

/******************************************************************************
* Texmacs server constructor and destructor
******************************************************************************/

void
texmacs_interpose_handler () {
  if (the_server != NULL)
    (*the_server)->interpose_handler ();
}

void
texmacs_wait_handler (string message, string arg, int level) {
  (void) level;
  if (texmacs_started && the_server != NULL)
    (*the_server)->wait_handler (message, arg);
  else
    cout << "TeXmacs] Please wait: " << message << " " << arg << "\n";
}

bool is_server_started () {
  return the_server != NULL;
}

server
get_server () {
  ASSERT (is_server_started (), "TeXmacs server not yet started");
  return *the_server;
}

bool
in_presentation_mode () {
  return get_server () -> in_full_screen_mode ();
}

tree
get_subtree (path p) {
  return get_current_editor () -> the_subtree (p);
}

void
gui_set_output_language (string lan) {
  set_output_language (lan);
  get_server () -> refresh ();
  gui_refresh ();
}

server_rep::server_rep () {}
server_rep::~server_rep () {}

static void
server_dec_count (server_rep* r) {
  if (0 == --(r->ref_count)) {
    tm_server_rep* concrete= dynamic_cast<tm_server_rep*> (r);
    ASSERT (concrete != NULL, "invalid server representation");
    cout << "destructing server" << LF;
    tm_delete (concrete);
  }
}

server::server (const server& x): rep (x.rep) {
  INC_COUNT (this->rep);
}

server::~server () {
  server_dec_count (this->rep);
}

server_rep*
server::operator -> () {
  return rep;
}

server&
server::operator = (server x) {
  INC_COUNT (x.rep);
  server_dec_count (this->rep);
  this->rep= x.rep;
  return *this;
}

server::server (server_rep* rep2): rep (rep2) {
  INC_COUNT (this->rep);
}

tm_server_rep::tm_server_rep ()
  : def_zoomf (1.0),
    idle_last_cpu_ms (0), idle_last_check_ms (0), idle_acc (0) {
  the_server= tm_new<server> (this);
  init_editor_host ();
  initialize_scheme ();
  gui_interpose (texmacs_interpose_handler);
  set_wait_handler (texmacs_wait_handler);
  if (is_none (tm_init_file))
    tm_init_file= scheme_init_file ();
  if (is_none (my_init_file))
    my_init_file= "$TEXMACS_HOME_PATH/progs/my-init-texmacs.scm";
  bench_start ("initialize scheme");
  if (exists (tm_init_file)) exec_file (tm_init_file);
  if (exists (my_init_file)) exec_file (my_init_file);
  bench_cumul ("initialize scheme");
#ifdef __EMSCRIPTEN__
  // in a page, the JavaScript of the user too (plugins/javascript): run once
  // TeXmacs has started, out of it, so that it may use TeXmacs.scheme
  {
    url js= "$TEXMACS_HOME_PATH/progs/my-init-javascript.js";
    string code;
    if (!is_headless () && exists (js) && !load_string (js, code, false)) {
      c_string c (code);
      EM_ASM ({
        var code = UTF8ToString ($0);
        setTimeout (function () {
          try { (0, eval) (code); }
          catch (e) { console.error ('TeXmacs: my-init-javascript.js: ' + e); }
        }, 0);
      }, (char*) c);
    }
  }
#endif
  if (my_init_cmds != "") {
    my_init_cmds= "(begin" * my_init_cmds * ")";
    exec_delayed (scheme_cmd (my_init_cmds));
  }
#ifdef OS_GNU_LINUX
  return; // in order to avoid segmentation faults
#elif defined OS_POWERPC_GNU_LINUX
  return; // in order to avoid segmentation faults
#endif
}

tm_server_rep::~tm_server_rep () {}

server::server (): rep (tm_new<tm_server_rep> ()) {}
server_rep* tm_server_rep::get_server () { return this; }

/******************************************************************************
* Miscellaneous routines
******************************************************************************/

void
tm_server_rep::style_clear_cache () {
  style_invalidate_cache ();

  array<url> vs= get_all_views ();
  for (int i=0; i<N(vs); i++)
    view_to_editor (vs[i]) -> init_style ();
}

void
tm_server_rep::refresh () {
  // the bars and the tools are described again to the page
  void forget_described_parts ();
  forget_described_parts ();
}

static const long   IDLE_CPU_THRESHOLD_MS   = 500;
static const time_t IDLE_CHECK_INTERVAL_MS  = 1000;

void
tm_server_rep::idle_monitor_tick () {
  time_t now_wall = texmacs_time ();
  if ((now_wall - idle_last_check_ms) < IDLE_CHECK_INTERVAL_MS) return;
  long   now_cpu  = cpu_time_ms ();
  time_t dt_wall  = now_wall - idle_last_check_ms;
  long   dt_cpu   = now_cpu  - idle_last_cpu_ms;
  long   cpu_rate = (dt_wall > 0) ? (dt_cpu * 1000L / dt_wall) : dt_cpu;

  idle_last_cpu_ms   = now_cpu;
  idle_last_check_ms = now_wall;
  idle_acc = cpu_rate < IDLE_CPU_THRESHOLD_MS ? idle_acc+1 : 0;
}

int
tm_server_rep::cpu_idle_time () {
  return idle_acc * IDLE_CHECK_INTERVAL_MS;
}

void
tm_server_rep::interpose_handler () {
#if defined (QTTEXMACS) || defined (AQUATEXMACS)
  // TeXmacs/Qt (and the NS port) handle delayed messages and socket
  // notification in their own runloop
  //server_listen_connections (0);
  //client_listen_connections (0);
#ifndef QTPIPES
  perform_select ();
#endif
  process_all_pipes ();
#else
  perform_select ();
  reap_pipe_children ();
  exec_pending_commands ();
#endif
  process_all_workers (); // the plugins which are Web Workers (browser)
  async_eval_pending ();
  // (the messages of the language servers, when they are part of the build
  // and one was started: see lsp_link.cpp)
  process_all_link_processors ();
  http_async_pending (); // the requests made with libcurl
#if !defined (QTTEXMACS) && !defined (AQUATEXMACS)
  // the plug-ins which make HTTP requests (request_link.cpp, the AI
  // engines): Qt and Cocoa process them with their pipes (process_all_pipes)
  process_all_requests ();
#endif

  if (!headless_mode) {
    int i, j;
    for (i=0; i<N(bufs); i++) {
      tm_buffer buf= (tm_buffer) bufs[i];

      for (j=0; j<N(buf->vws); j++) {
	tm_view vw= (tm_view) buf->vws[j];
	if (vw->place != 0) vw->ed->apply_changes ();
      }

      for (j=0; j<N(buf->vws); j++) {
	tm_view vw= (tm_view) buf->vws[j];
	if (vw->place != 0) vw->ed->animate ();
      }
    }
    windows_refresh ();
  }
  sync_databases ();
  idle_monitor_tick ();
}

void
tm_server_rep::wait_handler (string message, string arg) {
  if (has_current_window ())
    show_wait_indicator (editor_widget (get_current_editor ()), translate (message), arg);
  else
    cout << "TeXmacs] Please wait: " << message << " " << arg << "\n";
}

void
tm_server_rep::set_script_status (int i) {
  script_status= i;
}

void
tm_server_rep::set_printing_command (string cmd) {
  ::set_printing_cmd (cmd);
}

void
tm_server_rep::set_printer_page_type (string type) {
  printing_on= type;
}

string
tm_server_rep::get_printer_page_type () {
  return printing_on;
}

void
tm_server_rep::set_printer_dpi (string dpi) {
  printing_dpi= dpi;
}

void
tm_server_rep::set_default_zoom_factor (double zoom) {
  if (zoom >= 25.0 ) zoom= 25.0;
  if (zoom <=  0.04) zoom=  0.04;
  zoom= normal_zoom (zoom);
  def_zoomf= zoom;
}

double
tm_server_rep::get_default_zoom_factor () {
  return def_zoomf;
}

void
tm_server_rep::inclusions_gc (string which) {
  (void) which;
  // the layout is kept when no included file changed, and only the
  // includes of the files which did are typeset again (see
  // edit_typeset_rep::typeset_invalidate_inclusions)
  if (!refresh_inclusions ()) return;
  array<url> vs= get_all_views ();
  for (int i=0; i<N(vs); i++)
    if (view_to_editor (vs[i]) != NULL)
      view_to_editor (vs[i]) -> typeset_invalidate_inclusions ();
}

void
tm_server_rep::typeset_update_pictures () {
  array<url> vs= get_all_views ();
  for (int i=0; i<N(vs); i++)
    if (view_to_editor (vs[i]) != NULL)
      view_to_editor (vs[i]) -> typeset_invalidate_pictures ();
}

void
tm_server_rep::typeset_update (path p) {
  array<url> vs= get_all_views ();
  for (int i=0; i<N(vs); i++)
    if (view_to_editor (vs[i]) != NULL)
      view_to_editor (vs[i]) -> typeset_invalidate (p);
}

void
tm_server_rep::typeset_update_all () {
  array<url> vs= get_all_views ();
  for (int i=0; i<N(vs); i++)
    if (view_to_editor (vs[i]) != NULL)
      view_to_editor (vs[i]) -> typeset_invalidate_all ();
}

bool
tm_server_rep::is_yes (string s) {
  s= locase_all (s);
  string st= locase_all (translate ("yes"));
  return tm_forward_access (s, 0) == tm_forward_access (st, 0) || s == st;
}

static void
quit_texmacs_internal (int code) {
  close_all_pipes ();
  call ("quit-TeXmacs-scheme");
  clear_pending_commands ();
#ifdef QTTEXMACS
  del_obj_qt_renderer ();
#endif
#if defined(QTTEXMACS) && !defined(QTWKTEXMACS)
  qt_forget_deferred_deletes ();
#endif

#ifdef __EMSCRIPTEN__
  // in a page there is nothing to go back to: TeXmacs starts again, once
  // the home directory (the preferences just saved) is written to the
  // storage of the browser (see misc/wasm/web-pre.js); headless (node), it
  // ends as elsewhere. TeXmacs has asked about the unsaved documents: the
  // page does not ask again (tmFrame.leave, misc/wasm/frame.js)
  if (!is_headless ()) {
    // Tau: the core stops, and the page starts it again once the home
    // directory is written (tau-worker.js)
    emscripten_cancel_main_loop ();
    EM_ASM ({ if (Module.tauQuit) Module.tauQuit (); });
    return;
  }
#endif
#ifdef ADVANCED_DEVELOPER_MODE
  // Crashes sometimes occur when destructing Qt objects at exit.
  // Developers are invited to investigate this issue.
  // An example where it crashes with macOS SDK 14 and qt-6.8.2:
  //   open texmacs, write something in the buffer, close texmacs,
  //   and confirm exit in the lower status bar.
  exit (code);
#else
  _exit (code);
#endif
}

void
tm_server_rep::quit () {
  quit_texmacs_internal (0);
}

int
cpu_idle_time () {
  return get_server () -> cpu_idle_time ();
}

#ifdef TAUTEXMACS
void tau_run_deferred_quits ();  // Tau/tau_stubs.cpp
#endif

void
delete_deferred_widgets () {
  // the widgets which the GUI deletes once its event loop runs again
#if defined(QTTEXMACS) && !defined(QTWKTEXMACS)
  qt_delete_deferred ();
#endif
#ifdef TAUTEXMACS
  // (what the widgets which Scheme let go leave to be done)
  tau_run_deferred_quits ();
#endif
}


void
quit_TeXmacs_code (int code) {
  quit_texmacs_internal (code);
}

/******************************************************************************
* System commands
******************************************************************************/

void
tm_server_rep::shell (string s) {
  system (s);
}
