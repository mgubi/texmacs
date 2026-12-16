
/******************************************************************************
* MODULE     : tau_loop.cpp
* DESCRIPTION: The loop of the core of Tau: its turns
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The server of TeXmacs is the loop of the host (tau_host.hpp): a message
* of the page is handled (tau_input.cpp, tau_call.cpp), then the pending
* commands are run and the views which changed are drawn and sent, at most
* once each, and what Scheme has to say is said (tau-turn-end in
* kernel/gui/tau-turn.scm). The same happens at regular intervals without
* a message, for the delayed commands.
******************************************************************************/

#include <vector>
#include <string>
#include "Tau/tau_core.hpp"
#include "gui.hpp"
#include "iterator.hpp"
#include "boot.hpp"
#include "colors.hpp"
#include "font.hpp"
#include "editor.hpp"
#include "new_view.hpp"
#include "MuPDF/mupdf_renderer.hpp"
#include <unistd.h>

// The prototype of the drawing on the GPU of the page (mupdf_renderer.cpp,
// mupdf_record): the commands which drew a rectangle of a view, and the
// glyphs which they name for the first time, instead of its pixels
extern bool mupdf_record;
extern std::vector<int> mupdf_record_ops;
extern std::string mupdf_record_glyphs;
extern std::string mupdf_record_images;
bool tau_record_all= false;  // tau_record

/******************************************************************************
* The services of gui.hpp
******************************************************************************/

static void (*the_interpose_handler) (void) = NULL;

void
gui_open (int& argc, char** argv) {
  (void) argc; (void) argv;
  // (the colours which have names in the sources, black, white, red...:
  // an interface gives them their values, and without one they were all
  // nothing, a transparent black)
  initialize_colors ();
  void tau_install_glue (); // tau_glue.cpp
  tau_install_glue ();
}

void
gui_close () {
}

void
gui_interpose (void (*r) (void)) {
  the_interpose_handler= r;
}

/******************************************************************************
* A turn
******************************************************************************/

// A font whose file the network had not brought when TeXmacs first asked
// for it (fetchFont in misc/wasm/packages.js) has come. It was kept as a
// bad font, whose characters are drawn as missing: the fonts are forgotten
// and the documents typeset again, which makes them anew. The script of
// the packages calls this from outside a turn; the next turn does the work.
static bool fonts_arrived= false;

extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_font_arrived () {
  fonts_arrived= true;
}

static void
tau_follow_fonts () {
  if (!fonts_arrived) return;
  fonts_arrived= false;
  fonts_forget ();
  mupdf_fonts_forget ();
  array<url> vs= get_all_views ();
  for (int i= 0; i < N(vs); i++) {
    editor ed= view_to_editor (vs[i]);
    if (!is_nil (ed)) ed->typeset_invalidate_all ();
  }
}

// A change of the boldness of the glyphs ("gpu glyph boldness", set in the
// preferences) shows at once: the views are drawn again
static void
tau_follow_glyphs () {
  if (!mupdf_follow_glyph_settings ()) return;
  iterator<pointer> it= iterate (simple_widget_rep::all_widgets);
  while (it->busy ()) ((simple_widget_rep*) it->next ())->invalid_all= true;
}

static void tau_turn_now ();

// A turn which fails is said and the next one is made as usual: an error
// which came out of it ended the loop of the worker, and the delayed
// commands, the autosaves and the plugins then waited for the next message
void
tau_turn () {
  try {
    tau_turn_now ();
  }
  catch (string msg) {
    cerr << "tau: a turn failed: " << msg << "\n";
  }
  catch (...) {
    cerr << "tau: a turn failed\n";
  }
}

void tau_run_deferred_quits ();  // tau_stubs.cpp

static void
tau_turn_now () {
  // (TEXMACS_EDIT_PROFILE, ?profile in the page: where a turn spends its time)
  bool prof= edit_profile.on;
  double t0= prof ? tau_host_now () : 0, t1= t0, t2= t0, t3= t0;
  double draw_ms= 0, draw_px= 0;
  tau_follow_fonts ();
  tau_follow_glyphs ();
  // (the dialogs which went since the last turn: their views are closed)
  tau_run_deferred_quits ();
  array<simple_widget_rep*> views;
  iterator<pointer> it= iterate (simple_widget_rep::all_widgets);
  while (it->busy ()) views << (simple_widget_rep*) it->next ();
  // (a view which is not shown has no window: the editor cannot be asked)
  // (nor one which the resize of another one destroyed)
  for (int i=0; i<N(views); i++)
    if (simple_widget_rep::all_widgets->contains ((pointer) views[i]) &&
        views[i]->shown) views[i]->notify_resize ();
  if (the_interpose_handler != NULL) the_interpose_handler ();
  if (prof) t1= tau_host_now ();
  for (int i=0; i<N(views); i++) {
    simple_widget_rep* v= views[i];
    if (!simple_widget_rep::all_widgets->contains ((pointer) v)) continue;
    if (!v->shown || v->ren == NULL) continue;
    double d0= prof ? tau_host_now () : 0;
    mupdf_record= tau_record_all && tau_host_records (v->id);
    if (!v->repaint ()) continue;
    if (prof) { draw_ms += tau_host_now () - d0; draw_px += (double) (v->drawn_x2 - v->drawn_x1) * (v->drawn_y2 - v->drawn_y1); }
    int ew, eh, sx, sy, cx, cy;
    v->extents_in_pixels (ew, eh, sx, sy);
    v->cursor_in_pixels (cx, cy);
    if (mupdf_record) {
      tau_host_dlist (v->id, v->place_counter, v->px_w, v->px_h,
                      mupdf_record_ops.data (), (int) mupdf_record_ops.size (),
                      (const unsigned char*) mupdf_record_glyphs.data (),
                      (int) mupdf_record_glyphs.size (),
                      (const unsigned char*) mupdf_record_images.data (),
                      (int) mupdf_record_images.size (),
                      v->drawn_x1, v->drawn_y1, v->drawn_x2, v->drawn_y2,
                      ew, eh, sx, sy, cx, cy, v->shift_x, v->shift_y);
      mupdf_record_ops.clear ();
      mupdf_record_glyphs.clear ();
      mupdf_record_images.clear ();
    }
    else
      tau_host_paint (v->id, v->place_counter, v->px_w, v->px_h, v->pixels (),
                      v->drawn_x1, v->drawn_y1, v->drawn_x2, v->drawn_y2,
                      ew, eh, sx, sy, cx, cy, v->shift_x, v->shift_y);
  }
  tau_host_turn_done ();
  if (prof) t2= tau_host_now ();
  // what Scheme has to say to the page: the state of the buffers and of
  // the places when it changed, the parts, the dialogs (tau-turn.scm)
  string out= as_string (call ("tau-turn-end"));
  if (N(out) != 0) tau_post_json ("batch", "", out);
  if (prof) {
    t3= tau_host_now ();
    if (t3 - t0 >= 1)
      cout << "tau-profile turn: " << (t3 - t0) << " ms (editors "
           << (t1 - t0) << ", drawing " << draw_ms << ", sending "
           << (t2 - t1 - draw_ms) << ", pixels " << (int) draw_px
           << ", for the page " << (t3 - t2) << ")\n";
  }
}

void
gui_start_loop () {
  if (headless_mode) {
    // without a page there are no events: the delayed commands are run
    // until one of them quits (tm_server_rep::quit leaves the program)
    while (true) {
      if (the_interpose_handler != NULL) the_interpose_handler ();
      usleep (1000);
    }
  }
  // (the documents without a name which were saved aside when the core
  // last ended without the user: tau-files.scm)
  exec_delayed (scheme_cmd ("(tau-rescued-reopen)"));
  // (in a worker control does not come back here: tau_host_web.cpp)
  tau_host_loop (tau_turn);
}

/******************************************************************************
* What the tests and the benchmarks ask
******************************************************************************/

extern "C" {

// The files of the home directory were replaced under the core (a backup
// was restored, tau-worker.js): it makes no more turns, which would write
// over them, until the page starts again
EMSCRIPTEN_KEEPALIVE
void
tau_freeze () {
  tau_host_freeze ();
}

// The prototype of the drawing on the GPU of the page: with on, the views
// are said as lists of commands, which the page draws (mupdf_record); all
// of them are drawn again
EMSCRIPTEN_KEEPALIVE
void
tau_record (int on) {
  tau_record_all= mupdf_record= (on != 0);
  mupdf_record_ops.clear ();
  mupdf_record_glyphs.clear ();
  iterator<pointer> it= iterate (simple_widget_rep::all_widgets);
  while (it->busy ()) ((simple_widget_rep*) it->next ())->invalid_all= true;
  tau_turn ();
}

// The colour around the pages follows the colours of the page, light or
// dark (those of the system, or ?theme=): that of the Vue port in each
// (vue_widget.cpp); the views are drawn again
static int theme_dark= 0;

// The paper of the documents follows too, on the screen, unless the
// preference "dark paper" says no (screen_dark_paper, edit_typeset.cpp):
// when it changes, every document is typeset again with its style
static bool
dark_paper_follow () {
  extern bool screen_dark_paper;
  bool on= theme_dark != 0 &&
           get_user_preference ("dark paper", "on") == "on";
  if (on == screen_dark_paper) return false;
  screen_dark_paper= on;
  array<url> vs= get_all_views ();
  for (int i=0; i<N(vs); i++) {
    editor ed= view_to_editor (vs[i]);
    if (!is_nil (ed)) ed->notify_change (THE_ENVIRONMENT);
  }
  return true;
}

EMSCRIPTEN_KEEPALIVE
void
tau_theme (int dark) {
  theme_dark= dark;
  bool paper= dark_paper_follow ();
  color bg= dark != 0? rgb_color (30, 30, 32): rgb_color (160, 160, 160);
  if (bg == tm_background && !paper) return;
  tm_background= bg;
  iterator<pointer> it= iterate (simple_widget_rep::all_widgets);
  while (it->busy ()) ((simple_widget_rep*) it->next ())->invalid_all= true;
  tau_turn ();
}

// (the preference "dark paper" changed: tau-dark-paper-follow)
void
tau_dark_paper_changed () {
  if (dark_paper_follow ()) tau_turn ();
}

// A benchmark: with on, the views are not drawn, their drawing commands
// are counted (mupdf_dry in mupdf_renderer.cpp). Off: the counts are told
EMSCRIPTEN_KEEPALIVE
void
tau_dry (int on) {
  extern bool mupdf_dry;
  extern long mupdf_dry_n[6];
  extern long mupdf_dry_bytes;
  if (!on && mupdf_dry)
    cout << "tau-dry: glyphs " << (int) mupdf_dry_n[0]
         << ", rectangles " << (int) mupdf_dry_n[1]
         << ", paths " << (int) mupdf_dry_n[2]
         << ", pictures " << (int) mupdf_dry_n[3]
         << ", state " << (int) mupdf_dry_n[4]
         << ", copies " << (int) mupdf_dry_n[5]
         << ", bytes " << (int) mupdf_dry_bytes << "\n";
  for (int i= 0; i < 6; i++) mupdf_dry_n[i]= 0;
  mupdf_dry_bytes= 0;
  mupdf_dry= (on != 0);
}

} // extern "C"

/******************************************************************************
* What is said to the host
******************************************************************************/

void
tau_post_json (const char* kind, string part, string json) {
  c_string _part (part);
  c_string _json (json);
  tau_host_json (kind, _part, _json);
}
