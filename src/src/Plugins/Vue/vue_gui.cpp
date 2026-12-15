/******************************************************************************
* MODULE     : vue_gui.cpp
* DESCRIPTION: Vue GUI
* COPYRIGHT  : (C) 2025  Masssimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "file_watch.hpp"
#include "vue_gui.hpp"
#include "vue_widget.hpp"
#include "vue_gpu.hpp"

#include "array.hpp"
#include "hashmap.hpp"
#include "iterator.hpp"

#include "dictionary.hpp" // get_output_language

#include "message.hpp"
#include "window.hpp"
#include "font.hpp"

#include "analyze.hpp"
#include "convert.hpp"
#include "converter.hpp"
#include "scheme.hpp"
#include "gui_test.hpp"
#include "../../Scheme/Scheme/object.hpp" // blackbox_to_tmscm: a command given to Scheme (the file chooser)
#include "dictionary.hpp"
#include "locale.hpp"
#include "editor.hpp"
#include "new_view.hpp"      // get_current_editor()
#include <time.h>            // clock_gettime (wheel_stamp_of_x)
#include <stdio.h>           // fopen (wheel_kde_scroll_lines)
#include <stdlib.h>          // atoi
#include <string.h>          // strncmp
#include "image_files.hpp"
#include "boot.hpp"      // is_headless
#include "tm_window.hpp"
#include "new_window.hpp"   // buffer_to_windows (the tabs of the page)
#ifdef OS_MACOS
#include "MacOS/mac_utilities.h" // mac_beep
#include "vue_mac.hpp"  // the document in the title bar (vue_mac.mm)
#include <objc/runtime.h> // the NSWindow of a tool window, see set_on_top
#include <objc/message.h>
#endif
#include "sys_utils.hpp"     // get_env
#include "tm_configure.hpp"  // TEXMACS_VERSION (the frame of the page)
#include "file.hpp"          // load_string (scripted events)
#include "socket_notifier.hpp" // notifiers_active (pause of the loop)

#include <SDL3/SDL.h>
// SDL_SetMainReady, without SDL replacing main (TeXmacs has its own)
#define SDL_MAIN_HANDLED
#include <SDL3/SDL_main.h>
#include <unistd.h> // usleep (the headless loop)
#ifdef __EMSCRIPTEN__
#include <emscripten.h> // emscripten_set_main_loop
#include <emscripten/version.h> // __EMSCRIPTEN_major__ ... (the info of the page)
#ifdef USE_THORVG
#include <thorvg.h> // TVG_VERSION_MAJOR ... (the info of the page)
#endif
#endif
// SDL3_ttf serves only the rendering through SDL's own renderer (see
// vue_sdl_window_rep), which the browser build leaves out
#ifndef __EMSCRIPTEN__
#define VUE_SDL_RENDERER 1
#endif
#ifdef VUE_SDL_RENDERER
#include <SDL3_ttf/SDL_ttf.h>
#endif

// The Vue GUI draws with MuPDF: its windows and pictures are MuPDF pixmaps,
// drawn by mupdf_renderer (the experimental fitz_renderer, the other one,
// has gone; see the log of Plugins/MuPDF)
#if !MUPDF_RENDERER
#error "the Vue GUI needs MuPDF (MUPDF_RENDERER)"
#endif
#include "../MuPDF/mupdf_picture.hpp"
#include "../MuPDF/mupdf_renderer.hpp" // mupdf_image_gc

#include "clay.h"
extern "C" bool vue_clay_transitions_active (void); // clay.c
extern "C" int  vue_clay_capacity_report (char* buf, int n); // clay.c

/******************************************************************************
* The interface scaling
******************************************************************************/

// The preference "gui scaling" (Preferences > General > Interface scaling):
// "default", or a factor by which the whole interface is larger or smaller.
// It does what QT_SCALE_FACTOR does for the Qt interface (texmacs.cpp),
// which reads it at the start only; here a change is followed at once
// (vue_follow_interface_scale). TEXMACS_VUE_SCALE overrides it (tests),
// and then the scaling of the system below does not count.
static float interface_scale= 0.0f; // 0: not read yet
static int   primary_factor= 1; // the rounded density of the primary display

// The scaling of the system where SDL counts the windows in pixels and
// gives them a pixel density of 1 (Windows, X11): 150% or 200% on a 4K
// monitor is only in the content scale of the display, which nothing read,
// so the interface was drawn at 100%, tiny (#984). As Qt does there (its
// device pixel ratio, rounded by the policy "Round" of texmacs.cpp), the
// content scale of the primary display, rounded to an integer, multiplies
// the interface scaling: 1.25 stays 1, 1.5 and 1.75 give 2. It is read at
// each iteration of the loop with the preference, so that a change of the
// scaling of the system is followed on Windows (on X11 SDL reads Xft.dpi
// once: a change there takes a restart). (On macOS and Wayland the scaling
// of the system is the pixel density of the windows, see points_factor;
// the content scale there is 1.)
static float
system_interface_scale () {
#if defined(__EMSCRIPTEN__) || defined(__APPLE__)
  return 1.0f;
#else
  if (!SDL_WasInit (SDL_INIT_VIDEO)) return 1.0f;
  const char* driver= SDL_GetCurrentVideoDriver ();
  if (driver == NULL ||
      (strcmp (driver, "windows") != 0 && strcmp (driver, "x11") != 0))
    return 1.0f;
  float c= SDL_GetDisplayContentScale (SDL_GetPrimaryDisplay ());
  if (!(c > 0.0f)) return 1.0f;
  return (float) max (1, (int) (c + 0.5f));
#endif
}

static float
read_interface_scale () {
  static string forced= get_env ("TEXMACS_VUE_SCALE");
  string v= forced;
  if (N(v) == 0) v= get_user_preference ("gui scaling", "default");
  double x= is_double (v) ? as_double (v) : 1.0;
  if (!(x > 0.0)) x= 1.0;
  if (N(forced) == 0) x *= system_interface_scale ();
  return (float) x;
}

static float
vue_interface_scale () {
  if (interface_scale <= 0.0f) interface_scale= read_interface_scale ();
  return interface_scale;
}

// The points of the display per point of TeXmacs which its pixel density
// adds to the interface scaling: n / d, where d is the pixel density of
// the display and n the integer it is rounded to, the factor the windows
// are drawn at (see vue_scaling). It is 1 at an integer density (macOS,
// and Linux at 100% or 200%), but a fractional scaling of the display
// (GNOME on Wayland at 150% or 167%, where SDL counts the windows in
// points of d pixels) has the interface drawn at n pixels per point: a
// dialog sized to contents measured at 2 pixels per point got as many
// points of the display, 1.67 pixels each at 167%, and its contents were
// squeezed into 83% of the room they needed, the text cut on the right
// and the buttons on the bottom (#376); at 125% it came out a quarter too
// large. With this factor the sizes are those of the Qt port, whose
// logical pixels are n device pixels (the rounding policy "Round" set in
// texmacs.cpp). (On X11 and Windows SDL counts the windows in pixels and
// gives them a density of 1: nothing changes there.) The sizes of a window
// take the factor of its own display (vue_sdl_base_window_rep::points),
// the positions and the extents of the screen that of the primary display,
// display_points, set by update_display_points (TEXMACS_VUE_DENSITY, which
// forces the density, forces it too). In the browser the density is not
// rounded and the factor stays 1.
static double display_points= 1.0;

static double
points_factor (float d) {
#ifdef __EMSCRIPTEN__
  (void) d;
  return 1.0;
#else
  if (d <= 0.0f) return display_points;
  return (double) max (1, (int) (d + 0.5f)) / (double) d;
#endif
}

// As with Qt, where the scaling makes the logical pixels larger, the
// positions and the sizes of the windows which TeXmacs sees (PIXEL per
// point) are the points of the display divided by the scaling: a window
// of 800 points is 1600 points wide at a scaling of 2, and still holds as
// much. Every length which goes to or comes from SDL takes one of these,
// with the factor above of the display concerned (by default the primary)
static inline float
sdl_pointsf (SI v, double f= display_points) {
  return (float) ((double) v * vue_interface_scale () * f / PIXEL);
}

static inline int
sdl_points (SI v, double f= display_points) {
  double x= floor ((double) v * vue_interface_scale () * f / PIXEL + 0.5);
  return (int) max (-2.0e9, min (2.0e9, x)); // (the limits may be huge)
}

static inline SI
tm_length (double points, double f= display_points) {
  double x= floor (points * PIXEL / (vue_interface_scale () * f) + 0.5);
  return (SI) max (-2.0e9, min (2.0e9, x));
}



/*****************************************************************************/
// UI layout context (maybe refactor in a structure)

// pointer info (the per-window events are stored in vue_window_rep::input)
extern unsigned int mouse_state;
extern unsigned int mouse_presses; // counts the presses (the help balloons)

// scripted events (development aid, see TEXMACS_VUE_SCRIPT below)
static bool script_active= false;
static unsigned int script_buttons= 0;  // buttons held down by the script
static vue_window last_created_window= NULL;
static vue_window script_win= NULL;     // target window of the script
static vue_window snapshot_win= NULL;   // window whose next redraw is saved as
static string snapshot_name;            // <snapshot dir>/<snapshot_name>.png
static void script_init ();
static int script_exec (string line);
static bool script_pump= false; // call (gui-test-pump) at each turn of the loop
// while a script runs, the texts drawn in each window at its last frame
// (gui_test_texts): the window being drawn, and its texts
static vue_window gt_render_win= NULL;
static hashmap<int,array<string> > gt_texts ((array<string> ()));
static void gt_frame_start (vue_window win);
static void gt_record (Clay_BoundingBox b, string e);
static void script_clipboard (string txt);


extern bool debug_clay;

// list of commands
extern list<command>& cmd_list;

extern vue_window current_window; // used during layout to propagate information

void gui_init_context();
void gui_finalize_context();


//******************************************************************************
// vue_window

int nr_windows= 0;
hashmap<SDL_Window*, pointer> Window_to_window;
hashmap<int, pointer> id_to_window;

static bool single_window_mode ();

// Dialogs (the windows which are neither documents nor popups, see
// plain_window) are told to the window manager as dialogs, as the Qt port
// does with Qt::Dialog, so that the tiling ones (i3, sway, Hyprland,
// bspwm...) float them (issue #391): on X11 the type of window DIALOG (the
// hint SDL_HINT_X11_WINDOW_TYPE, read when the window is made) and
// everywhere but macOS the document window of the moment as their parent
// (WM_TRANSIENT_FOR on X11, xdg_toplevel.set_parent on Wayland, the owner
// on Windows). Not SDL_WINDOW_UTILITY, which makes a palette without an
// entry in the task bar on X11 and drops the parent on Windows. On macOS a
// child window (addChildWindow) moves with its parent, which the dialogs
// of TeXmacs do not. SDL destroys the children of a window with it: a
// document window lets its dialogs go first (see the destructor).
static bool making_dialog= false;
static SDL_Window* last_document_sdl= NULL; // the last document window made

// The balloons (tooltip_window_widget) are tooltip windows of SDL, made
// with SDL_CreatePopupWindow as children of the window of TeXmacs which has
// the keyboard (#399). They were windows of their own, borderless and "not
// focusable": on Wayland a window of its own cannot be placed by the
// application, and the compositor gives it the keyboard when it shows, so
// that the editor lost the focus and closed the balloon at once (and the
// window managers of X11 may do the same). A tooltip of SDL is an
// xdg_popup on Wayland, an override-redirect window on X11 and a child
// window on macOS, at a place relative to its parent; it never takes the
// keyboard and the pointer goes through it to the window under it.
static bool making_tooltip= false;

class vue_sdl_base_window_rep : public vue_window_rep {
public:
  SDL_Window *sdl_win;
  SI Min_w, Min_h, Max_w, Max_h; // size limits, 0 if unset
  bool on_top;       // a tool window, above the other windows of TeXmacs
  bool level_raised; // ... and currently at the level of SDL's "on top"
  bool document= false; // the window of an editor (see plain_window)
  // shown without taking the focus from the window which has it (see
  // gui_set_next_window_without_focus)
  bool activate= true;
  // the geometry last seen (see track_geometry), in points; unknown while
  // saved_w < 0
  int  saved_x, saved_y, saved_w, saved_h;
  // the parent of a balloon which is a tooltip of SDL (see making_tooltip),
  // whose position is relative to it; NULL for the other windows
  SDL_Window* tooltip_parent= NULL;
  // the factor of the points of its display (see points_factor) which its
  // sizes and size limits take; 0 until known (see update_density)
  double points= 0.0;
  double size_points () { return points > 0.0 ? points : display_points; }
  double display_factor (); // the factor of the display it is on now
  void   follow_display (); // its size follows a change of that factor

  // adopt: an SDL window taken over from a window being destroyed (the
  // host of single-window mode, see forget_host), instead of a new one
  vue_sdl_base_window_rep (vue_widget w, string name, bool popup= false,
                           SDL_Window* adopt= NULL);
  ~vue_sdl_base_window_rep ();

  void *platform_window () { return (void*)sdl_win; }

  void   destroy_event ();
  void   update_title ();  // the name and the marker of unsaved changes
  // what the title bar shows: the name, the marker and, on macOS, the file
  // (also for the editor which fills the host, see promoted)
  void   show_title (string name, bool edited, string file);
  void   set_name (string name);
  string get_name ();
  void   set_modified (bool flag);
  void   set_file (string file);
  // the name, the marker and the file at once (the document of a tab)
  void   set_document (string name, bool flag, string file);
  void   saved ();
#ifdef OS_MACOS
  // the represented file and edited flag given to the NSWindow
  string shown_path;
  int    shown_edited= -1; // unknown
  // the file is local but does not exist yet: Save as renames the buffer
  // (SLOT_FILE) before it writes the file, and an unchanged document gets
  // no new SLOT_MODIFIED either, so the file is looked for again when the
  // document is saved (SLOT_MODIFIED false, see saved)
  bool   file_pending= false;
  void*  cocoa_window ();
#endif
  void   set_visibility (bool flag);
  void   set_full_screen (bool flag);
  void   set_on_top (bool flag);
  void   follow_app_focus (); // an on-top window leaves its level with the app
  void   track_geometry ();   // the user moved or resized the window
  void   set_size (SI w, SI h);
  void   set_size_limits (SI min_w, SI min_h, SI max_w, SI max_h);
  void   update_density (); // the pixel density of its display (override)
  void   get_size (SI& w, SI& h);
  void   get_size_limits (SI& min_w, SI& min_h, SI& max_w, SI& max_h);
  void   set_position (SI x, SI y);
  void   get_position (SI& x, SI& y);
  
  void process_layout ();
  void layout_size (int& w, int& h);
  void orphan (); // the parent of the tooltip goes (see the destructor)
};

int vue_window_rep::serial= 1; // serial identifier for windows

// single-window mode (see "Single-window mode" below)
static bool close_hosted_windows (vue_window w);
static void host_changed ();

#ifdef VUE_SDL_RENDERER
static inline Clay_Dimensions SDL_MeasureText(Clay_StringSlice text, Clay_TextElementConfig *config, void *userData)
{
  TTF_Font **fonts= (TTF_Font **)userData;
  TTF_Font *font= fonts[config->fontId];
  int width, height;

  TTF_SetFontSize(font, config->fontSize);
  if (!TTF_GetStringSize(font, text.chars, text.length, &width, &height)) {
      SDL_LogError(SDL_LOG_CATEGORY_ERROR, "Failed to measure text: %s", SDL_GetError ());
  }

  return (Clay_Dimensions) { (float) width, (float) height };
}
#endif

// Clay reports its problems through this handler and goes on, skipping the
// offending element. Each kind is printed a few times and then suppressed,
// since a layout which goes wrong goes wrong on every frame.
//
// Two of them need more than the message Clay gives. An exhausted internal
// array and a genuine out of bounds read are both reported as
// CLAY_ERROR_TYPE_INTERNAL_ERROR with the same text, so the occupancy of
// the arrays is printed with it: one at its capacity says which to enlarge,
// none at capacity says the access itself was wrong and is worth reporting
// upstream. The window and the element being laid out are named too, since
// a context belongs to one window and an error says nothing about which.
void HandleClayErrors (Clay_ErrorData errorData) {
  static int reported[16];
  const int max_reports= 3;
  int kind= (int) errorData.errorType;
  if (kind < 0 || kind >= 16) kind= 15;
  int seen= reported[kind]++;
  if (seen >= max_reports) return;
  cout << "TeXmacs] Clay error (" << kind << "): "
       << string (errorData.errorText.chars, errorData.errorText.length) << LF;
  char report[512];
  int full= vue_clay_capacity_report (report, 512);
  cout << "TeXmacs]   " << string (report) << LF;
  cout << "TeXmacs]   window " << (current_window != NULL
                                   ? as_string (current_window->id)
                                   : string ("none"));
  if (current_window != NULL && N(current_window->name) > 0)
    cout << " (" << current_window->name << ")";
  cout << ", last widget laid out: "
       << (N(layout_who) > 0 ? layout_who : string ("?")) << LF;
  if (kind == (int) CLAY_ERROR_TYPE_INTERNAL_ERROR)
    cout << "TeXmacs]   " << (full > 0
          ? string ("an internal array is full: raise its capacity")
          : string ("no array is full: an out of bounds access, report it "
                    "to Clay with the element above")) << LF;
  if (seen + 1 == max_reports)
    cout << "TeXmacs]   (further errors of this kind are not reported)" << LF;
}

#ifdef VUE_SDL_RENDERER
static TTF_Font **ttf_fonts= NULL; // fonts cache
#endif

// The layout context of a window (SDL or virtual): its own Clay context and
// arena. The previous context is restored, since a window may be created in
// the middle of the layout of another one.
static void
init_window_clay (vue_window_rep* w, int win_w, int win_h) {
  Clay_Context *save_ctx= Clay_GetCurrentContext ();
  // the element hash map must hold the ids of the previous frame and of
  // the current one together (the stale ones go at the next layout), so
  // a window whose widgets are rebuilt (a tool with a long list) needs
  // twice its largest frame; the default 8192 was exceeded by the macros
  // editor
  Clay_SetMaxElementCount (32768);
  uint64_t totalMemorySize= Clay_MinMemorySize ();
  static bool reported= false;
  if (!reported) { cout << "Vue: Clay arena " << (totalMemorySize >> 20) << " MB per window" << LF; reported= true; }
  w->clay_arena= (Clay_Arena) {
      .capacity= (size_t) totalMemorySize,
      .memory=  (char*) SDL_malloc (totalMemorySize)
  };
  if (w->clay_arena.memory == NULL) FAILED ("Vue: cannot allocate the layout arena");
  w->clay_ctx= Clay_Initialize (w->clay_arena, (Clay_Dimensions) { (float) win_w, (float) win_h }, (Clay_ErrorHandler) { HandleClayErrors });
  Clay_SetCurrentContext (save_ctx);
  w->clay_debug= false;
  w->last_layout_time= 0;
  w->transitions_active= false;
}

#ifndef __EMSCRIPTEN__
// The logo of TeXmacs Vue (misc/icons/vue-logo), as the icon of its windows
// (in the Dock of macOS, the task bar elsewhere): read once, with MuPDF, and
// with its alpha no longer premultiplied, as SDL wants it
static SDL_Surface*
vue_logo_surface () {
  static SDL_Surface* icon= NULL;
  static bool tried= false;
  if (tried) return icon;
  tried= true;
  url u= resolve (url ("$TEXMACS_PATH") * url ("misc/images/texmacs-vue-256.png"));
  if (is_none (u)) return NULL;
  fz_image* im= mupdf_load_image (u);
  fz_pixmap* pix= mupdf_pixmap_from_image (im);
  fz_context* ctx= mupdf_context ();
  if (im != NULL) fz_drop_image (ctx, im);
  if (pix == NULL) return NULL;
  int w= fz_pixmap_width (ctx, pix), h= fz_pixmap_height (ctx, pix);
  if (fz_pixmap_components (ctx, pix) == 4 && fz_pixmap_alpha (ctx, pix)) {
    icon= SDL_CreateSurface (w, h, SDL_PIXELFORMAT_RGBA32);
    if (icon != NULL) {
      unsigned char* src= fz_pixmap_samples (ctx, pix);
      int stride= fz_pixmap_stride (ctx, pix);
      for (int y= 0; y < h; y++) {
        unsigned char* p= src + y * stride;
        unsigned char* q= ((unsigned char*) icon->pixels) + y * icon->pitch;
        for (int x= 0; x < w; x++, p += 4, q += 4) {
          int a= p[3];
          for (int c= 0; c < 3; c++) q[c]= a == 0 ? 0 : (unsigned char) min (255, (p[c] * 255 + a / 2) / a);
          q[3]= (unsigned char) a;
        }
      }
    }
  }
  fz_drop_pixmap (ctx, pix);
  return icon;
}
#endif

/******************************************************************************
* Windows which leave the screen on Wayland (#376)
******************************************************************************/

// Where the compositor draws no title bar (GNOME), SDL has libdecor draw
// the title bar and the borders of the windows, with the plugin of the
// system (libdecor-gtk.so). SDL destroys those decorations as soon as a
// window is hidden or destroyed (libdecor_frame_unref). If the pointer was
// on them (the title bar, or the borders and their shadow, which reach
// well around the window), the compositor tells afterwards that it left a
// surface the client has destroyed meanwhile: a leave event with a null
// surface, which the GTK plugin ignores (up to libdecor 0.2.5, the version
// of Fedora 44; fixed in its master branch). The plugin then keeps the
// destroyed surface as the one under the pointer, and the next motion or
// click reads it, freed: the crash of #376, after Esc in the question of
// Ctrl+Q with the pointer on the title bar of the question. So such a
// window first leaves the screen by itself, a null buffer committed to its
// surface, which the compositor answers with the leave events while the
// decorations still exist; SDL hides or destroys it a moment later (see
// retire_windows), the surfaces of its decorations with it. The moment is
// a heuristic: 500 ms after the null commit, and only once the events
// have been read after them (GNOME sends the leave events within a frame
// or two, the plugin handles them when SDL pumps the events). Only the
// windows which libdecor decorates: not the popups, the balloons and the
// borderless windows (the menus), and only once SDL has shown them fully
// (a turn of the loop after SDL_ShowWindow, which waits for the first
// configure), and when libdecor is there at all.

static int    loop_turns= 0;     // the turns of the loop (see retire_note_shown)
static time_t last_pump_time= 0; // when SDL last read the events (loop_poll)

// SDL shows the window w, taking the keyboard focus if activate (see
// gui_set_next_window_without_focus)
static void
sdl_show_window (SDL_Window* w, bool activate) {
  if (activate) { SDL_ShowWindow (w); return; }
  SDL_SetHint (SDL_HINT_WINDOW_ACTIVATE_WHEN_SHOWN, "0");
  SDL_ShowWindow (w);
  SDL_ResetHint (SDL_HINT_WINDOW_ACTIVATE_WHEN_SHOWN);
}

#if !defined(__EMSCRIPTEN__) && !defined(OS_MACOS) && !defined(OS_MINGW)
#include <dlfcn.h>

struct retiring_window {
  SDL_Window* w;
  time_t until;  // not before (see above), nor before the events are read
  bool   destroy; // destroyed by SDL, else hidden
  bool   reshow;  // shown again by SDL once hidden (see retire_defer_show)
  bool   activate; // ... taking the keyboard focus
};
static array<retiring_window*> retiring; // windows off the screen, still alive
static hashmap<SDL_Window*,int> shown_turn (-1); // when show_window showed it

static int
retiring_index (SDL_Window* w) {
  for (int i= 0; i < N(retiring); i++)
    if (retiring[i]->w == w) return i;
  return -1;
}

static void
retiring_remove (int i) {
  tm_delete (retiring[i]);
  retiring= append (range (retiring, 0, i), range (retiring, i+1, N(retiring)));
}

// libdecor, which SDL loads where the compositor draws no decorations
// (loaded at the start of the video, before the first window)
static bool
libdecor_loaded () {
  static int found= -1;
  if (found < 0) found= (dlopen ("libdecor-0.so.0", RTLD_NOW | RTLD_NOLOAD) != NULL) ? 1 : 0;
  return found == 1;
}

// A null buffer committed to the surface of the SDL window w, which unmaps
// it with its decorations (SDL commits one too when it hides a window).
// The functions are those of the libwayland-client which SDL has loaded:
// TeXmacs is not linked with it (false when they are not there)
static bool
wayland_unmap (SDL_Window* w) {
  typedef void* (*marshal_t) (void*, uint32_t, const void*, uint32_t, uint32_t, ...);
  typedef uint32_t (*version_t) (void*);
  typedef int (*flush_t) (void*);
  static bool loaded= false;
  static marshal_t marshal= NULL;
  static version_t version= NULL;
  static flush_t flush= NULL;
  if (!loaded) {
    loaded= true;
    void* lib= dlopen ("libwayland-client.so.0", RTLD_NOW | RTLD_NOLOAD);
    if (lib != NULL) {
      marshal= (marshal_t) dlsym (lib, "wl_proxy_marshal_flags");
      version= (version_t) dlsym (lib, "wl_proxy_get_version");
      flush= (flush_t) dlsym (lib, "wl_display_flush");
    }
  }
  if (marshal == NULL || version == NULL || flush == NULL) return false;
  SDL_PropertiesID props= SDL_GetWindowProperties (w);
  void* surface= SDL_GetPointerProperty (props, SDL_PROP_WINDOW_WAYLAND_SURFACE_POINTER, NULL);
  void* display= SDL_GetPointerProperty (props, SDL_PROP_WINDOW_WAYLAND_DISPLAY_POINTER, NULL);
  if (surface == NULL || display == NULL) return false;
  uint32_t v= version (surface);
  marshal (surface, 1 /* wl_surface.attach */, NULL, v, 0, (void*) NULL, (int32_t) 0, (int32_t) 0);
  marshal (surface, 6 /* wl_surface.commit */, NULL, v, 0);
  flush (display);
  return true;
}

// show_window shows the SDL window w (see the conditions above)
static void
retire_note_shown (SDL_Window* w) {
  shown_turn (w)= loop_turns;
}

// the SDL window w is destroyed
static void
retire_forget (SDL_Window* w) {
  shown_turn->reset (w);
}

// Hides (destroy false) or destroys the SDL window w: at once, but for a
// window decorated by libdecor on Wayland, which leaves the screen at once
// and is hidden or destroyed by SDL a moment later (see above)
static void
retire_sdl_window (SDL_Window* w, bool destroy) {
  int i= retiring_index (w);
  if (i >= 0) {
    // (no longer to be shown again)
    retiring[i]->reshow= false;
    if (destroy) { retiring[i]->destroy= true; retire_forget (w); }
    return;
  }
  const char* driver= SDL_GetCurrentVideoDriver ();
  SDL_WindowFlags f= SDL_GetWindowFlags (w);
  int shown= shown_turn[w];
  if (destroy) shown_turn->reset (w);
  if (driver != NULL && strcmp (driver, "wayland") == 0 &&
      !(f & (SDL_WINDOW_HIDDEN | SDL_WINDOW_TOOLTIP | SDL_WINDOW_POPUP_MENU |
             SDL_WINDOW_BORDERLESS)) &&
      shown >= 0 && shown < loop_turns && libdecor_loaded () &&
      wayland_unmap (w)) {
    retiring_window* r= tm_new<retiring_window> ();
    r->w= w;
    r->until= texmacs_time () + 500;
    r->destroy= destroy;
    r->reshow= false;
    r->activate= true;
    retiring << r;
    return;
  }
  if (destroy) SDL_DestroyWindow (w);
  else SDL_HideWindow (w);
}

// The window w is to be shown again (or was given to another window which
// shows it, see forget_host) before SDL has hidden it: it is shown once
// SDL has hidden it (see retire_windows), not before, since hiding it now
// would destroy its decorations before the compositor has said that the
// pointer left them (the crash of #376 again, after a click on the close
// button of the host). Meanwhile it is not drawn (see sdl_window_shown).
// Whether it was deferred so.
static bool
retire_defer_show (SDL_Window* w, bool activate) {
  int i= retiring_index (w);
  if (i < 0 || retiring[i]->destroy) return false;
  retiring[i]->reshow= true;
  retiring[i]->activate= activate;
  return true;
}

static bool
is_retiring (SDL_Window* w) {
  return retiring_index (w) >= 0;
}

extern bool gui_needs_update; // below: the loop has work to do

// SDL hides or destroys the windows whose moment has come (all of them
// when TeXmacs ends)
static void
retire_windows (bool all) {
  if (N(retiring) == 0) return;
  time_t now= texmacs_time ();
  for (int i= N(retiring) - 1; i >= 0; i--) {
    retiring_window* r= retiring[i];
    if (all || (now >= r->until && last_pump_time >= r->until)) {
      SDL_Window* w= r->w;
      bool destroy= r->destroy, reshow= r->reshow, activate= r->activate;
      retiring_remove (i);
      if (destroy) { retire_forget (w); SDL_DestroyWindow (w); }
      else {
        SDL_HideWindow (w);
        if (reshow && !all) {
          sdl_show_window (w, activate);
          retire_note_shown (w);
          gui_needs_update= true; // draw it again
        }
      }
    }
  }
}
#else
static void
retire_sdl_window (SDL_Window* w, bool destroy) {
  if (destroy) SDL_DestroyWindow (w);
  else SDL_HideWindow (w);
}
static void retire_note_shown (SDL_Window* w) { (void) w; }
static void retire_forget (SDL_Window* w) { (void) w; }
static bool retire_defer_show (SDL_Window* w, bool a) { (void) w; (void) a; return false; }
static bool is_retiring (SDL_Window* w) { (void) w; return false; }
static void retire_windows (bool all) { (void) all; }
#endif

// Whether the SDL window w is on the screen for TeXmacs: shown by SDL, and
// not leaving the screen (see retire_sdl_window)
static bool
sdl_window_shown (SDL_Window* w) {
  return !(SDL_GetWindowFlags (w) & SDL_WINDOW_HIDDEN) && !is_retiring (w);
}

// The parent of a balloon (see making_tooltip): the window of TeXmacs
// with the keyboard, else the one under the pointer, else the last
// document window, if it is shown and is no popup; NULL if there is none
static SDL_Window*
tooltip_parent_window () {
  SDL_Window* l[3]= { SDL_GetKeyboardFocus (), SDL_GetMouseFocus (),
                      last_document_sdl };
  for (int i= 0; i < 3; i++) {
    SDL_Window* w= l[i];
    if (w == NULL || !Window_to_window->contains (w)) continue;
    vue_sdl_base_window_rep* v= (vue_sdl_base_window_rep*) Window_to_window[w];
    if (v->popup || !sdl_window_shown (w) ||
        (SDL_GetWindowFlags (w) & SDL_WINDOW_MINIMIZED)) continue;
    return w;
  }
  return NULL;
}

vue_sdl_base_window_rep::vue_sdl_base_window_rep (vue_widget _content, string _name, bool _popup,
                                                  SDL_Window* adopt)
: vue_window_rep (_content, _name, _popup), Min_w (0), Min_h (0), Max_w (0), Max_h (0),
  on_top (false), level_raised (false), saved_x (0), saved_y (0), saved_w (-1), saved_h (-1)
{
  if (DEBUG_VUE) debug_widgets << "create vue_sdl_base_window_rep " << id << (popup ? " (popup)" : "") << LF;
  if (adopt != NULL) {
    // the window is already on the screen, with its title and its input
    the_name= name;
    mod_name= name;
    sdl_win= adopt;
#ifdef OS_MACOS
    // the proxy icon and the edited dot of the window it was are not ours
    vue_mac_set_document (cocoa_window (), NULL, false);
    shown_edited= 0;
#endif
    nr_windows++;
    Window_to_window (sdl_win)= (void*) this;
    id= serial++;
    id_to_window (id)= this;
    int win_w, win_h;
    SDL_GetWindowSize (sdl_win, &win_w, &win_h);
    set_identifier (abstract (content), id);
    notify_position (abstract (content), 0, 0);
    notify_size (abstract (content), win_w, win_h);
    init_window_clay (this, win_w, win_h);
    update_density ();
    visible_requested= ready_to_show= true;
    // (not shown while it is leaving the screen: it is shown again once SDL
    // has hidden it, when its new owner asks for it, see retire_defer_show)
    shown= sdl_window_shown (sdl_win);
    return;
  }
  // windows start hidden and are shown once laid out, see set_visibility
  SDL_WindowFlags flags= SDL_WINDOW_HIGH_PIXEL_DENSITY | SDL_WINDOW_RESIZABLE |
                         SDL_WINDOW_HIDDEN;
  // (in the browser the canvas has the size the page gives it, below the
  // frame of the page: SDL_WINDOW_FILL_DOCUMENT would hide the frame)
  if (popup)
    // popups and tooltips are undecorated, start hidden and stay on top;
    // they are shown via SLOT_VISIBILITY once positioned
    flags= SDL_WINDOW_HIGH_PIXEL_DENSITY | SDL_WINDOW_BORDERLESS |
           SDL_WINDOW_ALWAYS_ON_TOP | SDL_WINDOW_HIDDEN | SDL_WINDOW_NOT_FOCUSABLE;
  // drawn by the GPU (vue_gpu.cpp): every window has a drawable of the
  // backend (GL or Metal), and the first one makes the context or the
  // device which they all share
  bool gpu= vue_gpu_enabled ();
  if (gpu) { vue_gpu_prepare (); flags |= (SDL_WindowFlags) vue_gpu_window_flags (); }
  int win_w= 200, win_h= 200;
  int win_x=30, win_y= 30;
  // the name a window is created with is its title until TeXmacs gives it
  // one (SLOT_NAME): the two must agree, or the first unsaved change would
  // replace the title by its marker alone
  the_name= name;
  mod_name= name;
  c_string buf (cork_to_utf8 (name));
  bool x11_dialog= making_dialog && !popup &&
                   strcmp (SDL_GetCurrentVideoDriver () ? SDL_GetCurrentVideoDriver () : "", "x11") == 0;
  if (x11_dialog) SDL_SetHint (SDL_HINT_X11_WINDOW_TYPE, "_NET_WM_WINDOW_TYPE_DIALOG");
  sdl_win= NULL;
#ifndef __EMSCRIPTEN__
  if (popup && making_tooltip) {
    // a balloon: a tooltip of SDL, child of the window with the keyboard
    // (or a window of its own as the other popups if there is none)
    SDL_Window* parent= tooltip_parent_window ();
    SDL_WindowFlags tf= (flags & ~(SDL_WINDOW_BORDERLESS |
                                   SDL_WINDOW_ALWAYS_ON_TOP |
                                   SDL_WINDOW_NOT_FOCUSABLE)) |
                        SDL_WINDOW_TOOLTIP;
    if (parent != NULL)
      sdl_win= SDL_CreatePopupWindow (parent, win_x, win_y, win_w, win_h, tf);
    if (sdl_win != NULL) tooltip_parent= parent;
  }
#endif
  if (sdl_win == NULL) sdl_win= SDL_CreateWindow (buf, win_w, win_h, flags);
  if (x11_dialog) SDL_ResetHint (SDL_HINT_X11_WINDOW_TYPE);
  if (!sdl_win) {
    // nothing sensible can be done without a window
    SDL_LogError (SDL_LOG_CATEGORY_APPLICATION, "Couldn't create window: %s", SDL_GetError ());
    FAILED ("Vue: cannot create a window");
  }
  // the context exists before anything is drawn: the editors make their
  // backing stores before their window is first drawn
  if (gpu) vue_gpu_attach (sdl_win);
  
  nr_windows++;
  last_created_window= this;
#ifndef __EMSCRIPTEN__
  if (!popup) {
    SDL_Surface* icon= vue_logo_surface ();
    if (icon != NULL) SDL_SetWindowIcon (sdl_win, icon);
  }
#endif
  SDL_SetWindowPosition (sdl_win, win_x, win_y);
#if !defined(OS_MACOS) && !defined(__EMSCRIPTEN__)
  if (making_dialog && !popup) {
    // the parent: the document window with the keyboard, else the last one
    // made (a dialog opened at the start, before any window has the focus)
    SDL_Window* parent= NULL;
    SDL_Window* focus= SDL_GetKeyboardFocus ();
    if (focus != NULL && Window_to_window->contains (focus) &&
        ((vue_sdl_base_window_rep*) Window_to_window[focus])->document)
      parent= focus;
    if (parent == NULL) parent= last_document_sdl;
    if (parent != NULL) SDL_SetWindowParent (sdl_win, parent);
  }
#endif
  Window_to_window (sdl_win)= (void*) this;
  id= serial++;
  id_to_window (id)= this;
  
  // (no keys for a balloon, which never has the keyboard)
  if (tooltip_parent == NULL) SDL_StartTextInput (sdl_win);
  
  // update widget state
  set_identifier (abstract (content), id);
  notify_position (abstract (content), 0, 0);
  notify_size (abstract (content), win_w,  win_h);
  
  init_window_clay (this, win_w, win_h);
  update_density ();
}

// The interface scaling of a window on a display of pixel density d, as Qt
// does it. There the density of the display is rounded to an integer n
// (the rounding policy "Round" set in texmacs.cpp) and QT_SCALE_FACTOR
// multiplies it as it is: a point of TeXmacs takes e = n * scale device
// pixels, whatever the scale. Here the renderers want an integer number of
// pixels per point, so the window is laid out and drawn at r, the integer
// nearest to e, and presented scaled by e / r when the two differ (0.5 on
// a display of density 1: drawn at 1x, presented at half its size).
// In a browser the density is that of the display times the zoom of the
// page, which the user sets in small steps and expects everything to
// follow: it is taken as it is, not rounded (rounded, a zoom of 120% on a
// display of density 2 made the interface smaller, 2 pixels per point of
// 2.4, and one of 125% larger than asked, 3 of 2.5).
static void
vue_scaling (float d, int& r, float& present) {
#ifdef __EMSCRIPTEN__
  float n= max (0.25f, d);
#else
  int n= max (1, (int) (d + 0.5f));
#endif
  float e= n * vue_interface_scale ();
  r= max (1, (int) (e + 0.5f));
  present= e / r;
  if (fabsf (present - 1.0f) < 0.005f) present= 1.0f;
}

static int
vue_drawing_factor (float d) {
  int r; float present;
  vue_scaling (d, r, present);
  return r;
}

// The pixel density of the display this window is on gives the factor it
// is drawn at ('retina' pixels of the layout per point of TeXmacs), the
// scale it is presented at and the pixels of the layout per point of the
// display, which relate the pointer to the layout (see vue_scaling).
void
vue_sdl_base_window_rep::update_density () {
  follow_display ();
  float d= SDL_GetWindowPixelDensity (sdl_win);
  if (d <= 0.0f) d= 1.0f;
  // TEXMACS_VUE_DENSITY overrides it: to draw at 1x on a HiDPI display,
  // and to exercise the other path while testing
  static string forced= get_env ("TEXMACS_VUE_DENSITY");
  if (N(forced) > 0 && is_double (forced)) d= (float) as_double (forced);
  int r; float p;
  vue_scaling (d, r, p);
  d /= p;
  if (d == density && r == retina && p == present) return;
  density= d;
  retina= r;
  present= p;
  if (DEBUG_VUE)
    SDL_Log ("Window %d: %.2f pixels per point, drawing at %dx, presented at %.2f",
             id, d, r, p);
}

// The factor of the points of the display the window is on (see
// points_factor): that of the primary display while it is hidden (on
// Wayland the display of a window is known once it is shown)
double
vue_sdl_base_window_rep::display_factor () {
  if (sdl_win == NULL || (SDL_GetWindowFlags (sdl_win) & SDL_WINDOW_HIDDEN))
    return display_points;
  static string forced= get_env ("TEXMACS_VUE_DENSITY"); // see update_density
  if (N(forced) > 0 && is_double (forced)) return points_factor ((float) as_double (forced));
  return points_factor (SDL_GetWindowPixelDensity (sdl_win));
}

// The window takes the factor of the display it is on (see points): once
// shown, and when it goes to a display of another density. Its size and
// its size limits, in points of TeXmacs, stay the same: in points of the
// display they follow the factor (a dialog laid out while hidden, with the
// factor of the primary display, shown on a display of another fractional
// scaling, keeps the room its contents need)
void
vue_sdl_base_window_rep::follow_display () {
  if (sdl_win == NULL) return; // (see orphan)
  SDL_WindowFlags flags= SDL_GetWindowFlags (sdl_win);
  if (points > 0.0 && (flags & SDL_WINDOW_HIDDEN)) return;
  double was= points;
  points= display_factor ();
  if (was <= 0.0 || fabs (points - was) < 1.0e-6) return;
  if (DEBUG_VUE)
    SDL_Log ("Window %d: %.3f points of the display per point (was %.3f)",
             id, points, was);
  SDL_SetWindowMinimumSize (sdl_win, max (sdl_points (Min_w, points), 0),
                            max (sdl_points (Min_h, points), 0));
  SDL_SetWindowMaximumSize (sdl_win, max (sdl_points (Max_w, points), 0),
                            max (sdl_points (Max_h, points), 0));
  if (flags & (SDL_WINDOW_FULLSCREEN | SDL_WINDOW_MAXIMIZED)) return;
  int w= 0, h= 0;
  SDL_GetWindowSize (sdl_win, &w, &h);
  double r= points / was;
  SDL_SetWindowSize (sdl_win, max (1, (int) (w * r + 0.5)), max (1, (int) (h * r + 0.5)));
}

vue_sdl_base_window_rep::~vue_sdl_base_window_rep () {
  if (DEBUG_VUE) debug_widgets << "destroy vue_sdl_base_window_rep " << id << LF;
  vue_simple_widget_rep::forget_window (this);
  // forget the weak references of the scripting aid
  if (last_created_window == this) last_created_window= NULL;
  if (script_win == this) script_win= NULL;
  if (snapshot_win == this) snapshot_win= NULL;
  id_to_window->reset (id);
  id= 0;
  set_identifier (abstract (content), 0); // FIXME: is this ok?
  nr_windows--;
  SDL_free (clay_arena.memory);
  // NULL: the SDL window went to another one (see forget_host)
  if (sdl_win == NULL) return;
  Window_to_window->reset (sdl_win);
  if (last_document_sdl == sdl_win) last_document_sdl= NULL;
  // the dialogs of this window outlive it (see making_dialog): SDL would
  // destroy them with it, under the widgets which own them
  // (and its balloons, which cannot change their parent, lose their SDL
  // window: TeXmacs closes them later, see orphan)
  int n= 0;
  SDL_Window** all= SDL_GetWindows (&n);
  if (all != NULL) {
    for (int i= 0; i < n; i++)
      if (SDL_GetWindowParent (all[i]) == sdl_win) {
        if ((SDL_GetWindowFlags (all[i]) & SDL_WINDOW_TOOLTIP) &&
            Window_to_window->contains (all[i]))
          ((vue_sdl_base_window_rep*) Window_to_window[all[i]])->orphan ();
        else SDL_SetWindowParent (all[i], NULL);
      }
    SDL_free (all);
  }
  SDL_StopTextInput (sdl_win);
  vue_gpu_detach (sdl_win);
  // (on Wayland, a moment after it left the screen, see retire_sdl_window)
  retire_sdl_window (sdl_win, true);
}

// The parent of this balloon is destroyed, and SDL would destroy the SDL
// window of the balloon with it, under the widgets which own it: it goes
// first, and the balloon is left without a window (sdl_win NULL, as one
// whose window was adopted, see forget_host) until TeXmacs deletes it.
void
vue_sdl_base_window_rep::orphan () {
  if (sdl_win == NULL) return;
  Window_to_window->reset (sdl_win);
  vue_gpu_detach (sdl_win);
  retire_forget (sdl_win);
  SDL_DestroyWindow (sdl_win);
  sdl_win= NULL;
  tooltip_parent= NULL;
  shown= visible_requested= ready_to_show= false;
}

void
vue_sdl_base_window_rep::destroy_event () {
  // the host which outlived its own window closes the windows it holds
  if (close_hosted_windows (this)) return;
  notify_window_destroy (orig_name);
  vue_window_close_request (content);
}


void
vue_sdl_base_window_rep::get_position (SI& x, SI& y) {
  int xx= 0, yy= 0;
  SDL_GetWindowPosition (sdl_win, &xx, &yy);
  if (tooltip_parent != NULL) {
    // (relative to its parent)
    int px= 0, py= 0;
    SDL_GetWindowPosition (tooltip_parent, &px, &py);
    xx += px; yy += py;
  }
  x= tm_length (xx);
  y= tm_length (-yy);
}

void
vue_sdl_base_window_rep::get_size (SI& ww, SI& hh) {
  int win_w= 0, win_h= 0;
  SDL_GetWindowSize (sdl_win, &win_w, &win_h);
  ww= tm_length (win_w, size_points ());
  hh= tm_length (win_h, size_points ());
}

void
vue_sdl_base_window_rep::get_size_limits (SI& min_w, SI& min_h, SI& max_w, SI& max_h) {
  min_w= Min_w; min_h= Min_h; max_w= Max_w; max_h= Max_h;
}

// The window is kept on the display it is put on, the one which holds most
// of it (or the nearest), in the part of that display which is not taken
// by the menu bar and the dock. The displays are in one plane of points,
// where the ones on the left of or above the primary display have negative
// coordinates: those are allowed.
void
vue_sdl_base_window_rep::set_position (SI x, SI y) {
  if (sdl_win == NULL) return; // (see orphan)
  int win_w, win_h;
  SDL_GetWindowSize (sdl_win, &win_w, &win_h);

  int win_x= sdl_points (x);
  int win_y= sdl_points (-y);
  SDL_Rect wr= { win_x, win_y, max (win_w, 1), max (win_h, 1) };
  SDL_DisplayID d= SDL_GetDisplayForRect (&wr);
  if (d == 0) d= SDL_GetPrimaryDisplay ();
  SDL_Rect r;
  if (d != 0 && (SDL_GetDisplayUsableBounds (d, &r) ||
                 SDL_GetDisplayBounds (d, &r))) {
    if (win_x + win_w > r.x + r.w) win_x= r.x + r.w - win_w;
    if (win_x < r.x) win_x= r.x;
    if (win_y + win_h > r.y + r.h) win_y= r.y + r.h - win_h;
    if (win_y < r.y) win_y= r.y;
  }
  if (DEBUG_VUE_EVENTS) SDL_Log ("Window %d set_position %d %d", id, win_x, win_y);
  if (tooltip_parent != NULL) {
    // a balloon is placed relative to its parent (see making_tooltip)
    int px= 0, py= 0;
    SDL_GetWindowPosition (tooltip_parent, &px, &py);
    win_x -= px; win_y -= py;
  }
  SDL_SetWindowPosition (sdl_win, win_x, win_y);
}

void
vue_sdl_base_window_rep::set_size (SI w, SI h) {
  if (sdl_win == NULL) return; // (see orphan)
  w= sdl_points (w, size_points ()); h= sdl_points (h, size_points ());
  SDL_SetWindowSize (sdl_win, w, h);
  // the change is asynchronous on X11 and Wayland: a dialog sized to its
  // contents was then laid out, shown and drawn at its former size, in a
  // window which got its new size later (the black window with the dialog
  // squeezed at its bottom of #376, legible once resized by hand); so wait
  // for the size, as in set_full_screen (immediate on macOS)
  SDL_SyncWindow (sdl_win);
}

void
vue_sdl_base_window_rep::set_size_limits (SI min_w, SI min_h, SI max_w, SI max_h) {
  if (min_w == Min_w && min_h == Min_h && max_w == Max_w && max_h == Max_h)
    return;
  Min_w= min_w; Min_h= min_h; Max_w= max_w; Max_h= max_h;
  // a limit of 0 means no limit for SDL
  double f= size_points ();
  SDL_SetWindowMinimumSize (sdl_win, max (sdl_points (min_w, f), 0), max (sdl_points (min_h, f), 0));
  SDL_SetWindowMaximumSize (sdl_win, max (sdl_points (max_w, f), 0), max (sdl_points (max_h, f), 0));
}

// The title of a window is the name TeXmacs gives it plus, for a document
// with unsaved changes, a marker (the Qt port draws the same through
// setWindowModified and the [*] of its title). The two halves are kept
// apart, so that a change to one does not undo the other: setting the name
// dropped the marker until the document was saved and changed again, and
// setting the marker on a window whose name had never arrived turned the
// whole title into " *".
//
// On macOS the marker is the dot of AppKit in the close button instead,
// and the file of the document (SLOT_FILE) is the represented URL of the
// NSWindow, which gives the title its proxy icon and its path menu
// (Cmd-click), as setWindowFilePath does in the Qt port (vue_mac.mm)
void
vue_sdl_base_window_rep::update_title () {
  show_title (the_name, modified, the_file);
}

#ifdef OS_MACOS
void*
vue_sdl_base_window_rep::cocoa_window () {
  return SDL_GetPointerProperty (SDL_GetWindowProperties (sdl_win),
                                 SDL_PROP_WINDOW_COCOA_WINDOW_POINTER, NULL);
}

// the file which the title bar of macOS shows for the file of a document:
// local files which exist only (not untitled documents, tmfs:// views,
// help pages on the web or remote files), as the Cocoa port does
// (and not the untitled documents, which autosave writes to the scratch
// folder); pending: a local file which may exist later
static string
represented_path (string file, bool& pending) {
  pending= false;
  if (file == "") return "";
  // (the name of a buffer: a:b.tm or a*b.tm is not a list or a pattern)
  url u= starts (file, "/")? url_system_literal (file): url_system (file);
  if (!is_rooted (u, "default") || is_scratch (u)) return "";
  if (!is_regular (u)) { pending= true; return ""; }
  return as_string (u);
}
#endif

void
vue_sdl_base_window_rep::show_title (string name, bool edited, string file) {
#ifdef OS_MACOS
  string title= name;
#else
  string title= edited ? name * " *" : name;
  (void) file;
#endif
  if (DEBUG_VUE_WIDGETS) debug_widgets << "window title: " << title << LF;
  if (mod_name != title) {
    mod_name= title;
    // SDL takes UTF-8, the names of TeXmacs are in its own encoding
    c_string s (cork_to_utf8 (title));
    SDL_SetWindowTitle (sdl_win, s);
  }
#ifdef OS_MACOS
  string path= represented_path (file, file_pending);
  if (path == shown_path && (edited ? 1 : 0) == shown_edited) return;
  shown_path= path;
  shown_edited= edited ? 1 : 0;
  void* ns= cocoa_window ();
  c_string p (path);
  vue_mac_set_document (ns, N(path) == 0 ? NULL : (const char*) p, edited);
  if (DEBUG_VUE_WIDGETS)
    debug_widgets << "window document: " << vue_mac_document_state (ns) << LF;
#endif
}

void
vue_sdl_base_window_rep::set_name (string name) {
  if (the_name != name) { the_name= name; update_title (); }
}

string
vue_sdl_base_window_rep::get_name () {
  return the_name;
}

void
vue_sdl_base_window_rep::set_modified (bool flag) {
  if (modified != flag) { modified= flag; update_title (); }
}

void
vue_sdl_base_window_rep::set_file (string file) {
  if (the_file != file) { the_file= file; update_title (); }
}

void
vue_sdl_base_window_rep::set_document (string name, bool flag, string file) {
  if (the_name == name && modified == flag && the_file == file) return;
  the_name= name; modified= flag; the_file= file;
  update_title ();
}

// SLOT_MODIFIED false comes after each change of the document too: only a
// file not found before is looked for (see file_pending)
void
vue_sdl_base_window_rep::saved () {
#ifdef OS_MACOS
  if (file_pending) update_title ();
#endif
}

void
vue_sdl_base_window_rep::set_full_screen (bool flag) {
  // presentation and full screen modes (SLOT_FULL_SCREEN)
  if (!SDL_SetWindowFullscreen (sdl_win, flag))
    SDL_Log ("SDL_SetWindowFullscreen failed: %s", SDL_GetError ());
  // the change is asynchronous (an animation on macOS); presentation mode
  // fits the slide to the window just after it, so wait for the new size
  else SDL_SyncWindow (sdl_win);
}

// A window on top (a tool, SLOT_ON_TOP) stays above the windows of TeXmacs,
// not above those of the other applications, as the Qt::Tool of the Qt port
// and the NS port. SDL's "always on top" alone floats above everything, so:
// on macOS the window hides with the application, as a panel of Cocoa does
// (setHidesOnDeactivate, on the NSWindow of SDL; SDL gives it the floating
// level); elsewhere it leaves that level while no window of TeXmacs has the
// keyboard, see follow_app_focus. A parent window (SDL_SetWindowParent)
// would do on some systems, but moves the tool with its parent on macOS and
// destroys it with it, which the windows of TeXmacs do not expect.
void
vue_sdl_base_window_rep::set_on_top (bool flag) {
  on_top= flag;
  level_raised= flag;
  SDL_SetWindowAlwaysOnTop (sdl_win, flag);
#ifdef OS_MACOS
  void* ns= SDL_GetPointerProperty (SDL_GetWindowProperties (sdl_win),
                                    SDL_PROP_WINDOW_COCOA_WINDOW_POINTER, NULL);
  if (ns != NULL)
    ((void (*) (objc_object*, SEL, BOOL)) objc_msgSend)
      ((objc_object*) ns, sel_registerName ("setHidesOnDeactivate:"), flag ? YES : NO);
#endif
}

void
vue_sdl_base_window_rep::follow_app_focus () {
  if (!on_top) return;
  bool active= (SDL_GetKeyboardFocus () != NULL);
  if (active == level_raised) return;
  level_raised= active;
  SDL_SetWindowAlwaysOnTop (sdl_win, active);
}

// The geometry of a window which the user changed is kept in the
// preferences, as the Qt port does (moveEvent and resizeEvent of
// QTMWindow), where texmacs_window_widget finds it for the next window of
// that name ("abscissa TeXmacs" and friends). The windows are compared to
// what they were at the previous frame: SDL reports the moves while the
// loop may be held (a move is modal on macOS), and one write per frame
// instead of one per event. The host of single-window mode takes the
// virtual windows along.
void
vue_sdl_base_window_rep::track_geometry () {
  int x, y, w, h;
  SDL_GetWindowPosition (sdl_win, &x, &y);
  SDL_GetWindowSize (sdl_win, &w, &h);
  bool moved= (x != saved_x || y != saved_y);
  bool resized= (w != saved_w || h != saved_h);
  bool first= (saved_w < 0);
  if (!moved && !resized) return;
  saved_x= x; saved_y= y; saved_w= w; saved_h= h;
  host_changed ();
  // the first geometry is the one TeXmacs gave; popups are not remembered
  // (nor by the other ports), nor is the host which outlived its window
  if (first || popup || N(orig_name) == 0) return;
  if (moved) notify_window_move (orig_name, tm_length (x), tm_length (-y));
  if (resized) notify_window_resize (orig_name, tm_length (w, size_points ()),
                                     tm_length (h, size_points ()));
}

// The next window is shown without taking the keyboard focus (the window of
// the error messages, which opens by itself on a warning, while one types
// in a document): SDL then only orders it in front, on the systems which
// make the difference (SDL_HINT_WINDOW_ACTIVATE_WHEN_SHOWN)
static bool next_window_without_focus= false;

void
gui_set_next_window_without_focus () {
  next_window_without_focus= true;
}

static void
show_window (SDL_Window* sdl_win, bool activate) {
  // (hidden a moment ago: shown once SDL has hidden it, see retire_defer_show)
  if (retire_defer_show (sdl_win, activate)) return;
  sdl_show_window (sdl_win, activate);
  retire_note_shown (sdl_win);
}

void
vue_sdl_base_window_rep::set_visibility (bool flag) {
  if (sdl_win == NULL) return; // (see orphan)
  visible_requested= flag;
  if (!flag) {
    if (shown) retire_sdl_window (sdl_win, false);
    shown= false;
  }
  else if (ready_to_show && !shown) {
    show_window (sdl_win, activate);
    shown= true;
  }
  // the window of an editor already shown comes to the front with the
  // focus (switch_to_window maps the window of a buffer to switch to it:
  // the Go menu, switch-to-buffer*)
  else if (shown && document) SDL_RaiseWindow (sdl_win);
  // otherwise the window is shown by process_layout once it fits its contents
}
 
// The layout of a window (SDL or virtual) at the size it has in device
// pixels, with the passes its contents ask for
static void clay_wheel_flush (vue_window_rep* win);

static array<vue_window_rep*> windows_in_layout;
static array<vue_window_rep*> windows_to_delete;

bool
vue_window_in_layout (vue_window_rep* w) {
  for (int i= 0; i < N(windows_in_layout); i++)
    if (windows_in_layout[i] == w) return true;
  return false;
}

void
vue_delete_window_later (vue_window_rep* w) {
  w->set_visibility (false);
  windows_to_delete << w;
}

static void
delete_windows_later () {
  if (N(windows_in_layout) > 0) return;
  array<vue_window_rep*> l= windows_to_delete;
  windows_to_delete= array<vue_window_rep*> ();
  for (int i= 0; i < N(l); i++) tm_delete (l[i]);
}

struct window_in_layout {
  window_in_layout (vue_window_rep* w) { windows_in_layout << w; }
  ~window_in_layout () {
    windows_in_layout= range (windows_in_layout, 0, N(windows_in_layout)-1); }
};

static void
layout_window_passes (vue_window_rep* w) {
  window_in_layout in_layout (w);
  bool relayout= false;
  int passes= 0;
  do {
    with_window frame (w);
    layout_again= false;
    // the first pass at a new drawing factor (another display, a change of
    // the interface scaling) does not use the sizes measured at the old one
    bool fresh= (w->laid_out_retina != w->retina);
    layout_forget_sizes= fresh;
    w->laid_out_retina= w->retina;
    // init the current GUI context
    int win_w, win_h;
    w->layout_size (win_w, win_h);
    Clay_SetLayoutDimensions ((Clay_Dimensions) { (float) win_w, (float) win_h });
    w->layout_w= win_w; w->layout_h= win_h;
    gui_init_context ();

    // layout the top widget
    Clay_SetDebugModeEnabled (w->clay_debug);
    Clay__debugViewWidth= 600; // redefine to have more space
    Clay_BeginLayout ();
    w->content->do_layout ();
    // the frame time drives the transitions declared by the elements
    // (.transition, see the notes on animation in vue-graphics-stack.md)
    time_t now= texmacs_time ();
    float dt= (w->last_layout_time == 0) ? 0.0f : (float) (now - w->last_layout_time) / 1000.0f;
    w->last_layout_time= now;
    w->render_commands= Clay_EndLayout (min (dt, 0.1f));
    w->transitions_active= vue_clay_transitions_active (); // clay.c
    gui_finalize_context ();

    // post layout tweaking
    relayout= w->content->post_layout () || layout_again || fresh;
    layout_forget_sizes= false;
  } while (relayout && ++passes < 5);
  {
    with_window frame (w);
    clay_wheel_flush (w);
  }
}

void
vue_sdl_base_window_rep::layout_size (int& w, int& h) {
  SDL_GetWindowSizeInPixels (sdl_win, &w, &h);
  if (present != 1.0f) {
    // presented scaled (see vue_scaling): the layout has its own pixels
    w= max (1, (int) (w / present + 0.5f));
    h= max (1, (int) (h / present + 0.5f));
  }
}

void
vue_sdl_base_window_rep::process_layout () {
  layout_window_passes (this);

  // show the window once it fits its contents (or after a few passes, in
  // case the contents never settle)
  layout_passes++;
  if (visible_requested && !shown && (ready_to_show || layout_passes > 10)) {
    show_window (sdl_win, activate);
    shown= true;
  }
}

void snapshot_pixmap (fz_context* ctx, fz_pixmap *pix);

static void
save_pixmap_as_png (fz_context *ctx, fz_pixmap *pix, string path) {
  c_string cpath (path);
  fz_output *out= NULL;
  fz_pixmap *rgb_pix= NULL;
  fz_var (out);
  fz_var (rgb_pix);
  fz_try (ctx) {
    rgb_pix= fz_convert_pixmap (ctx, pix, fz_device_rgb (ctx),
                                NULL, NULL, fz_default_color_params, 1);
    out= fz_new_output_with_path (ctx, cpath, 0);
    fz_write_pixmap_as_png (ctx, out, rgb_pix);
  }
  fz_always (ctx) {
    fz_drop_pixmap (ctx, rgb_pix);
    fz_close_output (ctx, out);
    fz_drop_output (ctx, out);
  }
  fz_catch (ctx) {
    cout << "Fitz error in save_pixmap_as_png: " << fz_caught_message (ctx) << LF;
  }
}

#ifdef VUE_SDL_RENDERER
//******************************************************************************
// Rendering through SDL's own renderer and the example Clay renderer
// (clay_renderer_SDL3.c), as an alternative to the MuPDF path below.
// Unused: plain_window creates a vue_sdl_mupdf_window_rep. Kept as the
// starting point of a GPU path; the font is a hardcoded personal one.

class vue_sdl_window_rep : public vue_sdl_base_window_rep {
public:
  SDL_Renderer *sdl_ren;
  TTF_TextEngine *text_engine;

  vue_sdl_window_rep (vue_widget w, string name, bool popup= false);
  ~vue_sdl_window_rep ();
  
  void process_redraw ();
  void draw_picture (void *data, picture pic);
  void get_viewport_size (void *data, int& w, int& h);
};


typedef struct {
    SDL_Renderer *renderer;
    TTF_TextEngine *textEngine;
    TTF_Font **fonts;
} Clay_SDL3RendererData;

struct vue_render_data {
  SDL_Renderer *sdl_ren;
  SDL_FRect *rect;
};

extern "C"  {
void SDL_Clay_RenderClayCommands (Clay_SDL3RendererData *rendererData, Clay_RenderCommandArray *rcommands);
void
vue_render (SDL_Renderer *sdl_ren, void *data, SDL_FRect *rect) {
  vue_widget w ((vue_widget_rep*)data);
  vue_render_data args= { sdl_ren, rect };
  w->render (&args);
}
}


void
sdl_draw_picture (SDL_Renderer *sdl_ren, picture pic, SDL_FRect *dest) {
  // propagate immediately the changes to the screen
  fz_pixmap *pix=  ((mupdf_picture_rep*)pic->get_handle())->pix;
  fz_context *ctx= mupdf_context ();

  snapshot_pixmap (ctx, pix);
  unsigned char *pixels= fz_pixmap_samples (ctx, pix);
  int w= fz_pixmap_width (ctx, pix);
  int h= fz_pixmap_height (ctx, pix);
  SDL_Surface *surf= SDL_CreateSurfaceFrom (w, h, SDL_PIXELFORMAT_RGBA32, pixels, 4*w);
  // FIXME: premultiplied?
  SDL_Texture *tex= SDL_CreateTextureFromSurface (sdl_ren, surf);
  SDL_SetTextureBlendMode (tex, SDL_BLENDMODE_BLEND);
  //SDL_SetRenderDrawColor (sdl_ren, 0, 255, 0,  SDL_ALPHA_OPAQUE);
  SDL_FRect src= { 0, 0, (float)w, (float)h };
  //SDL_RenderFillRect (sdl_ren, dest);
  SDL_RenderTexture (sdl_ren, tex, &src, dest);
  SDL_DestroyTexture (tex);
  SDL_DestroySurface (surf);
}

void
vue_sdl_window_rep::draw_picture (void *data, picture pic) {
  sdl_draw_picture (((vue_render_data*)data)->sdl_ren, pic,
                    ((vue_render_data*)data)->rect);
}

void
vue_sdl_window_rep::get_viewport_size (void *data, int& w, int& h) {
  w= (int) ((vue_render_data*)data)->rect->w;
  h= (int) ((vue_render_data*)data)->rect->h;
}

vue_sdl_window_rep::vue_sdl_window_rep (vue_widget w, string name, bool popup)
  : vue_sdl_base_window_rep (w, name, popup), sdl_ren (NULL), text_engine (NULL)
{
  if (!sdl_ren) {
    sdl_ren= SDL_CreateRenderer (sdl_win, NULL);
    if (!sdl_ren) {
      SDL_LogError (SDL_LOG_CATEGORY_ERROR, "Failed to create renderer: %s", SDL_GetError ());
    }
  }
  
  if (!text_engine) {
    text_engine= TTF_CreateRendererTextEngine (sdl_ren);
    if (!text_engine) {
      SDL_LogError (SDL_LOG_CATEGORY_ERROR, "Failed to create text engine from renderer: %s", SDL_GetError ());
    }

    if (!ttf_fonts) {
      ttf_fonts= (TTF_Font **)SDL_calloc (1, sizeof(TTF_Font *));
      if (!ttf_fonts) {
        SDL_LogError (SDL_LOG_CATEGORY_ERROR, "Failed to allocate memory for the font array: %s", SDL_GetError ());
        return;
      }
      
      TTF_Font *font= TTF_OpenFont( //"/Users/mgubi/t/clay/examples/SDL3-simple-demo/resources/Roboto-Regular.ttf"
            "/Users/mgubi/.TeXmacs/fonts/unpacked/LucidaGrande.0.ttf",
          24);
      if (!font) {
        SDL_LogError (SDL_LOG_CATEGORY_ERROR, "Failed to load font: %s", SDL_GetError ());
        return;
      }
      ttf_fonts[0]= font;
    }
    {
      with_window frame (this);
      Clay_SetMeasureTextFunction (SDL_MeasureText, ttf_fonts);
    }
  }
}

vue_sdl_window_rep::~vue_sdl_window_rep () {
  TTF_DestroyRendererTextEngine (text_engine);
  SDL_DestroyRenderer (sdl_ren);
}

void
vue_sdl_window_rep::process_redraw () {
  // render!
  SDL_SetRenderDrawColor (sdl_ren, 0, 0, 0, 255);
  SDL_RenderClear (sdl_ren);

  Clay_SDL3RendererData rd { sdl_ren, text_engine, ttf_fonts };
  SDL_Clay_RenderClayCommands (&rd, &render_commands);

  SDL_RenderPresent (sdl_ren);
}
#endif // VUE_SDL_RENDERER

//******************************************************************************
// rendering via MuPDF renderer

array<styled_string> styled_strings;

// single-window mode (see "Single-window mode" below)
static void composite_virtual_windows (vue_window host, renderer ren);
static int32_t host_overlay_start (Clay_RenderCommandArray& a);
static bool is_host (vue_window w);
static void forget_host (vue_window w);

class vue_sdl_mupdf_window_rep : public vue_sdl_base_window_rep {
public:
  renderer ren;
  picture backing_store;
  // what is drawn when the window is presented scaled (the interface
  // scaling, see vue_scaling): it has the pixels of the layout
  SDL_Surface* scaled;

  vue_sdl_mupdf_window_rep (vue_widget w, string name, bool popup= false,
                            SDL_Window* adopt= NULL);
  // (no renderer: a window which was never shown was never drawn)
  ~vue_sdl_mupdf_window_rep () {
    forget_host (this); if (ren != NULL) delete_renderer (ren);
    if (scaled != NULL) SDL_DestroySurface (scaled); }
  
  void process_redraw ();
  void process_layout ();
  
  void draw_picture (void *data, picture pic);
  void get_viewport_size (void *data, int& w, int& h);
};

void render_clay_commands (renderer ren, Clay_RenderCommandArray *rcommands);

Clay_Dimensions
ren_measure_text (Clay_StringSlice text, Clay_TextElementConfig *config, void *userData) {
  // the measured text is drawn by CLAY_TEXT elements (the debug view only:
  // the widgets draw their own text, see layout_text_box); every path must
  // return, a missing one was undefined behaviour
  (void) config; (void) userData;
  string s (text.chars, text.length);
  static font fn;
  if (is_nil (fn)) fn= get_default_styled_font (0);
  metric ex;
  fn->var_get_extents (s, ex);
  SI w= ((ex->x2 - ex->x1 + 2)/3);
  SI h= ((fn->y2 - fn->y1 + 2)/3);
  abs_round (w, h);
  return (Clay_Dimensions) { .width= (float) retina_factor*w / PIXEL,
                             .height= (float) retina_factor*h / PIXEL };
}

vue_sdl_mupdf_window_rep::vue_sdl_mupdf_window_rep (vue_widget w, string name, bool popup,
                                                    SDL_Window* adopt)
  : vue_sdl_base_window_rep (w, name, popup, adopt), ren (NULL), scaled (NULL)
{
  with_window frame (this);
  Clay_SetMeasureTextFunction (ren_measure_text, this);
};

void
vue_sdl_mupdf_window_rep::process_layout () {
  vue_sdl_base_window_rep::process_layout ();
}

void
sdl_draw_picture (SDL_Surface *dest_surf, picture pic, SDL_FRect *dest) {
  // propagate immediately the changes to the screen
  fz_pixmap *pix= ((mupdf_picture_rep*)pic->get_handle())->pix;
  fz_context *ctx= mupdf_context ();
  snapshot_pixmap (ctx, pix);
  unsigned char *pixels= fz_pixmap_samples (ctx, pix);
  int w= fz_pixmap_width (ctx, pix);
  int h= fz_pixmap_height (ctx, pix);
  if (dest_surf == NULL) return;
  SDL_Surface *surf= SDL_CreateSurfaceFrom (w, h, SDL_PIXELFORMAT_RGBA32, pixels, 4*w);
  if (surf == NULL) {
    SDL_Log ("SDL_CreateSurfaceFrom failed: %s", SDL_GetError ());
    return;
  }
  // FIXME: premultiplied?
  if (!SDL_BlitSurface (surf, 0, dest_surf, 0))
    SDL_Log ("SDL_BlitSurface failed: %s", SDL_GetError ());
  SDL_DestroySurface (surf);
}

picture
native_picture_from_SDL_Surface (SDL_Surface *surf) {
  fz_context *ctx= mupdf_context ();
  fz_pixmap *pix= NULL;
  // the window surface is wrapped, not copied; a 1x1 pixmap replaces it if
  // MuPDF refuses (nothing is then drawn in this frame)
  // SDL only promises the format which suits the window best: check that
  // it is four bytes per pixel and use its own pitch (the rows may be
  // padded, which sheared the image when 4*w was assumed)
  // and the order of its bytes: B, G, R, A for the formats of macOS
  // (ARGB8888), R, G, B, A for that of the browser (RGBA32, i.e. ABGR8888
  // on a little endian machine); taking one for the other exchanged the
  // red and the blue of everything
  fz_colorspace* cs= mupdf_screen_colorspace ();
  if (surf != NULL) {
    if (surf->format == SDL_PIXELFORMAT_ABGR8888 ||
        surf->format == SDL_PIXELFORMAT_XBGR8888) cs= fz_device_rgb (ctx);
    else if (surf->format == SDL_PIXELFORMAT_ARGB8888 ||
             surf->format == SDL_PIXELFORMAT_XRGB8888) cs= fz_device_bgr (ctx);
  }
  bool ok= (surf != NULL) && SDL_BYTESPERPIXEL (surf->format) == 4 &&
           mupdf_protected ("window surface", [&] () {
    pix= fz_new_pixmap_with_data (ctx, cs,
                                  surf->w, surf->h, NULL, 1, surf->pitch,
                                  (unsigned char*) surf->pixels);
  });
  if (surf != NULL && SDL_BYTESPERPIXEL (surf->format) != 4) {
    static bool reported= false;
    if (!reported) {
      reported= true;
      SDL_Log ("unsupported window surface format %s (%d bytes per pixel)",
               SDL_GetPixelFormatName (surf->format), SDL_BYTESPERPIXEL (surf->format));
    }
  }
  if (!ok) pix= mupdf_new_pixmap (1, 1);
  picture p= mupdf_picture (pix, 0, 0);
  fz_drop_pixmap (ctx, pix);
  return p;
}

// the two halves of the redraw, summed over the windows of one frame and
// read by the profiler in gui_start_loop
bool     vue_profile_on= false; // TEXMACS_VUE_PROFILE is set
uint64_t vue_clay_ns= 0, vue_upload_ns= 0;
uint64_t vue_fill_ns= 0;   // the full-window background fill
int      vue_commands= 0;  // render commands replayed
// time and count of the replay, by Clay command type (1 rectangle,
// 2 border, 3 text, 4 image, 5/6 scissor, 7/8 overlay, 9 custom)
uint64_t vue_cmd_ns[12];
int      vue_cmd_n[12];
// the custom commands, split: the texts, the editors' backing stores and
// the other widgets (icons, check boxes, colour cells...)
uint64_t vue_text_ns= 0, vue_editor_ns= 0, vue_other_ns= 0;
int      vue_text_n= 0,  vue_editor_n= 0,  vue_other_n= 0;


// The parts of a w x h window (device pixels, y down) which no render
// command paints with an opaque color: the background of the window is
// filled there only. Filling all of it at every frame, as before, cost two
// thirds of a frame of the browser build, where the editors and the bars
// paint nearly everything anyway. Counted as opaque: the rectangles of an
// opaque color without rounded corners, and the widgets which say so
// (renders_opaque: the editors), each within the clip it is drawn in and
// one pixel in from its edges (where the rounding of the renderer could
// leave a pixel unpainted; those pixels are filled, then painted over).
// A pixel which is filled or not ends the same: every pixel left out is
// painted opaque later in the frame, over whatever it held.
static rectangles
uncovered_area (Clay_RenderCommandArray* rc, int w, int h) {
  rectangle win (0, 0, w, h);
  rectangles covered;
  array<rectangle> clips;
  for (int32_t i= 0; i < rc->length; i++) {
    Clay_RenderCommand* cmd= Clay_RenderCommandArray_Get (rc, i);
    Clay_BoundingBox bb= cmd->boundingBox;
    rectangle box ((SI) ceil (bb.x) + 1, (SI) ceil (bb.y) + 1,
                   (SI) floor (bb.x + bb.width) - 1,
                   (SI) floor (bb.y + bb.height) - 1);
    rectangle clip= N(clips) == 0 ? win : clips[N(clips) - 1];
    bool opaque= false;
    switch (cmd->commandType) {
      case CLAY_RENDER_COMMAND_TYPE_SCISSOR_START: {
        rectangle c ((SI) floor (bb.x), (SI) floor (bb.y),
                     (SI) ceil (bb.x + bb.width), (SI) ceil (bb.y + bb.height));
        clips << rectangle (max (c->x1, clip->x1), max (c->y1, clip->y1),
                            min (c->x2, clip->x2), min (c->y2, clip->y2));
        break;
      }
      case CLAY_RENDER_COMMAND_TYPE_SCISSOR_END:
        if (N(clips) > 0) clips->resize (N(clips) - 1);
        break;
      case CLAY_RENDER_COMMAND_TYPE_RECTANGLE: {
        Clay_RectangleRenderData* d= &cmd->renderData.rectangle;
        opaque= d->backgroundColor.a >= 255 &&
                d->cornerRadius.topLeft <= 0 && d->cornerRadius.topRight <= 0 &&
                d->cornerRadius.bottomLeft <= 0 && d->cornerRadius.bottomRight <= 0;
        break;
      }
      case CLAY_RENDER_COMMAND_TYPE_CUSTOM:
        opaque= cmd->renderData.custom.customData == vue_render_widget &&
                cmd->userData != NULL &&
                ((vue_widget_rep*) cmd->userData)->renders_opaque
                  ((int) ceil (bb.width), (int) ceil (bb.height));
        break;
      default:
        break;
    }
    if (!opaque) continue;
    SI x1= max (box->x1, clip->x1), y1= max (box->y1, clip->y1);
    SI x2= min (box->x2, clip->x2), y2= min (box->y2, clip->y2);
    // small ones are not worth the fragments they cut the rest into
    if (x2 - x1 >= 32 && y2 - y1 >= 32)
      covered= rectangles (rectangle (x1, y1, x2, y2), covered);
  }
  return rectangles (win) - covered;
}

void
vue_sdl_mupdf_window_rep::process_redraw () {
  // a hidden or minimized window is neither drawn nor uploaded (the loop
  // redraws every window at every frame); it is drawn again when shown
  if (!shown || !sdl_window_shown (sdl_win) ||
      (SDL_GetWindowFlags (sdl_win) & SDL_WINDOW_MINIMIZED)) return;
  track_geometry ();
#ifndef OS_MACOS
  follow_app_focus ();
#endif
  with_window frame (this);
  int win_w, win_h;

  SDL_Surface *surf= SDL_GetWindowSurface(sdl_win);
  if (surf == NULL) {
    // e.g. a window being destroyed: nothing to draw on (reported a few
    // times only, it may go on for every frame)
    static int reported= 0;
    if (reported++ < 3)
      SDL_Log ("SDL_GetWindowSurface failed: %s", SDL_GetError ());
    return;
  }
  SDL_Surface* window_surf= surf;
  if (present != 1.0f) {
    int lw, lh;
    layout_size (lw, lh);
    if (scaled != NULL && (scaled->w != lw || scaled->h != lh ||
                           scaled->format != surf->format)) {
      SDL_DestroySurface (scaled);
      scaled= NULL;
    }
    if (scaled == NULL) scaled= SDL_CreateSurface (lw, lh, surf->format);
    if (scaled != NULL) surf= scaled;
  }
  backing_store= native_picture_from_SDL_Surface (surf);
  fz_pixmap *pix= ((mupdf_picture_rep*)backing_store->get_handle())->pix;
  fz_context *ctx= mupdf_context ();

  if (!ren) {
    ren= picture_renderer (backing_store, std_shrinkf * retina_factor);
  } else {
    static_cast<mupdf_renderer_rep*>(ren)->begin (pix);
  }
  // NOTE: no clipping of its own at the start of a frame (the renderer
  // keeps the one of the size of its first frame, and the elements which
  // clip are intersected with it, see SCISSOR_START); the device clips to
  // the surface
  ren->cx1= ren->ox - (1 << 28); ren->cx2= ren->ox + (1 << 28);
  ren->cy1= ren->oy - (1 << 28); ren->cy2= ren->oy + (1 << 28);
  
  win_w = surf->w;
  win_h = surf->h;
    
  time_t t1, t2;
  t2= texmacs_time ();
  uint64_t t_ns= vue_profile_on ? SDL_GetTicksNS () : 0;
  // areas not covered by any element: red in the debug mode (F1) to spot them
  ren->set_pencil (clay_debug ? rgb_color (255, 0, 0)
                              : theme_color (the_theme.background));
  if (clay_debug)
    ren->fill (0, -win_h * ren->pixel, win_w * ren->pixel, 0);
  else
    for (rectangles l= uncovered_area (&render_commands, win_w, win_h);
         !is_nil (l); l= l->next) {
      rectangle u= l->item;
      ren->fill (u->x1 * ren->pixel, -u->y2 * ren->pixel,
                 u->x2 * ren->pixel, -u->y1 * ren->pixel);
    }
  if (vue_profile_on) {
    vue_fill_ns += SDL_GetTicksNS () - t_ns;
    vue_commands += render_commands.length;
  }
  if (is_host (this)) {
    // the virtual windows go between the contents of the host and its
    // floating elements (menus, lists, balloons), see host_overlay_start
    int32_t k= host_overlay_start (render_commands);
    Clay_RenderCommandArray below= render_commands, above= render_commands;
    below.length= k;
    above.internalArray += k; above.length -= k; above.capacity -= k;
    gt_frame_start (this);
    render_clay_commands (ren, &below);
    composite_virtual_windows (this, ren);
    gt_render_win= this;
    render_clay_commands (ren, &above);
  }
  else {
    gt_frame_start (this);
    render_clay_commands (ren, &render_commands);
  }
  gt_render_win= NULL;

    static_cast<mupdf_renderer_rep*>(ren)->end ();

  if (vue_profile_on) vue_clay_ns += SDL_GetTicksNS () - t_ns;
  t1= t2; t2= texmacs_time ();
  if (DEBUG_VUE && t2 - t1 > 30)
    debug_widgets << "render_clay_commands took " << t2 - t1 << "ms" << LF;
  
  // development aid: when TEXMACS_VUE_SNAPSHOT is set to a directory, the
  // rendering of every window is saved there as window-<id>.png at each redraw
  static string snapshot_dir= get_env ("TEXMACS_VUE_SNAPSHOT");
  if (N(snapshot_dir) > 0) {
    save_pixmap_as_png (ctx, pix, snapshot_dir * "/window-" * as_string (id) * ".png");
    // a virtual window is saved with the host which draws it
    bool target= (snapshot_win == this) ||
                 (snapshot_win != NULL && snapshot_win->platform_window () == NULL && is_host (this));
    if (target && N(snapshot_name) > 0) {
      // named snapshot requested by a script
      save_pixmap_as_png (ctx, pix, snapshot_dir * "/" * snapshot_name * ".png");
      snapshot_name= "";
    }
  }

  //SDL_SetRenderDrawColor (sdl_ren, 0, 0, 0, 255);
  //SDL_RenderClear (sdl_ren);
  t_ns= vue_profile_on ? SDL_GetTicksNS () : 0;
  if (surf != window_surf)
    SDL_BlitSurfaceScaled (surf, NULL, window_surf, NULL, SDL_SCALEMODE_LINEAR);
  if (!SDL_UpdateWindowSurface (sdl_win)) {
    static int reported= 0;
    if (reported++ < 3) SDL_Log ("SDL_UpdateWindowSurface failed: %s", SDL_GetError ());
  }
  if (vue_profile_on) vue_upload_ns += SDL_GetTicksNS () - t_ns;
  t1= t2; t2= texmacs_time ();
  if (DEBUG_VUE && t2 - t1 > 30)
    debug_widgets << "SDL_UpdateWindowSurface took " << t2 - t1 << "ms" << LF;
}


// see vue_gui.hpp for vue_render_ren_data

void
vue_render_widget_fn (renderer ren, void *w, rectangle r) {
  // the widget is alive as long as this command may be drawn: the layout
  // which produced the command holds a reference (see render_ref)
  vue_render_ren_data data { .ren= ren, .r= r };
  if (!vue_profile_on) { ((vue_widget_rep*)w)->render (&data); return; }
  uint64_t t= SDL_GetTicksNS ();
  bool editor= (((vue_widget_rep*)w)->type == "simple_widget");
  ((vue_widget_rep*)w)->render (&data);
  t= SDL_GetTicksNS () - t;
  if (editor) { vue_editor_ns += t; vue_editor_n++; }
  else { vue_other_ns += t; vue_other_n++; }
}
void *vue_render_widget= (void*)&vue_render_widget_fn;

void
vue_sdl_mupdf_window_rep::draw_picture (void *data, picture pic) {
  vue_render_ren_data* d= (vue_render_ren_data*)data;
  d->ren->draw_picture (pic, d->r->x1, d->r->y1);
}

void
vue_sdl_mupdf_window_rep::get_viewport_size (void *data, int& w, int& h) {
  vue_render_ren_data* d= (vue_render_ren_data*)data;
  w= (d->r->x2 - d->r->x1) / d->ren->pixel;
  h= (d->r->y2 - d->r->y1) / d->ren->pixel;
}

/******************************************************************************
* Windows drawn by the GPU (vue_gpu.cpp): the same commands, replayed on a
* renderer of the default framebuffer, every frame (the editors keep their
* backing stores as textures, which this draws as quads)
******************************************************************************/

class vue_sdl_gpu_window_rep : public vue_sdl_base_window_rep {
public:
  renderer ren;
  unsigned long long presented; // the hash of the frame last presented
  int present_w, present_h;     // the size in pixels of the window then

  vue_sdl_gpu_window_rep (vue_widget w, string name, bool popup= false,
                          SDL_Window* adopt= NULL)
    : vue_sdl_base_window_rep (w, name, popup, adopt), ren (NULL), presented (0),
      present_w (0), present_h (0) {
    with_window frame (this);
    Clay_SetMeasureTextFunction (ren_measure_text, this);
  }
  ~vue_sdl_gpu_window_rep () {
    forget_host (this); if (ren != NULL) delete_renderer (ren); }

  void process_redraw ();
  void process_layout () { vue_sdl_base_window_rep::process_layout (); }
  // The next frame is presented, whatever it draws. On Wayland, where the
  // compositor draws no decorations (GNOME), libdecor draws them in
  // subsurfaces of the window, whose changes take effect only with the next
  // commit of the window, a frame presented: SDL asks for one by
  // SDL_EVENT_WINDOW_EXPOSED, and libdecor draws them again when the window
  // gains or loses the focus. A frame which drew what the last one drew was
  // not presented, so they could stay as they were first drawn: the shadow
  // of the borders, a subsurface above the window, without its input region
  // yet (all of it) nor the height of the title bar. It took the pointer
  // over the window: the buttons of the question dialog could not be
  // clicked, the pointer was a resize cursor over them, and the title bar
  // kept the colour of a window without the focus, until a resize (#376).
  // The MuPDF windows present every frame they draw.
  void exposed () { presented= 0; }
  void draw_picture (void *data, picture pic) {
    vue_render_ren_data* d= (vue_render_ren_data*) data;
    d->ren->draw_picture (pic, d->r->x1, d->r->y1); }
  void get_viewport_size (void *data, int& w, int& h) {
    vue_render_ren_data* d= (vue_render_ren_data*) data;
    w= (d->r->x2 - d->r->x1) / d->ren->pixel;
    h= (d->r->y2 - d->r->y1) / d->ren->pixel; }
};

// a window drawn by the GPU was not drawn, its screen still holding the
// frames presented before (vue_gpu_ready): the loop comes back soon
static bool vue_gpu_deferred= false;

void
vue_sdl_gpu_window_rep::process_redraw () {
  if (!shown || !sdl_window_shown (sdl_win) ||
      (SDL_GetWindowFlags (sdl_win) & SDL_WINDOW_MINIMIZED)) {
    presented= 0; // shown again: presented again, whatever it draws
    return;
  }
  track_geometry ();
#ifndef OS_MACOS
  follow_app_focus ();
#endif
  with_window frame (this);
  // (not while the screen still holds the frames presented before: the
  // loop draws the window again at its next turn, with what came meanwhile)
  if (!vue_gpu_ready (sdl_win)) { vue_gpu_deferred= true; return; }
  int win_w= 0, win_h= 0, dev_w= 0, dev_h= 0;
  SDL_GetWindowSizeInPixels (sdl_win, &dev_w, &dev_h);
  if (dev_w <= 0 || dev_h <= 0) return;
  // the pixels of the layout, which the GPU scales to those of the window
  // when the interface scaling asks for it (see vue_scaling)
  layout_size (win_w, win_h);
  if (ren == NULL) ren= gpu_screen_renderer (std_shrinkf * retina_factor);
  gpu_begin_screen (ren, win_w, win_h, dev_w, dev_h);
  // as the MuPDF window: no clip of its own, the elements clip
  // (far, but not 1 << 28 as there: this clip is the scissor of what is
  // drawn outside of any element, as the titles of the virtual windows,
  // and a change of zoom multiplies it by the zoom factor, 5 times the
  // drawing factor, before dividing it: at 2x that overflowed, and the
  // text of the titles, drawn at another zoom, was clipped away)
  ren->cx1= ren->ox - (1 << 24); ren->cx2= ren->ox + (1 << 24);
  ren->cy1= ren->oy - (1 << 24); ren->cy2= ren->oy + (1 << 24);
  uint64_t t_ns= vue_profile_on ? SDL_GetTicksNS () : 0;
  // the background of the theme (red in the F1 debug mode): a clear of the
  // GPU, at no cost worth avoiding
  ren->set_pencil (clay_debug ? rgb_color (255, 0, 0)
                              : theme_color (the_theme.background));
  ren->fill (0, -win_h * ren->pixel, win_w * ren->pixel, 0);
  if (vue_profile_on) {
    vue_fill_ns += SDL_GetTicksNS () - t_ns;
    vue_commands += render_commands.length;
  }
  if (is_host (this)) {
    // the virtual windows go between the contents of the host and its
    // floating elements, as in the MuPDF window (host_overlay_start)
    int32_t k= host_overlay_start (render_commands);
    Clay_RenderCommandArray below= render_commands, above= render_commands;
    below.length= k;
    above.internalArray += k; above.length -= k; above.capacity -= k;
    gt_frame_start (this);
    render_clay_commands (ren, &below);
    composite_virtual_windows (this, ren);
    gt_render_win= this;
    render_clay_commands (ren, &above);
  }
  else {
    gt_frame_start (this);
    render_clay_commands (ren, &render_commands);
  }
  gt_render_win= NULL;
  if (vue_profile_on) gpu_finish (); // with the time the GPU took
  else gpu_flush ();
  if (vue_profile_on) vue_clay_ns += SDL_GetTicksNS () - t_ns;
  // a frame which draws what the last presented one drew is not presented:
  // on macOS SDL_GL_SwapWindow waits for the display (even with no swap
  // interval), and the loop draws every window at every iteration. What
  // is drawn has been drawn into the back buffer, which every frame draws
  // in full, so nothing stale can show
  unsigned long long h= gpu_frame_hash ();
  bool same= (h == presented);
  static string snapshot_dir= get_env ("TEXMACS_VUE_SNAPSHOT");
  if (N(snapshot_dir) > 0) {
    picture shot= gpu_read_screen (dev_w, dev_h);
    if (!is_nil (shot)) {
      fz_pixmap* pix= ((mupdf_picture_rep*) shot->get_handle ())->pix;
      save_pixmap_as_png (mupdf_context (), pix,
                          snapshot_dir * "/window-" * as_string (id) * ".png");
      bool target= (snapshot_win == this) ||
                   (snapshot_win != NULL && snapshot_win->platform_window () == NULL &&
                    is_host (this));
      if (target && N(snapshot_name) > 0) {
        save_pixmap_as_png (mupdf_context (), pix,
                            snapshot_dir * "/" * snapshot_name * ".png");
        snapshot_name= "";
      }
    }
  }
  if (same) { vue_gpu_skip (sdl_win); return; }
  presented= h;
  t_ns= vue_profile_on ? SDL_GetTicksNS () : 0;
  // (a frame which could not be shown is drawn again at the next turn)
  if (!vue_gpu_present (sdl_win)) presented= 0;
  if (vue_profile_on) vue_upload_ns += SDL_GetTicksNS () - t_ns;
  // On Wayland, with software OpenGL (llvmpipe), the first frame of a window
  // was seen in a buffer of the size it was created at (200x200, the context
  // is made current then), spread over its real size: black, the contents
  // flattened at the bottom, as in the picture of #376. It may stay so where
  // nothing replaces that buffer, since a frame which draws what the last one
  // drew is not presented. So a frame presented for another size than the
  // previous one is drawn and presented once more. Whether a GPU driver
  // behaves so was not seen: #376 may have more to it.
  if (dev_w != present_w || dev_h != present_h) {
    present_w= dev_w; present_h= dev_h;
    const char* driver= SDL_GetCurrentVideoDriver ();
    if (driver != NULL && strcmp (driver, "wayland") == 0) {
      presented= 0;
      vue_gpu_deferred= true;
    }
  }
}

void
render_clay_commands (renderer ren, Clay_RenderCommandArray *rcommands)
{
  // Clay culls the commands of elements outside the window (e.g. the widgets
  // laid out off-screen to be measured) but not always both ends of a clip:
  // keep track of the clip depth and ignore what is off-screen ourselves
  int clip_depth= 0;
  for (int32_t i = 0; i < rcommands->length; i++) {
    Clay_RenderCommand *rcmd = Clay_RenderCommandArray_Get (rcommands, i);
    const Clay_BoundingBox bounding_box = rcmd->boundingBox;
    static bool dump= N(get_env ("TEXMACS_VUE_DUMP")) > 0;
    if (dump) {
      cout << "DUMP " << (int) rcmd->commandType << " id " << rcmd->id << " box " << bounding_box.x << "," << bounding_box.y << " " << bounding_box.width << "x" << bounding_box.height;
      if (rcmd->commandType == CLAY_RENDER_COMMAND_TYPE_RECTANGLE) cout << " color " << (int) rcmd->renderData.rectangle.backgroundColor.r << "," << (int) rcmd->renderData.rectangle.backgroundColor.g << "," << (int) rcmd->renderData.rectangle.backgroundColor.b << "," << (int) rcmd->renderData.rectangle.backgroundColor.a << " radius " << rcmd->renderData.rectangle.cornerRadius.topLeft;
      if (rcmd->commandType == CLAY_RENDER_COMMAND_TYPE_BORDER) {
        cout << " border " << (int) rcmd->renderData.border.width.top << " color " << (int) rcmd->renderData.border.color.r;
        // identify the element: try the known id patterns
        const char* labels[]= { "menu_button", "division_widget", "enum_widget", "input_text_widget",
          "toggle_widget", "tabs_widget", "icon_tabs_widget", "filtered_choice_widget", "filtered_choice_list",
          "choice_widget", "tree_view_widget", "resize_widget", "simple_widget", "texmacs_widget",
          "pulldown_button", "pullright_button", "user_canvas_widget", "aligned_widget", "hsplit_widget", "vsplit_widget", NULL };
        for (int l= 0; labels[l] != NULL; l++) {
          string lab (labels[l]);
          for (unsigned int k= 0; k < 8000; k++) {
            Clay_String cs= { .isStaticallyAllocated= true, .length= (int32_t) N(lab), .chars= &(lab[0]) };
            Clay_ElementId cid= Clay__HashString (cs, k);
            if (cid.id == rcmd->id) { cout << " <" << lab << " " << k << ">"; break; }
          }
        }
      }
      cout << LF;
    }
    bool offscreen= (bounding_box.x + bounding_box.width < 0) ||
                    (bounding_box.y + bounding_box.height < 0);
    if (offscreen && rcmd->commandType != CLAY_RENDER_COMMAND_TYPE_SCISSOR_START &&
        rcmd->commandType != CLAY_RENDER_COMMAND_TYPE_SCISSOR_END) continue;
    rectangle r (bounding_box.x * ren->pixel,
                 -(bounding_box.y + bounding_box.height) * ren->pixel,
                 (bounding_box.x + bounding_box.width)  * ren->pixel,
                 -bounding_box.y * ren->pixel);
    uint64_t t_cmd= vue_profile_on ? SDL_GetTicksNS () : 0;
    switch (rcmd->commandType) {
      case CLAY_RENDER_COMMAND_TYPE_RECTANGLE: {
        Clay_RectangleRenderData *config = &rcmd->renderData.rectangle;
        color c= rgb_color (config->backgroundColor.r, config->backgroundColor.g,
                            config->backgroundColor.b, config->backgroundColor.a);
        ren->set_pencil (c);
        if (config->cornerRadius.topLeft > 0    || config->cornerRadius.topRight > 0 ||
            config->cornerRadius.bottomLeft > 0 || config->cornerRadius.bottomRight > 0) {
          // Draw rounded rectangle
          SI r_tl= (SI) (config->cornerRadius.topLeft * ren->pixel);
          SI r_tr= (SI) (config->cornerRadius.topRight * ren->pixel);
          SI r_br= (SI) (config->cornerRadius.bottomRight * ren->pixel);
          SI r_bl= (SI) (config->cornerRadius.bottomLeft * ren->pixel);
          ren->rounded_rectangle (r->x1, r->y1, r->x2, r->y2, r_tl, r_tr, r_br, r_bl, true);
        } else {
          ren->fill (r->x1, r->y1, r->x2, r->y2);
        }
      } break;
      case CLAY_RENDER_COMMAND_TYPE_TEXT: {
        Clay_TextRenderData *config = &rcmd->renderData.text;
        // config->fontSize
        // config->fontId
        // config->stringContents.chars
        // config->stringContents.length
        ren->set_pencil (rgb_color (config->textColor.r, config->textColor.g,
                                    config->textColor.b, config->textColor.a));
        //FIXME: consider the style of the text element
        static font fn; // the same for every command and frame
        if (is_nil (fn)) fn= get_default_styled_font (0);
        ren->set_shrinking_factor (3);
        string s (config->stringContents.chars,
                  config->stringContents.length);
        fn ->var_draw (ren, s, r->x1*3, r->y1*3- fn->y1);
        ren->set_shrinking_factor (1);
      } break;
      case CLAY_RENDER_COMMAND_TYPE_BORDER: {
        Clay_BorderRenderData *config = &rcmd->renderData.border;
        color c= rgb_color (config->color.r, config->color.g, config->color.b, config->color.a);
        Clay_BorderWidth bw= config->width;
        bool uniform= (bw.left == bw.right && bw.top == bw.bottom && bw.left == bw.top);
        if (!uniform && bw.bottom == 0 && bw.left > 0 &&
            bw.left == bw.top && bw.top == bw.right &&
            (config->cornerRadius.topLeft > 0 || config->cornerRadius.topRight > 0)) {
          // open at the bottom with rounded top corners (the current tab,
          // which merges with the page below): one line along the left
          // side, the top corners and the right side, on the pixels inside
          SI px= ren->pixel, w= bw.top * px, h= w / 2;
          SI x1= r->x1 + h, x2= r->x2 - h, y1= r->y1, y2= r->y2 - h;
          SI rmax= min (x2 - x1, y2 - y1) / 2;
          SI rl= min ((SI) (config->cornerRadius.topLeft  * px), rmax);
          SI rr= min ((SI) (config->cornerRadius.topRight * px), rmax);
          array<SI> xs, ys;
          xs << x1; ys << y1;
          const int steps= 8; // each corner as a polyline of 8 segments
          for (int i= 0; i <= steps; i++) {
            double t= (M_PI / 2) * i / steps; // from the left side to the top
            xs << (SI) (x1 + rl - rl * cos (t)); ys << (SI) (y2 - rl + rl * sin (t));
          }
          for (int i= 0; i <= steps; i++) {
            double t= (M_PI / 2) * i / steps; // from the top to the right side
            xs << (SI) (x2 - rr + rr * sin (t)); ys << (SI) (y2 - rr + rr * cos (t));
          }
          xs << x2; ys << y1;
          ren->set_pencil (pencil (c, w, cap_flat, join_round));
          ren->lines (xs, ys);
          break;
        }
        if (!uniform) {
          // some sides only (the line under a bar, a separator): each side
          // is a filled strip of its own width, no outline, no corners
          SI px= ren->pixel;
          ren->set_pencil (pencil (c));
          if (bw.left > 0)   ren->fill (r->x1, r->y1, r->x1 + bw.left * px, r->y2);
          if (bw.right > 0)  ren->fill (r->x2 - bw.right * px, r->y1, r->x2, r->y2);
          if (bw.top > 0)    ren->fill (r->x1, r->y2 - bw.top * px, r->x2, r->y2);
          if (bw.bottom > 0) ren->fill (r->x1, r->y1, r->x2, r->y1 + bw.bottom * px);
          break;
        }
        // we need a ticker pen, otherwise the corners look blurry (maybe we should use a different method?)
        pencil p= pencil (c, 2*ren->pixel+((config->width.top-1))*ren->pixel, cap_square);
        ren->set_pencil (p);
#ifdef USE_OLD_BORDER_RENDERING
        const float minRadius = min (bounding_box.width, bounding_box.height) / 2.0f;
        const Clay_CornerRadius clampedRadii = {
          .topLeft= (float) min (config->cornerRadius.topLeft, minRadius) * ren->pixel,
          .topRight= (float) min (config->cornerRadius.topRight, minRadius) * ren->pixel,
          .bottomLeft= (float) min (config->cornerRadius.bottomLeft, minRadius) * ren->pixel,
          .bottomRight= (float) min (config->cornerRadius.bottomRight, minRadius) * ren->pixel
        };
        //edges
        if (config->width.left > 0) {
          ren->fill (r->x1 - ren->pixel,
                     r->y1 + clampedRadii.topLeft - ren->pixel,
                     r->x1 + config->width.left * ren->pixel,
                     r->y2 - clampedRadii.bottomLeft + ren->pixel );
        }
        if (config->width.right > 0) {
          ren->fill (r->x2 - config->width.right * ren->pixel,
                     r->y1 + clampedRadii.topRight - ren->pixel,
                     r->x2 + ren->pixel,
                     r->y2 - clampedRadii.bottomRight + ren->pixel );
        }
        if (config->width.top > 0) {
          ren->fill (r->x1 + clampedRadii.topLeft - ren->pixel,
                     r->y2 - config->width.top * ren->pixel,
                     r->x2 - clampedRadii.topRight + ren->pixel,
                     r->y2 + ren->pixel);
        }
        if (config->width.bottom > 0) {
          ren->fill (r->x1 + clampedRadii.bottomLeft - ren->pixel,
                     r->y1 - ren->pixel,
                     r->x2 - clampedRadii.bottomRight + ren->pixel,
                     r->y1 + config->width.bottom * ren->pixel);
        }
        //corners
        if (config->cornerRadius.topLeft > 0) {
          ren->arc (r->x1, r->y2 - clampedRadii.topLeft - ren->pixel,
                    r->x1 + clampedRadii.topLeft, r->y2, 90*64, 90*64);
        }
        if (config->cornerRadius.topRight > 0) {
          ren->arc (r->x2 - clampedRadii.topRight, r->y2 - clampedRadii.topRight,
                    r->x2, r->y2, 0, 90*64);
        }
        if (config->cornerRadius.bottomLeft > 0) {
          ren->arc (r->x1, r->y1,
                    r->x1 + clampedRadii.bottomLeft, r->y1 + clampedRadii.bottomLeft,
                    180*64, 90*64);
        }
        if (config->cornerRadius.bottomRight > 0) {
          ren->arc (r->x2 - clampedRadii.bottomRight, r->y1,
                    r->x2, r->y1 + clampedRadii.bottomRight, 270*64, 90*64);
        }
#else
        // Use rounded_rectangle for borders
        SI r_tl= (SI) (config->cornerRadius.topLeft * ren->pixel);
        SI r_tr= (SI) (config->cornerRadius.topRight * ren->pixel);
        SI r_br= (SI) (config->cornerRadius.bottomRight * ren->pixel);
        SI r_bl= (SI) (config->cornerRadius.bottomLeft * ren->pixel);
        ren->rounded_rectangle (r->x1, r->y1, r->x2, r->y2, r_tl, r_tr, r_br, r_bl, false);
#endif
      } break;
      case CLAY_RENDER_COMMAND_TYPE_SCISSOR_START: {
        // within the clipping in force (renderer_rep::clip replaces it): an
        // element which clips may be larger than what shows it, as the
        // contents of a dialog made smaller, and was drawn outside of it
        clip_depth++;
        SI x1= rcmd->boundingBox.x * ren->pixel;
        SI y1= -(rcmd->boundingBox.y + rcmd->boundingBox.height) * ren->pixel;
        SI x2= (rcmd->boundingBox.x + rcmd->boundingBox.width) * ren->pixel;
        SI y2= -rcmd->boundingBox.y * ren->pixel;
        SI ox1, oy1, ox2, oy2;
        ren->get_clipping (ox1, oy1, ox2, oy2);
        x1= max (x1, ox1); y1= max (y1, oy1);
        x2= max (x1, min (x2, ox2)); y2= max (y1, min (y2, oy2));
        ren->clip (x1, y1, x2, y2);
          break;
      }
      case CLAY_RENDER_COMMAND_TYPE_SCISSOR_END: {
        if (clip_depth > 0) {
          clip_depth--;
          ren->unclip ();
        }
        break;
      }
      case CLAY_RENDER_COMMAND_TYPE_IMAGE: {
        { static bool reported= false; // the widgets draw their own images
          if (!reported) { reported= true; cout << "TeXmacs] Clay image commands are not supported" << LF; } }
          //SDL_Texture *texture = (SDL_Texture *)rcmd->renderData.image.imageData;
          break;
      }
      case CLAY_RENDER_COMMAND_TYPE_CUSTOM: {
        render_fn fn= (render_fn)rcmd->renderData.custom.customData;
        fn (ren, rcmd->userData, r);
        if (script_pump && gt_render_win != NULL &&
            rcmd->renderData.custom.customData == vue_render_text) {
          // a text, which a script may look for (gui_test_texts), in the
          // points of the window, those of the scripts (the layout is in
          // pixels, density of them per point)
          styled_string ss= (styled_string_rep*) rcmd->userData;
          gt_record (bounding_box,
                     (ss->ctx != NULL ? *ss->ctx : string ("")) * "\t" * ss->s);
        }
        else if (script_pump && gt_render_win != NULL &&
                 rcmd->renderData.custom.customData == vue_render_widget) {
          // an icon (a picture widget): its place and its name
          string e= vue_test_icon (rcmd->userData);
          if (N(e) > 0) gt_record (bounding_box, e);
        }
        break;
      }
      default:
        SDL_Log ("Unknown render command type: %d", rcmd->commandType);
    }
    int ty= (int) rcmd->commandType;
    if (vue_profile_on && ty >= 0 && ty < 12) {
      vue_cmd_ns[ty] += SDL_GetTicksNS () - t_cmd;
      vue_cmd_n[ty]++;
    }
  }
}

void
vue_render_text_fn (renderer ren, void *w, rectangle r) {
  uint64_t t= vue_profile_on ? SDL_GetTicksNS () : 0;
  styled_string ss= (styled_string_rep *)w;
  ren->set_pencil (ss->c);
  ren->set_shrinking_factor (3);
  ss->fn->var_draw (ren, ss->s, r->x1*3, r->y1*3- ss->fn->y1);
  ren->set_shrinking_factor (1);
  if (vue_profile_on) { vue_text_ns += SDL_GetTicksNS () - t; vue_text_n++; }
}

void *vue_render_text= (void*)&vue_render_text_fn;

// The extents of the texts of the widgets, measured once per (font,
// string): a layout pass runs several times per frame and a menu bar holds
// many unchanging labels. A few fonts are in use at once (the plain, bold
// and small ones of the widgets, alternating in one layout), so each has a
// table of its own; with more fonts, the one used least recently makes
// room, and a full table starts again. Bounded: the texts of a UI are few.
struct text_extents {
  string font_name;
  hashmap<string,int> index;
  array<SI> w, h;
  int last_use;
  text_extents (): index (-1), last_use (-1) {}
};

static bool text_extents_stale= false; // the fonts were made again

static text_extents&
text_extents_of (font fn) {
  const int nr_fonts= 8;
  static text_extents tables[nr_fonts];
  static int use_clock= 0;
  if (text_extents_stale) {
    for (int i= 0; i < nr_fonts; i++) tables[i]= text_extents ();
    text_extents_stale= false;
  }
  int found= -1, oldest= 0;
  for (int i= 0; i < nr_fonts; i++) {
    if (tables[i].last_use >= 0 && tables[i].font_name == fn->res_name) {
      found= i; break; }
    if (tables[i].last_use < tables[oldest].last_use) oldest= i;
  }
  if (found < 0) {
    found= oldest;
    tables[found].font_name= fn->res_name;
    tables[found].index= hashmap<string,int> (-1);
    tables[found].w= array<SI> (); tables[found].h= array<SI> ();
  }
  tables[found].last_use= use_clock++;
  return tables[found];
}

static void
layout_text_box (string s, int style, color c, font fn) {
  text_extents& cache= text_extents_of (fn);
  SI w, h;
  int idx= cache.index[s];
  if (idx >= 0) { w= cache.w[idx]; h= cache.h[idx]; }
  else {
    metric ex;
    fn->var_get_extents (s, ex);
    w= ((ex->x2- ex->x1+ 2)/3);
    h= ((fn->y2- fn->y1+ 2)/3);
    abs_round (w, h);
    if (N(cache.w) >= 4096) {
      cache.index= hashmap<string,int> (-1);
      cache.w= array<SI> (); cache.h= array<SI> ();
    }
    cache.index (s)= N(cache.w);
    cache.w << w; cache.h << h;
  }
  styled_string ss= tm_new<styled_string_rep> (s, fn, c);
  if (vue_testing) {
    ss->ctx= tm_new<string> (vue_test_context);
    vue_test_note_label (s);
  }
  styled_strings << ss;
  CLAY_AUTO_ID({
    .layout= {
      .sizing= {
        CLAY_SIZING_FIXED((float) retina_factor*w/PIXEL),
        CLAY_SIZING_FIXED((float) retina_factor*h/PIXEL) }},
    .custom= { .customData= vue_render_text },
    .userData= ss.rep
  }) {};
}

extern int context_style; // style flags added by the enclosing divisions

// A text with emoji (the footer says which character is before the cursor):
// the font of the widgets has none, and drew a square. The emoji, by their
// names (<emoji-grinning-face>) or their code points, come from the emoji
// font, at the size of the font of the widgets, and the rest from that font
static bool
layout_text_emoji (string s, int style, color c, font fn) {
  if (search_forwards ("<emoji-", s) < 0 && search_forwards ("<#", s) < 0)
    return false;
  array<string> parts;
  array<bool>   emoji;
  int i= 0, start= 0, n= N(s);
  while (i < n) {
    int j= tm_grapheme_end (s, i);
    if (j <= i) j= i + 1;
    if (emoji_name (s (i, j)) != "") {
      if (start < i) { parts << s (start, i); emoji << false; }
      parts << emoji_to_code_points (s (i, j)); emoji << true;
      start= j;
    }
    i= j;
  }
  if (N(parts) == 0) return false;
  if (start < n) { parts << s (start, n); emoji << false; }
  // the em of the emoji is that of the font of the widgets
  int dpi= (int) ((72.0 * fn->wquad) / (10.0 * PIXEL) + 0.5);
  font efn= get_emoji_font (10, max (dpi, 1));
  if (is_nil (efn)) return false;
  CLAY_AUTO_ID({
    .layout= { .childAlignment= { .y= CLAY_ALIGN_Y_CENTER }}})
  {
    for (int k= 0; k < N(parts); k++)
      layout_text_box (parts[k], style, c, emoji[k]? efn: fn);
  }
  return true;
}

void layout_text (string s, int style, color c) {
  style |= context_style;
  // grey and inert texts are greyed, whatever color was asked for
  if (style & (WIDGET_STYLE_GREY | WIDGET_STYLE_INERT)) c= dark_grey;
  // the widgets (and the core) ask for black and dark grey without knowing
  // about the theme: those two are the text colours of the theme, so that
  // a dark theme does not need every call site to be changed
  if (c == black) c= theme_color (the_theme.text);
  else if (c == dark_grey) c= theme_color (the_theme.text_grey);
  if (style & WIDGET_STYLE_CENTERED) {
    // centered in the space given by the container
    CLAY_AUTO_ID({
      .layout= {
        .sizing= { .width= CLAY_SIZING_GROW(0) },
        .childAlignment= { .x= CLAY_ALIGN_X_CENTER }}})
    {
      font fn= get_default_styled_font (style);
      if (!layout_text_emoji (s, style, c, fn)) layout_text_box (s, style, c, fn);
    }
  }
  else {
    font fn= get_default_styled_font (style);
    if (!layout_text_emoji (s, style, c, fn)) layout_text_box (s, style, c, fn);
  }
}

// The font of the symbols which the font of the widgets does not have, at
// its size: the keys of the shortcuts on a Mac in the browser (Fira has no
// command sign, no option sign...), from STIX Two Math, which has them all
static font
widget_symbol_font (int style) {
  bool mini= (style & WIDGET_STYLE_MINI) != 0;
  int sz= 11, dpi= 300;
  if (mini) { sz= (int) (0.6 * sz); dpi= (int) (1.3333333 * dpi); }
  return unicode_font ("STIXTwoMath-Regular", sz, (int) (0.95 * dpi));
}

// A keyboard shortcut (as the menus show it): the characters of the font of
// the widgets in it, the others from widget_symbol_font, run by run
void
layout_keys (string s, int style, color c) {
  style |= context_style;
  if (style & (WIDGET_STYLE_GREY | WIDGET_STYLE_INERT)) c= dark_grey;
  if (c == black) c= theme_color (the_theme.text);
  else if (c == dark_grey) c= theme_color (the_theme.text_grey);
  font fn= get_default_styled_font (style);
  font sym;
  string run;
  bool run_sym= false;
  int i= 0;
  auto flush= [&] () {
    if (N(run) == 0) return;
    layout_text_box (run, style, c, run_sym ? sym : fn);
    run= "";
  };
  CLAY_AUTO_ID({ .layout= { .childAlignment= { .y= CLAY_ALIGN_Y_CENTER } } }) {
    while (i < N(s)) {
      int start= i;
      tm_char_forwards (s, i);
      string ch= s (start, i);
      bool need= !fn->supports (ch);
      if (need && is_nil (sym)) sym= widget_symbol_font (style);
      if (need && !sym->supports (ch)) need= false; // as it is, then
      if (need != run_sym) { flush (); run_sym= need; }
      run << ch;
    }
    flush ();
  }
}

//******************************************************************************
// Single-window mode: virtual windows
//
// In a browser there is one canvas and no other window. The only SDL window
// is the host, a container with nothing of its own, and all the windows of
// TeXmacs are virtual: each has its layout context and its input state as an
// SDL window has, but no SDL window. The windows of the editors are tabs:
// each fills the host, and only the active one is shown (the page shows the
// tabs, see misc/wasm/frame.js). The other windows (dialogs, tools,
// balloons, popups) float above the active tab, the dialogs with a title
// bar to move and close them and a frame to resize them by its edges and
// corners. The host draws them (composite_virtual_windows)
// and hands them the pointer events which fall on them and the keys when
// one of them has the focus (route_pointer, route_keys). Their positions are
// screen points like those of SDL windows, so that the code which places a
// window relative to another does not change.
//
// Always on in the browser; on the desktop with TEXMACS_VUE_SINGLE_WINDOW.
//******************************************************************************

static bool
single_window_mode () {
#ifdef __EMSCRIPTEN__
  return true;
#else
  static int on= -1;
  if (on < 0) {
    string v= get_env ("TEXMACS_VUE_SINGLE_WINDOW");
    on= (N(v) > 0 && v != "0") ? 1 : 0;
  }
  return on == 1;
#endif
}

bool
vue_single_window () {
  return single_window_mode ();
}

class vue_virtual_window_rep;
static vue_sdl_base_window_rep* the_host= NULL;       // holds the others
// the factor of the points of the display of the host (see points_factor),
// which the sizes and the places of the windows it holds take
static double host_points () {
  return the_host != NULL ? the_host->size_points () : display_points; }
static bool host_is_bare= false; // the host outlived its own window, see forget_host
static array<vue_virtual_window_rep*> virtual_windows; // back to front
static vue_virtual_window_rep* focused_virtual= NULL;  // gets the keys
static vue_virtual_window_rep* active_tab= NULL;       // the tab shown
static array<vue_virtual_window_rep*> tabs;            // in the order of creation
static bool frame_dirty= false;                        // the page must hear of the tabs
// (points of the display: larger with the interface scaling, as the rest)
#define title_bar_h (24.0f * vue_interface_scale ())
#define frame_w (4.0f * vue_interface_scale ()) // the frame around a dialog
static const float frame_grab= 3.0f;  // and outside it, which also grabs it
static const float dialog_min_w= 120.0f, dialog_min_h= 48.0f; // resized

// the content area of the host, in screen points (the virtual windows are
// first brought up to date with a move or a resize of the host)
static void
host_geometry (float& x, float& y, float& w, float& h) {
  x= y= 0; w= h= 1;
  if (the_host == NULL) return;
  host_changed ();
  int ix, iy, iw, ih;
  SDL_GetWindowPosition (the_host->sdl_win, &ix, &iy);
  SDL_GetWindowSize (the_host->sdl_win, &iw, &ih);
  x= ix; y= iy; w= iw; h= ih;
}

class vue_virtual_window_rep : public vue_window_rep {
public:
  float x, y;  // top left corner of the contents, screen points
  float w, h;  // size of the contents, points
  bool  placed; // positioned by TeXmacs (else centered on the host)
  bool  tab;    // the window of an editor: fills the host, shown when active
  bool  on_top; // above the other virtual windows (see restack)
  // a window may fill the host instead of floating on it, as its contents:
  // a tab (the window of an editor, in the browser and in single-window
  // mode), in full screen mode (presentations), and the editor which takes
  // the place of the window of a closed host (see promote_editor); the
  // geometry it had is restored when it floats again
  bool  full, promoted;
  float saved_x, saved_y, saved_w, saved_h;
  SI Min_w, Min_h, Max_w, Max_h;

  vue_virtual_window_rep (vue_widget w, string name, bool popup, bool tab);
  ~vue_virtual_window_rep ();

  void*  platform_window () { return NULL; }
  bool   fills () { return full || promoted || tab; }
  bool   decorated () { return !popup && !fills (); }
  // the interface scaling changed by this ratio: the window follows. Its
  // place too, from the corner (hx, hy) of a host which grows as well, or
  // around its own centre on a host which keeps its size (the browser)
  void   rescale (float r, float hx, float hy, bool host_grows) {
    if (host_grows) {
      saved_x= hx + (saved_x - hx) * r; saved_y= hy + (saved_y - hy) * r;
      if (!fills ()) { x= hx + (x - hx) * r; y= hy + (y - hy) * r; }
    }
    else {
      saved_x += saved_w * (1 - r) / 2; saved_y += saved_h * (1 - r) / 2;
      if (!fills ()) { x += w * (1 - r) / 2; y += h * (1 - r) / 2; }
    }
    saved_w *= r; saved_h *= r;
    if (!fills ()) { w *= r; h *= r; } }
  float  top () { return decorated () ? y - title_bar_h : y; }
  int    layer () { return fills () ? 0 : popup ? 3 : on_top ? 2 : 1; }
  void   destroy_event ();
  void   update_title ();
  void   set_name (string n) { if (the_name != n) { the_name= n; update_title (); } }
  string get_name () { return the_name; }
  void   set_modified (bool flag) {
    if (modified != flag) { modified= flag; update_title (); } }
  void   set_file (string f) { if (the_file != f) { the_file= f; update_title (); } }
  void   saved ();
  void   set_visibility (bool flag);
  void   set_full_screen (bool flag);
  void   set_on_top (bool flag);
  void   set_size (SI w, SI h);
  void   set_size_limits (SI min_w, SI min_h, SI max_w, SI max_h);
  void   get_size (SI& w, SI& h);
  void   get_size_limits (SI& min_w, SI& min_h, SI& max_w, SI& max_h);
  void   set_position (SI x, SI y);
  void   get_position (SI& x, SI& y);
  void   update_density ();
  void   layout_size (int& w, int& h);
  void   process_layout ();
  void   process_redraw () {} // drawn by the host, see composite_virtual_windows
  void   draw_picture (void *data, picture pic);
  void   get_viewport_size (void *data, int& w, int& h);

  void   show ();
  void   raise ();
  void   clamp ();
  int    frame_edges (float sx, float sy);
  void   resize_from (int e, float x0, float y0, float w0, float h0,
                      float dx, float dy);
  void   fit_tab ();
  void   fill ();
  void   set_fills (bool full, bool promoted);
  bool   contains (float sx, float sy) {
    return sx >= x && sx < x + w && sy >= y && sy < y + h; }
  bool   in_title_bar (float sx, float sy) {
    return decorated () && sx >= x && sx < x + w && sy >= y - title_bar_h && sy < y; }
};

static void focus_virtual (vue_virtual_window_rep* v);
static void activate_tab (vue_virtual_window_rep* v);
static void promote_editor ();
static vue_window pointer_hover= NULL;             // the window under the pointer
static vue_virtual_window_rep* pointer_capture= NULL; // a button is held in it
static vue_virtual_window_rep* drag_win= NULL;     // moved by its title bar
static float drag_dx= 0, drag_dy= 0;
static vue_virtual_window_rep* resize_win= NULL;   // resized by its frame
static int   resize_edges= 0;                      // see frame_edges
static float resize_px, resize_py;                 // where the drag started
static float resize_x0, resize_y0, resize_w0, resize_h0; // and the window then

vue_virtual_window_rep::vue_virtual_window_rep (vue_widget _content, string _name,
                                                bool _popup, bool _tab)
  : vue_window_rep (_content, _name, _popup), x (0), y (0), w (200), h (200),
    placed (false), tab (_tab), on_top (false), full (false), promoted (false),
    saved_x (0), saved_y (0), saved_w (200), saved_h (200),
    Min_w (0), Min_h (0), Max_w (0), Max_h (0)
{
  if (DEBUG_VUE) debug_widgets << "create vue_virtual_window_rep " << id << (popup ? " (popup)" : "") << LF;
  the_name= name;
  mod_name= name;
  nr_windows++;
  last_created_window= this;
  id= serial++; // as the SDL windows do, so that the ids are the same
  id_to_window (id)= this;
  set_identifier (abstract (content), id);
  notify_position (abstract (content), 0, 0);
  notify_size (abstract (content), (SI) w, (SI) h);
  init_window_clay (this, (int) w, (int) h);
  update_density ();
  {
    with_window frame (this);
    Clay_SetMeasureTextFunction (ren_measure_text, this);
  }
  virtual_windows << this;
  if (tab) { tabs << this; fit_tab (); frame_dirty= true; }
  raise (); // below the popups and the windows on top
}

// the windows which a host holds, but the popups (the menus and balloons,
// which go with the window they were opened from)
static int
nr_hosted_windows () {
  int n= 0;
  for (int i= 0; i < N(virtual_windows); i++)
    if (!virtual_windows[i]->popup) n++;
  return n;
}

vue_virtual_window_rep::~vue_virtual_window_rep () {
  if (DEBUG_VUE) debug_widgets << "destroy vue_virtual_window_rep " << id << LF;
  vue_simple_widget_rep::forget_window (this);
  if (last_created_window == this) last_created_window= NULL;
  if (script_win == this) script_win= NULL;
  if (snapshot_win == this) snapshot_win= NULL;
  if (pointer_hover == this) pointer_hover= NULL;
  if (pointer_capture == this) pointer_capture= NULL;
  if (drag_win == this) drag_win= NULL;
  if (focused_virtual == this) focus_virtual (NULL);
  if (resize_win == this) resize_win= NULL;
  array<vue_virtual_window_rep*> rest;
  for (int i= 0; i < N(virtual_windows); i++)
    if (virtual_windows[i] != this) rest << virtual_windows[i];
  virtual_windows= rest;
  if (tab) {
    // the tab goes: its neighbour (the one after it, else before) is shown
    int at= -1;
    array<vue_virtual_window_rep*> others;
    for (int i= 0; i < N(tabs); i++)
      if (tabs[i] == this) at= i; else others << tabs[i];
    tabs= others;
    frame_dirty= true;
    if (active_tab == this) {
      active_tab= NULL;
      vue_virtual_window_rep* next= NULL;
      for (int i= max (at, 0); i < N(tabs) && next == NULL; i++)
        if (tabs[i]->shown) next= tabs[i];
      for (int i= min (at, N(tabs)) - 1; i >= 0 && next == NULL; i--)
        if (tabs[i]->shown) next= tabs[i];
      if (focused_virtual == this) focused_virtual= NULL;
      activate_tab (next);
    }
  }
  if (focused_virtual == this) focus_virtual (NULL);
  id_to_window->reset (id);
  id= 0;
  set_identifier (abstract (content), 0);
  nr_windows--;
  SDL_free (clay_arena.memory);
  // the host which outlived its window: another editor takes the place of
  // this one, and the host goes with the last window it holds
  if (host_is_bare && the_host != NULL) {
    if (nr_hosted_windows () == 0) tm_delete (the_host);
    else if (promoted) promote_editor ();
  }
}

void
vue_virtual_window_rep::destroy_event () {
  notify_window_destroy (orig_name);
  vue_window_close_request (content);
}

// the name and the marker of unsaved changes, as vue_sdl_base_window_rep
// shows them in its title; the title bar is drawn with mod_name, and the
// host shows the title of the editor which fills it in place of its own
void
vue_virtual_window_rep::update_title () {
  mod_name= modified ? the_name * " *" : the_name;
  if (tab) {
    // the tabs of the page, and the title of the host for the active one
    frame_dirty= true;
    if (active_tab == this && the_host != NULL) {
      the_host->set_document (the_name, modified, the_file);
    }
  }
  if (promoted && the_host != NULL)
    the_host->show_title (the_name, modified, the_file);
}

// the document of the host is that of the active tab or of the editor
// which fills it: it may have a file now
void
vue_virtual_window_rep::saved () {
  if (the_host == NULL) return;
#ifdef OS_MACOS
  if (!the_host->file_pending) return;
#endif
  if (promoted) the_host->show_title (the_name, modified, the_file);
  else if (tab && active_tab == this) the_host->saved ();
}

void
vue_virtual_window_rep::update_density () {
  if (the_host == NULL) return;
  density= the_host->density;
  retina= the_host->retina;
}

void
vue_virtual_window_rep::layout_size (int& lw, int& lh) {
  lw= max (1, (int) (w * density + 0.5f));
  lh= max (1, (int) (h * density + 0.5f));
}

// a tab takes the place of the host
void
vue_virtual_window_rep::fit_tab () {
  float hx, hy, hw, hh;
  host_geometry (hx, hy, hw, hh);
  x= hx; y= hy; w= hw; h= hh;
  placed= true;
}

void
vue_virtual_window_rep::process_layout () {
  update_density ();
  if (tab) fit_tab ();
  layout_window_passes (this);
  layout_passes++;
  if (visible_requested && !shown && (ready_to_show || layout_passes > 10))
    show ();
}

// the whole content area of the host
void
vue_virtual_window_rep::fill () {
  float hx, hy, hw, hh;
  host_geometry (hx, hy, hw, hh);
  x= hx; y= hy; w= hw; h= hh;
}

// keep the window, title bar and frame included, on the host; a dialog
// larger than the host is made smaller (its contents scroll, see
// vue_plain_window_widget_rep::do_layout)
void
vue_virtual_window_rep::clamp () {
  if (fills ()) { fill (); return; }
  float hx, hy, hw, hh;
  host_geometry (hx, hy, hw, hh);
  float tb= decorated () ? title_bar_h : 0;
  float f= decorated () ? frame_w : 0;
  if (decorated ()) {
    w= min (w, max (hw - 2*f, 1.0f));
    h= min (h, max (hh - tb - 2*f, 1.0f));
  }
  if (x + w + f > hx + hw) x= hx + hw - w - f;
  if (x - f < hx) x= hx + f;
  if (y + h + f > hy + hh) y= hy + hh - h - f;
  if (y - tb - f < hy) y= hy + tb + f;
}

// the edges of the frame of a dialog under the point (sx, sy): 1 left,
// 2 right, 4 top, 8 bottom, two of them at a corner (which takes some
// length of the sides, to be easy to grab); 0 elsewhere
int
vue_virtual_window_rep::frame_edges (float sx, float sy) {
  if (!decorated () || !shown) return 0;
  float x1= x - frame_w, x2= x + w + frame_w;
  float y1= top () - frame_w, y2= y + h + frame_w;
  if (sx < x1 - frame_grab || sx >= x2 + frame_grab ||
      sy < y1 - frame_grab || sy >= y2 + frame_grab) return 0;
  int e= 0;
  if (sx < x) e |= 1; else if (sx >= x + w) e |= 2;
  if (sy < top ()) e |= 4; else if (sy >= y + h) e |= 8;
  const float corner= 14.0f;
  if (e & 3) { if (sy < y1 + corner) e |= 4; else if (sy >= y2 - corner) e |= 8; }
  if (e & 12) { if (sx < x1 + corner) e |= 1; else if (sx >= x2 - corner) e |= 2; }
  return e;
}

// the frame of a dialog was dragged by (dx, dy) from where the window was
// (x0, y0, w0, h0): its edges e follow, within the host and the limits
void
vue_virtual_window_rep::resize_from (int e, float x0, float y0, float w0,
                                     float h0, float dx, float dy) {
  float hx, hy, hw, hh;
  host_geometry (hx, hy, hw, hh);
  // at most up to the edges of the host, and to the limits of the contents
  float max_w= (e & 1) ? x0 + w0 - (hx + frame_w) : hx + hw - frame_w - x0;
  float max_h= (e & 4) ? y0 + h0 - (hy + title_bar_h + frame_w)
                       : hy + hh - frame_w - y0;
  if (Max_w > 0) max_w= min (max_w, sdl_pointsf (Max_w, host_points ()));
  if (Max_h > 0) max_h= min (max_h, sdl_pointsf (Max_h, host_points ()));
  float nw= w0, nh= h0;
  if (e & 1) nw= w0 - dx; else if (e & 2) nw= w0 + dx;
  if (e & 4) nh= h0 - dy; else if (e & 8) nh= h0 + dy;
  nw= max (min (nw, max_w), min (dialog_min_w, w0));
  nh= max (min (nh, max_h), min (dialog_min_h, h0));
  x= (e & 1) ? x0 + w0 - nw : x0;
  y= (e & 4) ? y0 + h0 - nh : y0;
  w= nw; h= nh;
  placed= true;
  gui_needs_relayout= true;
}

// the pointer of the host: a double arrow over the frame of a dialog
static void
set_frame_cursor (int e) {
  static int current= 0;
  static SDL_Cursor* cursors[16]= { NULL };
  if (e == current) return;
  current= e;
  SDL_SystemCursor c= SDL_SYSTEM_CURSOR_DEFAULT;
  switch (e) {
    case 1: case 2: c= SDL_SYSTEM_CURSOR_EW_RESIZE; break;
    case 4: case 8: c= SDL_SYSTEM_CURSOR_NS_RESIZE; break;
    case 5: case 10: c= SDL_SYSTEM_CURSOR_NWSE_RESIZE; break;
    case 6: case 9: c= SDL_SYSTEM_CURSOR_NESW_RESIZE; break;
    default: e= 0;
  }
  if (cursors[e] == NULL) cursors[e]= SDL_CreateSystemCursor (c);
  if (cursors[e] != NULL) SDL_SetCursor (cursors[e]);
}

void
vue_virtual_window_rep::show () {
  shown= true;
  if (tab) {
    // a new window of an editor becomes the active tab
    fit_tab ();
    activate_tab (this);
    return;
  }
  if (!placed && !fills ()) {
    // centered on the host (a dialog nobody positioned)
    float hx, hy, hw, hh;
    host_geometry (hx, hy, hw, hh);
    x= hx + (hw - w) / 2;
    y= hy + (hh - h) / 2;
  }
  clamp ();
  raise ();
  if (!popup) focus_virtual (this);
}

// The order of the windows, back to front, by layer: those which fill the
// host (they are its contents), the others, the ones on top (tools), and
// the popups and balloons, which are above everything, as the menus and
// the tooltips of the desktop. The order within a layer is kept.
static void
restack () {
  array<vue_virtual_window_rep*> sorted;
  for (int l= 0; l <= 3; l++)
    for (int i= 0; i < N(virtual_windows); i++)
      if (virtual_windows[i]->layer () == l) sorted << virtual_windows[i];
  virtual_windows= sorted;
}

// to the front of its layer
void
vue_virtual_window_rep::raise () {
  array<vue_virtual_window_rep*> rest;
  for (int i= 0; i < N(virtual_windows); i++)
    if (virtual_windows[i] != this) rest << virtual_windows[i];
  virtual_windows= rest << this;
  restack ();
}

// Above the other windows, or back among them. Only the layer changes: the
// window is not raised (turning it off let it jump in front of the others),
// it ends up at the bottom of the windows on top, or at the top of the rest.
void
vue_virtual_window_rep::set_on_top (bool flag) {
  if (on_top == flag) return;
  on_top= flag;
  restack ();
}

// full: set_full_screen; promoted: see promote_editor
void
vue_virtual_window_rep::set_fills (bool _full, bool _promoted) {
  bool before= fills ();
  full= _full; promoted= _promoted;
  if (fills () == before) return;
  if (fills ()) {
    saved_x= x; saved_y= y; saved_w= w; saved_h= h;
    fill ();
  }
  else {
    x= saved_x; y= saved_y; w= saved_w; h= saved_h;
    clamp ();
  }
  restack ();
}


void
vue_virtual_window_rep::set_visibility (bool flag) {
  visible_requested= flag;
  if (!flag) {
    shown= false;
    if (tab && active_tab == this) {
      active_tab= NULL;
      for (int i= 0; i < N(tabs); i++)
        if (tabs[i] != this && tabs[i]->shown) { activate_tab (tabs[i]); break; }
      frame_dirty= true;
    }
    if (focused_virtual == this) focus_virtual (NULL);
    if (pointer_capture == this) pointer_capture= NULL;
    if (drag_win == this) drag_win= NULL;
    if (resize_win == this) resize_win= NULL;
  }
  else if (ready_to_show && !shown) show ();
  // a tab already shown is brought to the front (switch_to_window maps the
  // window of a buffer to switch to it: the Go menu, switch-to-buffer*)
  else if (shown && tab && active_tab != this) activate_tab (this);
  // otherwise it is shown by process_layout once it fits its contents
}

void
vue_virtual_window_rep::set_size (SI sw, SI sh) {
  if (tab) {
    // a tab has the size of the host: the desktop resizes the host, in the
    // browser the size is that of the page
#ifndef __EMSCRIPTEN__
    if (the_host != NULL) the_host->set_size (sw, sh);
#endif
    return;
  }
  float nw= max (1.0f, sdl_pointsf (sw, host_points ()));
  float nh= max (1.0f, sdl_pointsf (sh, host_points ()));
  if (Min_w > 0) nw= max (nw, sdl_pointsf (Min_w, host_points ()));
  if (Min_h > 0) nh= max (nh, sdl_pointsf (Min_h, host_points ()));
  if (Max_w > 0) nw= min (nw, sdl_pointsf (Max_w, host_points ()));
  if (Max_h > 0) nh= min (nh, sdl_pointsf (Max_h, host_points ()));
  // a window which fills the host gets that size when it floats again
  if (fills ()) { saved_w= nw; saved_h= nh; return; }
  w= nw; h= nh;
  if (shown) clamp ();
}

#ifdef __EMSCRIPTEN__
EM_JS (void, vue_web_full_screen, (int on), {
  if (typeof tmFrame !== 'undefined' && tmFrame.fullScreen) tmFrame.fullScreen (!!on);
});
#endif

// presentation and full screen modes (SLOT_FULL_SCREEN, see
// vue_texmacs_widget_rep::send): a tab is already the whole of the host,
// which goes full screen; in the browser the page does it, and hides its
// frame (tmFrame.fullScreen in misc/wasm/frame.js). A window floating on the
// host takes the whole host (the host itself goes full screen only when it
// is asked to, as a window)
void
vue_virtual_window_rep::set_full_screen (bool flag) {
  if (tab) {
    full= flag;
#ifdef __EMSCRIPTEN__
    vue_web_full_screen (flag ? 1 : 0);
#else
    if (the_host != NULL) the_host->set_full_screen (flag);
#endif
    return;
  }
  set_fills (flag, promoted);
  if (flag && shown) focus_virtual (this);
}

void
vue_virtual_window_rep::set_size_limits (SI min_w, SI min_h, SI max_w, SI max_h) {
  Min_w= min_w; Min_h= min_h; Max_w= max_w; Max_h= max_h;
}

void
vue_virtual_window_rep::get_size (SI& sw, SI& sh) {
  if (tab) fit_tab ();
  sw= tm_length (w, host_points ());
  sh= tm_length (h, host_points ());
}

void
vue_virtual_window_rep::get_size_limits (SI& min_w, SI& min_h, SI& max_w, SI& max_h) {
  min_w= Min_w; min_h= Min_h; max_w= Max_w; max_h= Max_h;
}

void
vue_virtual_window_rep::set_position (SI sx, SI sy) {
  if (tab) {
#ifndef __EMSCRIPTEN__
    if (the_host != NULL) the_host->set_position (sx, sy);
#endif
    return;
  }
  host_changed (); // or a pending move of the host would move it too
  placed= true;
  if (fills ()) {
    saved_x= sdl_pointsf (sx, host_points ());
    saved_y= sdl_pointsf (-sy, host_points ());
    return;
  }
  x= sdl_pointsf (sx, host_points ());
  y= sdl_pointsf (-sy, host_points ());
  clamp ();
}

void
vue_virtual_window_rep::get_position (SI& sx, SI& sy) {
  host_changed ();
  if (tab) fit_tab ();
  sx= tm_length (x, host_points ());
  sy= tm_length (-y, host_points ());
}

void
vue_virtual_window_rep::draw_picture (void *data, picture pic) {
  vue_render_ren_data* d= (vue_render_ren_data*)data;
  d->ren->draw_picture (pic, d->r->x1, d->r->y1);
}

void
vue_virtual_window_rep::get_viewport_size (void *data, int& vw, int& vh) {
  vue_render_ren_data* d= (vue_render_ren_data*)data;
  vw= (d->r->x2 - d->r->x1) / d->ren->pixel;
  vh= (d->r->y2 - d->r->y1) / d->ren->pixel;
}

static bool
is_host (vue_window w) {
  return w != NULL && w == (vue_window) the_host;
}

// The geometry of the host last seen, in screen points (unknown while
// host_w < 0). The windows on it are screen positioned, as SDL windows are:
// when the host moves they move with it, and when it shrinks they are
// brought back on it. Checked whenever the geometry of the host is asked
// for (host_geometry) and at each redraw of the host (track_geometry),
// which is how a move of the host is noticed.
static int host_x= 0, host_y= 0, host_w= -1, host_h= -1;

static void
host_changed () {
  if (the_host == NULL) return;
  int x, y, w, h;
  SDL_GetWindowPosition (the_host->sdl_win, &x, &y);
  SDL_GetWindowSize (the_host->sdl_win, &w, &h);
  if (x == host_x && y == host_y && w == host_w && h == host_h) return;
  bool known= (host_w >= 0);
  float dx= (float) (x - host_x), dy= (float) (y - host_y);
  host_x= x; host_y= y; host_w= w; host_h= h; // before clamp, which asks
  if (!known) return;
  for (int i= 0; i < N(virtual_windows); i++) {
    vue_virtual_window_rep* v= virtual_windows[i];
    v->x += dx; v->y += dy;
    v->saved_x += dx; v->saved_y += dy;
    v->clamp ();
  }
}

// The editor which fills the host in place of its window: when the window
// of the host is closed, the windows it holds would be lost with it, so
// the host keeps the SDL window (forget_host) and the editor on top takes
// its place, as its contents. The editors are the windows TeXmacs names
// "TeXmacs", "TeXmacs:2"... (unique_window_name in tm_window.cpp); with
// none, the other windows stay where they are on an empty host.
static void
promote_editor () {
  if (the_host == NULL) return;
  vue_virtual_window_rep* best= NULL;
  for (int i= N(virtual_windows) - 1; i >= 0 && best == NULL; i--) {
    vue_virtual_window_rep* v= virtual_windows[i];
    if (!v->popup && v->visible_requested && starts (v->orig_name, "TeXmacs"))
      best= v;
  }
  if (best == NULL) return;
  best->set_fills (best->full, true);
  best->update_title ();
  if (best->shown) focus_virtual (best);
}

// The host goes away. The virtual windows it holds would go with it: the
// SDL window is handed over to a host with no contents of its own, which
// goes on holding them, and an editor among them is promoted in place of
// the one which was closed. That host goes with the last window it holds
// (see ~vue_virtual_window_rep).
static void
forget_host (vue_window w) {
  if (!is_host (w)) return;
  vue_sdl_base_window_rep* old= the_host;
  the_host= NULL;
  host_is_bare= false;
  host_w= host_h= -1;
  if (pointer_hover == w) pointer_hover= NULL;
  if (!single_window_mode () || is_headless () || nr_hosted_windows () == 0)
    return;
  SDL_Window* sw= old->sdl_win;
  Window_to_window->reset (sw);
  old->sdl_win= NULL; // not destroyed with the old window
  vue_widget empty (tm_new<vue_widget_rep> ("vue_host"));
  if (vue_gpu_windows ())
    the_host= tm_new<vue_sdl_gpu_window_rep> (empty, "", false, sw);
  else the_host= tm_new<vue_sdl_mupdf_window_rep> (empty, "", false, sw);
  host_is_bare= true;
  SDL_SetWindowTitle (sw, "TeXmacs");
  promote_editor ();
}

// Closing the host which outlived its window closes the windows it holds
// (they may refuse, e.g. a document with unsaved changes). Returns whether
// w was such a host.
static bool
close_hosted_windows (vue_window w) {
  if (!host_is_bare || !is_host (w)) return false;
  array<vue_virtual_window_rep*> vl= virtual_windows;
  // (by the ids taken before: a window closed by the close of another one
  // is freed; the ids are never reused)
  array<int> vids;
  for (int i= 0; i < N(vl); i++) vids << vl[i]->id;
  for (int i= N(vl) - 1; i >= 0; i--)
    if (id_to_window->contains (vids[i]) && !vl[i]->popup)
      vl[i]->destroy_event ();
  return true;
}

// The editors are told of a change of focus when the loop may change them,
// before the interpose handler applies their changes (deliver_focus). A
// focus given in between, e.g. to a tab made by a command of the interpose
// handler, left an editor with changes not applied when it was repainted
// ("Invalid situation (514) in edit_interface_rep::handle_repaint"): the
// windows of SDL get their focus as events, at the start of the loop.
static array<int>  focus_ids;
static array<bool> focus_flags;

static void
queue_focus (vue_window w, bool flag) {
  if (w == NULL) return;
  focus_ids << w->id;
  focus_flags << flag;
}

static void
deliver_focus () {
  array<int> ids= focus_ids;
  array<bool> flags= focus_flags;
  focus_ids= array<int> ();
  focus_flags= array<bool> ();
  for (int i= 0; i < N(ids); i++)
    if (id_to_window->contains (ids[i]))
      notify_window_focus ((vue_window) id_to_window[ids[i]], flags[i]);
}

// the keys go to the focused virtual window, or to the host; the widget
// which has the focus in each is told whether its window has it
static void
focus_virtual (vue_virtual_window_rep* v) {
  if (v == NULL) v= active_tab; // the base of the keys is the tab shown
  if (focused_virtual == v) return;
  vue_window old= (focused_virtual != NULL) ? (vue_window) focused_virtual
                                            : (vue_window) the_host;
  focused_virtual= v;
  vue_window cur= (v != NULL) ? (vue_window) v : (vue_window) the_host;
  queue_focus (old, false);
  queue_focus (cur, true);
}

// the tab v is shown, gets the keys, and gives its name to the host
static void
activate_tab (vue_virtual_window_rep* v) {
  active_tab= v;
  frame_dirty= true;
  gui_needs_relayout= true;
  if (v != NULL) {
    focus_virtual (v);
    if (the_host != NULL) {
      the_host->set_document (v->the_name, v->modified, v->the_file);
    }
  }
}

// a text drawn with the fonts of the widgets, vertically centered in the
// band [y1, y2] (renderer coordinates, see vue_render_text_fn)
static void
draw_band_text (renderer ren, string s, int style, color c, SI x, SI y1, SI y2) {
  font fn= get_default_styled_font (style);
  SI th= (fn->y2 - fn->y1) / 3;
  SI yb= y1 + ((y2 - y1) - th) / 2;
  ren->set_pencil (c);
  ren->set_shrinking_factor (3);
  fn->var_draw (ren, s, x*3, yb*3 - fn->y1);
  ren->set_shrinking_factor (1);
}

// The floating elements of the layout of the host with at least this
// depth, its pulldown menus (5), the lists of its choice widgets and its
// balloons (10), are above the virtual windows, as the menus and the
// tooltips of the desktop are above its windows; the scroll bars (1) are
// not. Clay sorts the commands by depth: those are at the end.
static const int16_t host_overlay_z= 5;

static int32_t
host_overlay_start (Clay_RenderCommandArray& a) {
  for (int32_t i= 0; i < a.length; i++)
    if (Clay_RenderCommandArray_Get (&a, i)->zIndex >= host_overlay_z) return i;
  return a.length;
}

// is there such an element of the host at (x, y) (points in the host)?
// Then the pointer is for the host, whatever is below
static bool
host_overlay_at (float x, float y) {
  if (the_host == NULL) return false;
  Clay_RenderCommandArray& a= the_host->render_commands;
  float d= the_host->density, px= x * d, py= y * d;
  for (int32_t i= host_overlay_start (a); i < a.length; i++) {
    Clay_BoundingBox b= Clay_RenderCommandArray_Get (&a, i)->boundingBox;
    if (px >= b.x && px < b.x + b.width && py >= b.y && py < b.y + b.height)
      return true;
  }
  return false;
}

// fill the rectangle x1..x2, y1..y2 (device pixels, y downwards) with its
// corners rounded by r
static void
fill_rounded (renderer ren, int x1, int y1, int x2, int y2, float r) {
  SI px= ren->pixel;
  r= min (r, (float) min (x2 - x1, y2 - y1) / 2.0f);
  if (r < 1.0f) { ren->fill (x1*px, -y2*px, x2*px, -y1*px); return; }
  int n= max (2, (int) (r / 1.5f));  // the segments of a quarter of circle
  float cx[4]= { x2 - r, x1 + r, x1 + r, x2 - r };
  float cy[4]= { y1 + r, y1 + r, y2 - r, y2 - r };
  array<SI> xs, ys;
  for (int c= 0; c < 4; c++)
    for (int k= 0; k <= n; k++) {
      double a= (c + (double) k / n) * M_PI / 2.0;
      xs << (SI) ((cx[c] + r * cos (a)) * px);
      ys << (SI) (-(cy[c] - r * sin (a)) * px);
    }
  ren->polygon (xs, ys);
}

// A popup without frame whose contents are a box with rounded corners which
// covers it (the wait indicator): it paints its own background, and the
// background of the window would show at the corners, outside the curve
static bool
rounded_popup (vue_virtual_window_rep* v, int W, int H) {
  if (!v->popup || v->decorated ()) return false;
  Clay_RenderCommandArray& a= v->render_commands;
  for (int32_t i= 0; i < a.length; i++) {
    Clay_RenderCommand* c= Clay_RenderCommandArray_Get (&a, i);
    if (c->commandType == CLAY_RENDER_COMMAND_TYPE_SCISSOR_START) continue;
    if (c->commandType != CLAY_RENDER_COMMAND_TYPE_RECTANGLE) return false;
    Clay_RectangleRenderData* d= &c->renderData.rectangle;
    Clay_BoundingBox bb= c->boundingBox;
    return d->backgroundColor.a >= 255 && d->cornerRadius.topLeft > 0 &&
           bb.x <= 0.5f && bb.y <= 0.5f &&
           bb.x + bb.width >= W - 0.5f && bb.y + bb.height >= H - 0.5f;
  }
  return false;
}

// draw the visible virtual windows over the host, back to front
static void
composite_virtual_windows (vue_window host, renderer ren) {
  if (N(virtual_windows) == 0) return;
  float hx, hy, hw, hh;
  host_geometry (hx, hy, hw, hh);
  float d= host->density;
  SI px= ren->pixel;
  // the active tab first, then the other windows in their order
  array<vue_virtual_window_rep*> order;
  if (active_tab != NULL && active_tab->shown) order << active_tab;
  for (int i= 0; i < N(virtual_windows); i++)
    if (!virtual_windows[i]->tab) order << virtual_windows[i];
  for (int i= 0; i < N(order); i++) {
    vue_virtual_window_rep* v= order[i];
    if (!v->shown) continue;
    if (v->tab) v->fit_tab ();
    int X= (int) ((v->x - hx) * d), Y= (int) ((v->y - hy) * d);
    int W, H;
    v->layout_size (W, H);
    ren->set_origin (0, 0);
    if (v->decorated ()) {
      // (u: the pixels of a point of TeXmacs, with the interface scaling)
      float u= d * vue_interface_scale ();
      int T= (int) (title_bar_h * d), B= max (1, (int) u);
      int F= (int) (frame_w * d + 0.5f);
      // the corners are rounded as those of the menus (vue_widget.cpp: the
      // theme's radius by 1.5, in 2x pixels); the contents stay square,
      // the frame is wide enough to hold the curve
      float R= the_theme.radius * 1.5f / 2.0f * u;
      // a shadow, then a frame around the title bar and the contents, with
      // a line on both of its sides
      for (int k= 3; k >= 1; k--) {
        int s= k * B;
        ren->set_pencil (rgb_color (0, 0, 0, 22));
        fill_rounded (ren, X-F-B-s, Y-T-F-B-s+B, X+W+F+B+s, Y+H+F+B+s+B, R + s);
      }
      ren->set_pencil (theme_color (the_theme.border));
      fill_rounded (ren, X-F-B, Y-T-F-B, X+W+F+B, Y+H+F+B, R);
      ren->set_pencil (theme_color (the_theme.shade[2]));
      fill_rounded (ren, X-F, Y-T-F, X+W+F, Y+H+F, max (0.0f, R - B));
      ren->set_pencil (theme_color (the_theme.border));
      ren->fill ((X-B)*px, -(Y+H+B)*px, (X+W+B)*px, -Y*px);
      color tc= theme_color (the_theme.text);
      draw_band_text (ren, v->mod_name, WIDGET_STYLE_BOLD, tc,
                      (X + (int) (8*u))*px, -Y*px, -(Y-T)*px);
      // the close box: a cross, whatever the fonts have
      int c= (int) (7*u), cx= X + W - T/2, cy= Y - T/2;
      ren->set_pencil (pencil (tc, max (1, (int) u) * px));
      ren->line ((cx-c/2)*px, -(cy-c/2)*px, (cx+c/2)*px, -(cy+c/2)*px);
      ren->line ((cx-c/2)*px, -(cy+c/2)*px, (cx+c/2)*px, -(cy-c/2)*px);
    }
    ren->set_origin (X*px, -Y*px);
    ren->clip (0, -H*px, W*px, 0);
    if (!rounded_popup (v, W, H)) {
      ren->set_pencil (theme_color (the_theme.background));
      ren->fill (0, -H*px, W*px, 0);
    }
    {
      with_window frame (v);
      gt_frame_start (v);
      render_clay_commands (ren, &v->render_commands);
    }
    ren->unclip ();
    ren->set_origin (0, 0);
  }
}

// the pointer has left a window: no element of it is under the pointer any
// more (as for SDL_EVENT_WINDOW_MOUSE_LEAVE); a popup goes away
static void
pointer_left (vue_window w) {
  if (w == NULL) return;
  vue_virtual_window_rep* v= dynamic_cast<vue_virtual_window_rep*> (w);
  if (v != NULL && v->tooltip) return; // (see SDL_EVENT_WINDOW_MOUSE_LEAVE)
  if (v != NULL && v->popup) { v->set_visibility (false); return; }
  with_window frame (w);
  Clay_SetPointerState ((Clay_Vector2) { -1, -1 }, false);
  w->input.mouse_action= "move";
  w->input.mouse_time= texmacs_time ();
}

// A pointer event of the host (x, y: points in the host). Returns the
// window it is for, with x and y made relative to it, or NULL when the
// event was used here (a title bar). kind: 0 motion, 1 press, 2 release,
// 3 an event which only needs the window under the pointer (wheel, drop).
static vue_window
route_pointer (vue_window win, float& x, float& y, int kind) {
  if (!single_window_mode () || win == NULL || win != (vue_window) the_host)
    return win;
  float hx, hy, hw, hh;
  host_geometry (hx, hy, hw, hh);
  float sx= hx + x, sy= hy + y;
  if (resize_win != NULL && kind != 3) {
    if (kind == 0)
      resize_win->resize_from (resize_edges, resize_x0, resize_y0,
                               resize_w0, resize_h0,
                               sx - resize_px, sy - resize_py);
    else if (kind == 2) { resize_win= NULL; set_frame_cursor (0); }
    return NULL;
  }
  if (drag_win != NULL && kind != 3) {
    if (kind == 0) {
      drag_win->x= sx - drag_dx;
      drag_win->y= sy - drag_dy;
      drag_win->placed= true;
      drag_win->clamp ();
    }
    else if (kind == 2) drag_win= NULL;
    return NULL;
  }
  vue_virtual_window_rep* target= NULL;
  bool title= false;
  int  edges= 0; // on the frame of target (then title is true too)
  if (pointer_capture != NULL && kind != 3) target= pointer_capture;
  else if (!host_overlay_at (x, y)) {
    for (int i= N(virtual_windows) - 1; i >= 0; i--) {
      vue_virtual_window_rep* v= virtual_windows[i];
      if (!v->shown || v->tab || v->tooltip) continue; // (see under_tooltip)
      if (v->contains (sx, sy)) { target= v; break; }
      if (v->in_title_bar (sx, sy)) { target= v; title= true; break; }
      if ((edges= v->frame_edges (sx, sy)) != 0) { target= v; title= true; break; }
    }
    // under the floating windows: the active tab
    if (target == NULL && active_tab != NULL && active_tab->shown &&
        active_tab->contains (sx, sy)) target= active_tab;
  }
  if (kind == 1) {
    // a press outside the popups dismisses them, and reaches its target
    for (int i= N(virtual_windows) - 1; i >= 0; i--) {
      vue_virtual_window_rep* v= virtual_windows[i];
      if (v->shown && v->popup && !v->tooltip && v != target)
        v->set_visibility (false);
    }
    if (target != NULL) {
      if (!target->tab) target->raise ();
      if (target->decorated () || target->tab) focus_virtual (target);
    }
    else focus_virtual (NULL);
    if (edges != 0) {
      resize_win= target;
      resize_edges= edges;
      resize_px= sx; resize_py= sy;
      resize_x0= target->x; resize_y0= target->y;
      resize_w0= target->w; resize_h0= target->h;
      return NULL;
    }
    if (title) {
      if (sx >= target->x + target->w - title_bar_h) target->destroy_event ();
      else {
        drag_win= target;
        drag_dx= sx - target->x;
        drag_dy= sy - target->y;
      }
      return NULL;
    }
    pointer_capture= target;
  }
  else if (kind == 2) pointer_capture= NULL;
  if (kind != 3) {
    vue_window now= (target != NULL && !title) ? (vue_window) target : win;
    if (now != pointer_hover) {
      vue_window old= pointer_hover;
      pointer_hover= now;
      if (old != NULL) pointer_left (old);
    }
  }
  if (kind == 0) set_frame_cursor (edges);
  if (title) return NULL;
  if (target == NULL) return win;
  x= sx - target->x;
  y= sy - target->y;
  return target;
}

// the window which gets the keys of the host
static vue_window
route_keys (vue_window win) {
  if (single_window_mode () && win != NULL && win == (vue_window) the_host &&
      focused_virtual != NULL && focused_virtual->shown)
    return focused_virtual;
  return win;
}

void*
vue_shown_in (vue_window win, float& dx, float& dy) {
  dx= dy= 0;
  if (win == NULL) return NULL;
  if (win->platform_window () != NULL) return win->platform_window ();
  vue_virtual_window_rep* v= dynamic_cast<vue_virtual_window_rep*> (win);
  if (v == NULL || !v->shown || the_host == NULL) return NULL;
  float hx, hy, hw, hh;
  host_geometry (hx, hy, hw, hh);
  dx= v->x - hx; dy= v->y - hy;
  return the_host->platform_window ();
}

// the tab of the window widget w of TeXmacs, if any
static vue_virtual_window_rep*
find_tab_of (widget w) {
  for (int i= 0; i < N(tabs); i++)
    if (abstract (tabs[i]->content) == w) return tabs[i];
  return NULL;
}

// the tab with the id id, if any
static vue_virtual_window_rep*
find_tab (int id) {
  for (int i= 0; i < N(tabs); i++)
    if (tabs[i]->id == id) return tabs[i];
  return NULL;
}

#ifdef __EMSCRIPTEN__
// The frame of the page (misc/wasm/frame.js) shows the tabs: it is told of
// them once per frame when they changed (frame_sync), and asks to show,
// close or open one (vue_web_activate_tab, vue_web_close_tab,
// vue_web_new_tab)

EM_JS (void, vue_web_frame_update, (const char* json), {
  if (typeof tmFrame !== 'undefined') tmFrame.update (JSON.parse (UTF8ToString (json)));
});

EM_JS (void, vue_web_frame_info, (const char* json), {
  if (typeof tmFrame !== 'undefined') tmFrame.info (JSON.parse (UTF8ToString (json)));
});

// a string of TeXmacs in JSON
static string
frame_json_string (string s) {
  string u= cork_to_utf8 (s), r= "\"";
  for (int i= 0; i < N(u); i++) {
    char c= u[i];
    if (c == '"' || c == '\\') { r << '\\'; r << c; }
    else if ((unsigned char) c < 0x20) r << ' ';
    else r << c;
  }
  return r * "\"";
}

static void
frame_sync () {
  if (!frame_dirty) return;
  frame_dirty= false;
  string j= "{\"tabs\":[";
  bool first= true;
  for (int i= 0; i < N(tabs); i++) {
    vue_virtual_window_rep* t= tabs[i];
    if (!t->shown) continue;
    if (!first) j << ",";
    first= false;
    j << "{\"id\":" << as_string (t->id)
      << ",\"title\":" << frame_json_string (t->the_name)
      << ",\"modified\":" << (t->modified ? "true" : "false")
      << ",\"active\":" << (t == active_tab ? "true" : "false") << "}";
  }
  j << "]}";
  c_string cj (j);
  vue_web_frame_update (cj);
}

extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_activate_tab (int id) {
  vue_virtual_window_rep* t= find_tab (id);
  if (t != NULL && t->shown) activate_tab (t);
  gui_needs_relayout= true;
}

extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_close_tab (int id) {
  vue_virtual_window_rep* t= find_tab (id);
  if (t == NULL) return;
  // as the close box of a window: TeXmacs asks to save what is not saved
  try {
    if (t != active_tab) activate_tab (t);
    t->destroy_event ();
  }
  catch (string msg) { handle_exceptions (); } // (see loop_iteration)
  gui_needs_relayout= true;
}

// the + of the tabs: a new window, whatever the buffer management (with
// "separate", new-document* makes a new buffer in the current window)
extern bool gui_needs_update; // below: the loop has work to do

extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_new_tab () {
  exec_delayed (scheme_cmd ("(open-window)"));
  gui_needs_update= true;
}

// a tab dragged to another place among the tabs shown (frame.js): the
// order of the tabs is the one of the page, and the one in which a closed
// tab gives its place to its neighbour (destroy_event)
extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_move_tab (int id, int to) {
  vue_virtual_window_rep* t= find_tab (id);
  if (t == NULL) return;
  array<vue_virtual_window_rep*> shown, hidden, r;
  for (int i= 0; i < N(tabs); i++)
    if (tabs[i] != t) {
      if (tabs[i]->shown) shown << tabs[i];
      else hidden << tabs[i];
    }
  to= max (0, min (to, N(shown)));
  for (int i= 0; i < N(shown); i++) {
    if (i == to) r << t;
    r << shown[i];
  }
  if (to == N(shown)) r << t;
  r << hidden;
  tabs= r;
  frame_dirty= true;
  gui_needs_update= true;
}
#else
static void frame_sync () {}
#endif


// the windows are drawn by the GPU, and the editors keep their backing
// stores as textures
bool
vue_gpu_windows () {
  // NOTE: OpenGL is probed once, before the first window is made
  vue_gpu_prepare ();
  return vue_gpu_enabled ();
}

//******************************************************************************
// entrypoints for top-level windows

// the host of single-window mode: an SDL window with nothing of its own
// (a glue, over which the tabs are drawn), outside the ids of the windows
// of TeXmacs (the scripted tests address those by id)
static void
make_host () {
  int saved= vue_window_rep::serial;
  vue_widget empty= concrete (glue_widget (true, true, 0, 0));
  if (vue_gpu_windows ())
    the_host= tm_new<vue_sdl_gpu_window_rep> (empty, "TeXmacs", false);
  else the_host= tm_new<vue_sdl_mupdf_window_rep> (empty, "TeXmacs", false);
  vue_window_rep::serial= saved;
  id_to_window->reset (the_host->id);
  the_host->id= 1000000;
  id_to_window (the_host->id)= the_host;
  set_identifier (abstract (empty), the_host->id);
  if (last_created_window == (vue_window) the_host) last_created_window= NULL;
  the_host->ready_to_show= true;
  the_host->set_visibility (true);
}

vue_window
plain_window (vue_widget wwid, string name, bool popup, bool document,
              bool tooltip) {
  bool activate= !next_window_without_focus;
  next_window_without_focus= false;
  vue_window v= NULL;
  // headless: the windows are virtual as well, with no host to be drawn in
  if (is_headless ())
    v= tm_new<vue_virtual_window_rep> (wwid, name, popup, false);
  else if (single_window_mode ()) {
    if (the_host == NULL) make_host ();
    v= tm_new<vue_virtual_window_rep> (wwid, name, popup, document && !popup);
  }
  if (v != NULL) { v->tooltip= tooltip; return v; }
  making_dialog= !document && !popup;
  making_tooltip= popup && tooltip;
  vue_sdl_base_window_rep* w;
  if (vue_gpu_windows ()) w= tm_new<vue_sdl_gpu_window_rep> (wwid, name, popup);
  else w= tm_new<vue_sdl_mupdf_window_rep> (wwid, name, popup);
  making_dialog= false;
  making_tooltip= false;
  w->tooltip= tooltip;
  w->document= document && !popup;
  w->activate= activate;
  w->passive= !activate;
  if (w->document) last_document_sdl= w->sdl_win;
  return w;
}

//******************************************************************************
// vue_gui

/******************************************************************************
* Main routines
******************************************************************************/

bool char_clip= true;

void initialize_keyboard ();
extern Uint32 vue_dialog_event; // the results of the file dialogs (below)
static Uint32 vue_file_watch_event= 0; // a file changed on disk

static void
vue_file_watch_wakeup () {
  // (any thread: no TeXmacs object here)
  SDL_Event ev;
  SDL_zero (ev);
  ev.type= vue_file_watch_event;
  SDL_PushEvent (&ev);
}

#if defined(__EMSCRIPTEN__)
// The functions of Scheme for the page (web-files, web-javascript...), on
// the interface of the Scheme interpreters (tmscm), for S7, femtolisp,
// guile_cpp and Chez
#include "Scheme/object.hpp"

// (web-files): the panel of the files of the page (misc/wasm/files.js)
static tmscm
web_files_tm () {
  emscripten_run_script ("tmFiles.browse ()");
  return TMSCM_UNSPECIFIED;
}

EM_JS (void, vue_web_open_pdf, (const char* path, const char* name), {
  if (typeof tmPrint !== 'undefined')
    tmPrint.open (UTF8ToString (path), UTF8ToString (name));
});

// (web-open-pdf path name): the PDF at path (in the file system of the
// page) in a tab of the browser, for printing (misc/wasm/print.js); name
// is that of its download
static tmscm
web_open_pdf_tm (tmscm path, tmscm name) {
  TMSCM_ASSERT (tmscm_is_string (path), path, TMSCM_ARG1, "web-open-pdf");
  TMSCM_ASSERT (tmscm_is_string (name), name, TMSCM_ARG2, "web-open-pdf");
  c_string p (tmscm_to_string (path));
  c_string n (tmscm_to_string (name));
  vue_web_open_pdf (p, n);
  return TMSCM_UNSPECIFIED;
}

EM_JS (void, vue_web_open_external, (const char* target, int file, const char* name), {
  if (typeof tmPrint !== 'undefined')
    tmPrint.external (UTF8ToString (target), !!file, UTF8ToString (name));
});

// (web-open-external target file? name): a link which TeXmacs leaves to the
// system (load-external in tm-files.scm), in the browser: a page of the web
// or a mail address (file? false), or a file of the page, in the viewer of
// the browser or downloaded under name (misc/wasm/print.js)
static tmscm
web_open_external_tm (tmscm target, tmscm file, tmscm name) {
  TMSCM_ASSERT (tmscm_is_string (target), target, TMSCM_ARG1, "web-open-external");
  TMSCM_ASSERT (tmscm_is_string (name), name, TMSCM_ARG3, "web-open-external");
  c_string t (tmscm_to_string (target));
  c_string n (tmscm_to_string (name));
  vue_web_open_external (t, tmscm_to_bool (file) ? 1 : 0, n);
  return TMSCM_UNSPECIFIED;
}

EM_JS (void, vue_web_paste_dialog, (const char* choices, int chosen), {
  if (typeof tmClipboard !== 'undefined')
    tmClipboard.fromBrowser (UTF8ToString (choices), chosen);
});

// (web-javascript code): the JavaScript of the page, evaluated in its global
// scope (plugins/javascript, my-init-javascript.js); its value as a string
// (a string as it is, undefined as "", the rest as JSON or as String gives
// it; an exception as "Error: ...")
EM_JS_DEPS (vue_web_javascript, "$stringToNewUTF8,$UTF8ToString");
EM_JS (char*, vue_web_javascript, (const char* code), {
  var r;
  try {
    var v = (0, eval) (UTF8ToString (code));
    if (v === undefined) r = '';
    else if (typeof v === 'string') r = v;
    else {
      try { r = JSON.stringify (v); } catch (e) { r = undefined; }
      if (r === undefined) r = String (v);
    }
  }
  catch (e) { r = 'Error: ' + (e && e.message ? e.message : e); }
  return stringToNewUTF8 (r);
});

static tmscm
web_javascript_tm (tmscm a) {
  TMSCM_ASSERT (tmscm_is_string (a), a, TMSCM_ARG1, "web-javascript");
  // (code, whose newlines and tabs stay newlines and tabs: #439)
  c_string code (cork_text_to_utf8 (tmscm_to_string (a)));
  char* r= vue_web_javascript (code);
  string res= utf8_to_cork (string (r));
  free (r);
  // (a string of TeXmacs, with its length: a backquote is the character 0
  // of Cork, as in the descriptions of the models of OpenRouter)
  return string_to_tmscm (res);
}

// (web-paste-dialog choices chosen): Edit > Paste from browser, the dialog
// of the page which gets the clipboard of the browser (a menu has no paste
// event), and then runs the Scheme command which pastes it in the format
// chosen there (misc/wasm/clipboard.js). choices: one format a line, its
// name and its command separated by a tab, in UTF-8; chosen: the one
// selected at first
static tmscm
web_paste_dialog_tm (tmscm choices, tmscm n) {
  TMSCM_ASSERT (tmscm_is_string (choices), choices, TMSCM_ARG1, "web-paste-dialog");
  c_string c (tmscm_to_string (choices));
  vue_web_paste_dialog (c, tmscm_is_int (n) ? tmscm_to_int (n) : 0);
  return TMSCM_UNSPECIFIED;
}
#endif

// The pixel density of the primary display (0 if unknown), and the factor
// of its points (display_points, see points_factor) taken from it: at the
// start and when the displays change. The density of the desktop mode,
// not the content scale, which macOS reports as 1 while drawing at 2
// pixels per point; TEXMACS_VUE_DENSITY forces it (see update_density)
static float
update_display_points () {
  float density= 0.0f;
  const SDL_DisplayMode* mode= SDL_GetDesktopDisplayMode (SDL_GetPrimaryDisplay ());
  if (mode != NULL) density= mode->pixel_density;
  static string forced= get_env ("TEXMACS_VUE_DENSITY");
  if (N(forced) > 0 && is_double (forced)) density= (float) as_double (forced);
  if (density > 0.0f) display_points= points_factor (density);
  return density;
}

#ifdef OS_MACOS
static bool wheel_watch (void* userdata, SDL_Event* event);
#endif

void gui_open (int& argc, char** argv) {
  // start the gui
#if defined(__EMSCRIPTEN__) && defined(USE_CHEZ)
  // Chez: defined once the heap is built (chez_tm.hpp), after gui_open
  chez_install_procedure ("web-files", (void*) web_files_tm, 0);
  chez_install_procedure ("web-open-pdf", (void*) web_open_pdf_tm, 2);
  chez_install_procedure ("web-open-external", (void*) web_open_external_tm, 3);
  chez_install_procedure ("web-javascript", (void*) web_javascript_tm, 1);
  chez_install_procedure ("web-paste-dialog", (void*) web_paste_dialog_tm, 2);
#elif defined(__EMSCRIPTEN__)
  tmscm_install_procedure ("web-files", web_files_tm, 0, 0, 0);
  tmscm_install_procedure ("web-open-pdf", web_open_pdf_tm, 2, 0, 0);
  tmscm_install_procedure ("web-open-external", web_open_external_tm, 3, 0, 0);
  tmscm_install_procedure ("web-javascript", web_javascript_tm, 1, 0, 0);
  tmscm_install_procedure ("web-paste-dialog", web_paste_dialog_tm, 2, 0, 0);
#endif
#ifdef __EMSCRIPTEN__
  {
    // what the frame of the page says about the application: the versions
    // of the program and of the software it is made of, as they are (SDL
    // tells the one linked, the others are those of their headers)
    int sv= SDL_GetVersion ();
    string sdl= as_string (SDL_VERSIONNUM_MAJOR (sv)) * "." *
                as_string (SDL_VERSIONNUM_MINOR (sv)) * "." *
                as_string (SDL_VERSIONNUM_MICRO (sv));
    string ems= as_string (__EMSCRIPTEN_major__) * "." *
                as_string (__EMSCRIPTEN_minor__) * "." *
                as_string (__EMSCRIPTEN_tiny__);
    string info= "{\"version\":\"" TEXMACS_VERSION "\",\"built\":\"" __DATE__
                 "\",\"mupdf\":\"" FZ_VERSION "\",\"sdl\":\"" * sdl *
                 "\",\"emscripten\":\"" * ems * "\"";
#ifdef USE_S7
    info << ",\"scheme\":\"S7\",\"s7\":\"" S7_VERSION "\",\"s7date\":\"" S7_DATE "\"";
#endif
#ifdef USE_GUILE_CPP
    info << ",\"scheme\":\"guile_cpp\"";
#endif
#ifdef USE_CHEZ
    info << ",\"scheme\":\"Chez\"";
#endif
#ifdef USE_THORVG
    // the GPU renderer (vue_gpu.cpp): whether the page draws with it is
    // for the page to say (WebGL2, ?gpu=0)
    info << ",\"thorvg\":\"" << as_string (TVG_VERSION_MAJOR) << "."
         << as_string (TVG_VERSION_MINOR) << "." << as_string (TVG_VERSION_MICRO) << "\"";
#endif
    info << "}";
    c_string ci (info);
    vue_web_frame_info (ci);
  }
#endif
  
  // headless (-headless): no display is opened at all, which is what makes
  // the browser build testable under node (see docs/wasm/README.md)
  if (is_headless ()) {
    initialize_colors ();
    initialize_keyboard ();
    return;
  }
  // trackpads: macOS itself generates the momentum events of a gesture
  // (SDL drops them by default), see the kinetic scrolling notes below
  SDL_SetHint (SDL_HINT_MAC_SCROLL_MOMENTUM, "1");
  SDL_SetMainReady (); // TeXmacs has its own main (no SDL_main.h)
  if (!SDL_Init (SDL_INIT_VIDEO)) { // no audio backend is needed
    SDL_Log ("Unable to initialize SDL: %s", SDL_GetError ());
    exit (-1);
  }
#ifdef OS_MACOS
  // which wheel events come from a trackpad (see wheel_event_qt): from
  // SDL_Init on, so that no wheel event is queued without its NSEvent
  vue_mac_wheel_monitor ();
  SDL_AddEventWatch (&wheel_watch, NULL);
#endif
  // the shaders of the GPU renderer (Metal), compiled while TeXmacs boots
  vue_gpu_warm_up ();

#ifdef VUE_SDL_RENDERER
  if (!TTF_Init()) {
    exit (-1);
  }
#endif

  SDL_SetHint (SDL_HINT_MOUSE_FOCUS_CLICKTHROUGH, "1");
  vue_dialog_event= SDL_RegisterEvents (1); // results of the file dialogs
  // the files changed on disk (file_watch.hpp): the thread of the watch of
  // the system pushes an event (SDL_PushEvent may be called from any
  // thread), which the main loop dispatches
  vue_file_watch_event= SDL_RegisterEvents (1);
  if (vue_file_watch_event != 0) set_file_watch_wakeup (vue_file_watch_wakeup);
  
  // The layout works in device pixels (SDL_GetWindowSizeInPixels) while
  // the pointer comes in points: the factor between them is the pixel
  // density of the display. It was hardcoded to 2, so on a display without
  // HiDPI every pointer position was doubled and nothing could be hit.
  // The density is a property of each window (update_density, from the
  // display it is on), made current while that window is laid out or
  // drawn (with_window, in vue_gui.hpp); the factor set here, from the
  // primary display, is only the one in force outside of any window.
  {
    float density= update_display_points ();
    // the renderer wants an integer (rounded as in vue_scaling)
    int factor= max (1, (int) (density + 0.5f));
    if (density <= 0.0f) factor= 2; // unknown: the previous default
    primary_factor= factor;
    factor= vue_drawing_factor ((float) factor); // the interface scaling
    set_retina_factor (factor);
    if (DEBUG_VUE || factor != 2)
      SDL_Log ("display pixel density %.2f: drawing at %dx", density, factor);
  }
  initialize_colors ();
  // the interface theme follows the "gui theme" preference, whose
  // "default" means the appearance of the system
  set_vue_theme (get_preference ("gui theme", "default"));
  initialize_keyboard ();
}

extern bool vue_commands_open;

void gui_close () {
  // cleanly close the gui; the widgets let go from now on queue no command
  // in cmd_list (their drop commands, #776), which is not run again
  vue_commands_open= false;
  set_file_watch_wakeup (NULL); // (no event pushed once SDL quits)
  retire_windows (true);
  if (!is_headless ()) SDL_Quit();
}

void gui_root_extents (SI& width, SI& height)
{
  // in single-window mode the windows live on the host
  if (single_window_mode () && the_host != NULL) {
    int w, h;
    SDL_GetWindowSize (the_host->sdl_win, &w, &h);
    width= tm_length (w);
    height= tm_length (h);
    return;
  }
  // get the screen size
  SDL_Rect r;
  if (SDL_GetDisplayBounds (SDL_GetPrimaryDisplay (), &r)) {
    width= tm_length (r.w);
    height= tm_length (r.h);
    //cout << "SCREEN:" << screen_width << "," << screen_height << LF;
  } else {
    // headless or SDL trouble: pretend a common screen instead of leaving
    // the sizes undefined
    static bool reported= false;
    if (!reported) SDL_Log ("SDL_GetDisplayBounds failed: %s", SDL_GetError ());
    reported= true;
    width= 1440 * PIXEL;
    height= 900 * PIXEL;
  }
}

void gui_maximal_extents (SI& width, SI& height) {
  // get the maximal size of a window (can be larger than the screen size)
  gui_root_extents (width, height);
}

void gui_refresh () {
  // update and redraw all windows (e.g. on a change of output language);
  // the theme is re-read here too, so that a preference which is applied
  // through this path takes effect without a restart
  set_vue_theme (get_preference ("gui theme", "default"));
  gui_needs_relayout= true;
  vue_simple_widget_rep::invalidate_all_editors ();
}

string gui_version () {
  // retrieve the type of GUI that is being used
  return "vue";
}

/******************************************************************************
* Hack for getting the remote time
******************************************************************************/

static bool   time_initialized= false;
static time_t time_difference= 0;

static void
synchronize_time (Uint32 t) {
  if (time_initialized && time_difference == 0) return;
  time_t d= texmacs_time () - ((time_t) t);
  if (time_initialized) {
    if (d < time_difference)
      time_difference= d;
  }
  else {
    time_initialized= true;
    time_difference= d;
  }
  if (-1000 <= time_difference && time_difference <= 1000)
    time_difference= 0;
}

static time_t
remote_time (Uint32 t) {
  return ((time_t) t) + time_difference;
}

/******************************************************************************
* Event loop
******************************************************************************/

static void (*the_interpose_handler) (void)= NULL;

///////// Gui state

static int  kbd_count= 0;
static bool request_partial_redraw= false;
static bool interrupted= false;
static time_t interrupt_time=0;
// the text which the last key delivered as a key types as well (a digit of
// the keypad, the space of shift+space): SDL sends it in a text event,
// which must not type it a second time (see SDL_EVENT_TEXT_INPUT)
static string   kbd_echo;
static uint64_t kbd_echo_stamp= 0;

// F1 toggles the Clay debug view of a window only in debug mode (-debug-qt)
// or with TEXMACS_VUE_CLAY_DEBUG set; otherwise it is a key of TeXmacs
static bool
clay_debug_key () {
  static int env= -1;
  if (env < 0) env= (N(get_env ("TEXMACS_VUE_CLAY_DEBUG")) > 0) ? 1 : 0;
  return env == 1 || DEBUG_VUE;
}

hashmap<int,string> lower_key;
hashmap<int,string> upper_key;

/////////

void gui_interpose (void (*f) (void)) {
  // specify an interpose routine for the main loop
  the_interpose_handler= f;
}

int number_of_servers (); // in texmacs_server.hpp

void sdl_log_event (const SDL_Event *event);
static string lookup_key (SDL_Scancode scancode, SDL_Keymod mod,
                          bool* produces_text= NULL, string* echo= NULL);
static string cork_key (string r);
static string print_modifiers (SDL_Keymod mod);
static string print_key_info ( SDL_KeyboardEvent *key );

void process_event (SDL_Event *event);
void close_help_balloon ();
void dismiss_wait_indicator ();
bool dismiss_finished_wait (); // below: the operation which waited is over

// The payloads of the drops, read back by call_drop_event (edit_mouse.cpp)
// through the ticket carried by the "drop" mouse action.
hashmap<int, tree> payloads;
static int  drop_serial= 0;
static tree drop_doc (CONCAT);
// a drop of a script ("drop x y text:..."): the pasteboard of the system,
// which keeps the last drag, is not read for it
static bool drop_scripted= false;
// the text of the drop was read whole from the pasteboard of the drag: the
// lines which SDL gives one by one are left out
static bool drop_text_taken= false;


// the width and height of a dropped image as a pretty TeXmacs length
// (the policy of qt_pretty_image_size: a wide image fills the line)
static void
vue_pretty_image_size (int ww, int hh, string& w, string& h) {
  SI pt= get_current_editor () -> as_length ("1pt");
  SI par= get_current_editor () -> as_length ("1par");
  if (ww <= 0 || hh <= 0 || ww * pt > par) { w= "1par"; h= ""; }
  else { w= as_string (ww) * "pt"; h= as_string (hh) * "pt"; }
}

static void
vue_pretty_image_size (url image, string& w, string& h) {
  w= ""; h= "";
  string ext= locase_all (suffix (image));
  if (ext == "pdf" || ext == "ps" || ext == "eps") return; // sized by the box
  picture pic= load_picture (image, -1, -1, tree (""), PIXEL);
  if (is_nil (pic)) return;
  vue_pretty_image_size (pic->get_width (), pic->get_height (), w, h);
}
struct vue_dialog_result;
static void vue_dialog_finish (vue_dialog_result* res, char* file, int code);
extern Uint32 vue_dialog_event;
void process_messages ();
void process_layout ();
void process_redraw ();

bool gui_wait=  false;

// ms: the editors are repainted at least this often while the events keep
// coming (see the main loop)
static const time_t vue_repaint_dt= 16;

/******************************************************************************
* Scrolling with the wheel
*
* A trackpad drags the view: its events carry the displacement of the
* fingers and are applied at once, so the page follows them exactly. A
* mouse wheel does not drag anything, it asks for a fixed distance: that
* distance is not jumped but travelled over the next few frames (decaying
* with the time constant wheel_smooth_tau), which is what the native
* applications do and what makes a notch read as a movement rather than as
* a cut. Several notches add up, so a wheel which is spun scrolls
* continuously and comes to rest shortly after the last notch.
*
* Telling the two apart: SDL does not report which device sent an event
* (hasPreciseScrollingDeltas is lost on the way), only the deltas, in
* "lines". A trackpad gives a tenth of the displacement of the fingers in
* points, hence wheel_precise_step, and its deltas are fractional; a notch
* is one whole unit (on Linux a unit of a trackpad is taken as a notch, as
* in the Qt port, see wheel_units_are_notches). Whole deltas are therefore
* ambiguous, and the first
* event of a stream may be taken for a notch when it opens a fast swipe:
* the next event settles it, by its fraction or by following within
* wheel_burst_dt, and since a notch is travelled and not jumped the excess
* can still be taken back (wheel_over_x/y) before it has all been applied.
*
* A trackpad has no phase either, so we cannot tell fingers which pause
* from fingers which are lifted. On macOS the system computes the momentum
* itself and, with SDL_HINT_MAC_SCROLL_MOMENTUM, sends it as a stream of
* wheel events after the fingers are lifted: the view follows the fingers
* while they are down and the glide of the system after. Elsewhere (but on
* Linux, where the view stops with the fingers as in the Qt port, see
* wheel_glides) the speed of the fingers is estimated from the events and,
* when they stop above wheel_launch_speed, the view goes on with that
* velocity, decaying exponentially with the time constant wheel_tau.
*
* All of the above now holds in a browser only. On macOS, Linux and Windows
* the wheel scrolls as in the Qt port (wheel_like_qt, wheel_event_qt,
* issue #971): a notch was travelled over 45 ms, and notches which came
* fast were taken for a trackpad (#373), which made the wheel feel sluggish
* beside the Qt port. Each event scrolls at once what QScrollBar scrolls in
* the Qt port (wheel_steps.hpp), for the angle delta which Qt would have:
* on macOS from the NSEvent behind the event (vue_mac.mm), a mouse wheel
* 120 an event and a trackpad twice its scrolling delta in points; on Linux
* and Windows 120 times the delta of SDL, whose unit is a notch there as
* for Qt (qt_wheel_unit_angle), for wheels and touchpads alike, since Qt
* does not tell them apart for scrolling either. No travel, no glide, no
* timing.
******************************************************************************/

static const double wheel_tau= 350.0;          // ms: the glide of a trackpad
static const double wheel_smooth_tau= 45.0;    // ms: the travel of a notch
static const double wheel_launch_speed= 1.0;   // device pixels per ms
static const double wheel_stop_speed= 0.02;    // device pixels per ms: a third
                                               // of a pixel per frame
static const time_t wheel_stream_dt= 30;       // ms: the events have stopped
static const time_t wheel_slow_dt= 200;        // ms: the wheel is turned slowly
static const time_t wheel_burst_dt= 16;        // ms: too soon for a second notch
// SDL reports the deltas in "lines": on macOS a trackpad (precise deltas)
// gives a tenth of the finger's displacement in points, so 10 points per
// unit make the page follow the finger exactly, as a dragged scroll bar
// follows the pointer; a notch of a mouse wheel is one unit and scrolls
// about six lines. On Linux a unit of a trackpad scrolls a notch instead
// (wheel_units_are_notches)
// In the browser SDL gives the displacement in pixels of the page (points)
// divided by 100: with 10 points per unit the page moved a tenth of the
// fingers, and felt viscous
#ifdef __EMSCRIPTEN__
static const double wheel_precise_step= 100.0; // points per unit
#else
static const double wheel_precise_step= 10.0;  // points per unit
#endif
static const double wheel_notch_step= 80.0;    // points per notch (macOS)

// the distance of a notch: on macOS a fixed one, elsewhere that of the Qt
// port (issue #391), where a notch scrolls three lines (the default of
// QApplication::wheelScrollLines) of a sixteenth of the height of the view
// plus a pixel (the single step of QTMScrollView); the height of the view
// is taken as the one of the window less its bars
static double
wheel_notch_step_of (vue_window win) {
#if defined(OS_MACOS) || defined(__EMSCRIPTEN__)
  (void) win;
  return wheel_notch_step;
#else
  SI w, h;
  win->get_size (w, h);
  double view= max (100.0, ((double) h) / PIXEL - 120.0);
  return 3.0 * (floor (view / 16.0) + 1.0);
#endif
}

#if !defined(OS_MACOS) && !defined(__EMSCRIPTEN__) && !defined(_WIN32)
// is the video driver of SDL the one of X11 (also under XWayland)? Its
// timestamps need care (wheel_stamp_of_x)
static bool
wheel_x11 () {
  static int x11= -1;
  if (x11 < 0) {
    const char* d= SDL_GetCurrentVideoDriver ();
    x11= (d != NULL && strcmp (d, "x11") == 0) ? 1 : 0;
  }
  return x11 == 1;
}
#endif

// is a unit of a trackpad a notch? On Linux SDL gives a trackpad in units of
// ten pixels of the fingers (fifteen with xf86-input-libinput), under X11
// (XInput2, the scroll increment of the device) as under Wayland (the axis
// divided by 10), and Qt takes such a unit as a notch (120ths of an angle),
// which the Qt port scrolls: 10 points a unit, which follow the fingers,
// made the trackpad of Vue 5 to 25 times slower than in the Qt port (issue
// #459). Not on macOS or in a browser, where the units are a tenth of the
// fingers in points and the page follows them; nor, for now, on Windows,
// where SDL gives notches (WHEEL_DELTA) and the trackpad was not measured.
// An editor which captures the wheel (graphics) still gets the fingers
// (push_wheel), as the Qt port does on Wayland and macOS with the pixels
// of the event (under X11 Qt gives no pixels for these increments)
static bool
wheel_units_are_notches () {
#if defined(OS_MACOS) || defined(__EMSCRIPTEN__) || defined(_WIN32)
  return false;
#else
  static int notches= -1;
  if (notches < 0) {
    const char* d= SDL_GetCurrentVideoDriver ();
    notches= (d != NULL && (strcmp (d, "x11") == 0 ||
                            strcmp (d, "wayland") == 0)) ? 1 : 0;
  }
  return notches == 1;
#endif
}

// the distance of a unit of fractional deltas (a trackpad): a notch where
// the units are notches (see above)
static double
wheel_precise_step_of (vue_window win) {
  if (wheel_units_are_notches ()) return wheel_notch_step_of (win);
  return wheel_precise_step;
}

// a whole number of eighths: the deltas of a wheel with fine steps (Wayland
// gives the wheel in 120ths of a notch, mostly by 15), not of a trackpad.
// Not on macOS, where SDL gives the trackpad in lines and a wheel by notches
static bool
wheel_in_eighths (double d) {
#if defined(OS_MACOS) || defined(__EMSCRIPTEN__)
  (void) d;
  return false;
#else
  double e= d * 8.0;
  return fabs (e - floor (e + 0.5)) < 1e-4;
#endif
}
// does the system glide after the fingers are lifted (see above)? macOS
// does, also in a browser, which passes its momentum on as wheel events
#if defined(__EMSCRIPTEN__)
static bool
wheel_system_momentum_of () {
  static bool mac= (get_env ("TEXMACS_WEB_PLATFORM") == "macos");
  return mac;
}
#define wheel_system_momentum (wheel_system_momentum_of ())
#elif defined(OS_MACOS)
static const bool wheel_system_momentum= true; // the system glides for us
#else
static const bool wheel_system_momentum= false;
#endif

// does a whole step which follows the first one of a stream within
// wheel_burst_dt come from a trackpad (see above)? On the Mac, where a fast
// swipe of a trackpad may open with whole steps; elsewhere the steps of a
// trackpad have fractions, and whole steps which come fast are a wheel
// spun fast (taken for a trackpad, a notch scrolled 10 points instead of
// 80 on Linux, issue #373)
#if defined(__EMSCRIPTEN__)
#define wheel_bursts_are_swipes (wheel_system_momentum_of ())
#elif defined(OS_MACOS)
static const bool wheel_bursts_are_swipes= true;
#else
static const bool wheel_bursts_are_swipes= false;
#endif

// does the wheel scroll as in the Qt port (see above)?
#if !defined(__EMSCRIPTEN__)
static const bool wheel_like_qt= true;
#else
static const bool wheel_like_qt= false;
#endif

#if !defined(OS_MACOS) && !defined(__EMSCRIPTEN__)
// is the video driver of SDL the one of X11? (Qt truncates the angle delta
// there, see qt_wheel_unit_angle)
static bool
wheel_x11_driver () {
#if defined(_WIN32)
  return false;
#else
  return wheel_x11 ();
#endif
}
#endif

#if !defined(OS_MACOS) && !defined(__EMSCRIPTEN__) && !defined(_WIN32)
// QApplication::wheelScrollLines on Linux: 3, but in a session of Plasma
// 5 or later, where Qt takes the theme of KDE (QKdeTheme, created when
// detectDesktopEnvironment of qdesktopunixservices.cpp says KDE and
// KDE_SESSION_VERSION is at least 5, qgenericunixthemes.cpp), the setting
// WheelScrollLines of the group [KDE] of kdeglobals, in the first of the
// configuration folders (XDG_CONFIG_HOME, ~/.config, then those of
// XDG_CONFIG_DIRS, /etc/xdg) which has it. Read once: Qt reads it when its
// theme is made and does not follow a change of it alone. Not done: the
// prefixes of KDE 4 (KDEHOME...), and the DesktopNames of a session given
// by the path of its .desktop file in DESKTOP_SESSION. A value of 0 or
// which is no number is skipped (the next file, else 3), where Qt would
// scroll nothing; at most 1000 lines. Simpler than QSettings too: the
// first WheelScrollLines of the group counts (Qt takes the last), and a
// value in quotes or followed by a ';' comment is no number here (it is
// skipped); "+5" is 5, as for Qt

// the value of WheelScrollLines in the group [KDE] of a file, or -1
static int
kde_wheel_lines_in (const string& file) {
  c_string f (file);
  FILE* in= fopen (f, "r");
  if (in == NULL) return -1;
  char* buf= NULL;
  size_t cap= 0;
  bool kde= false, first= true;
  int r= -1;
  // whole lines, however long (getline)
  while (getline (&buf, &cap, in) >= 0) {
    string line (buf);
    // (a byte order mark of UTF-8 at the start of the file)
    if (first && N(line) >= 3 && line (0, 3) == "\xEF\xBB\xBF")
      line= line (3, N(line));
    first= false;
    line= trim_spaces (line);
    if (N(line) > 0 && line[0] == '[') {
      // the group is the text up to the first ']', as QSettings reads it:
      // [KDE][$i] (a group locked by the kiosk) is [KDE]
      int close= search_forwards ("]", line);
      kde= close > 0 && trim_spaces (line (1, close)) == "KDE";
      continue;
    }
    if (!kde) continue;
    int eq= search_forwards ("=", line);
    if (eq < 0 || trim_spaces (line (0, eq)) != "WheelScrollLines") continue;
    c_string v (trim_spaces (line (eq + 1, N(line))));
    char* end= NULL;
    long n= strtol (v, &end, 10);
    if (end != NULL && *end == '\0' && end != (char*) v && n >= 1)
      r= (int) min (n, 1000L);
    break;
  }
  free (buf);
  fclose (in);
  return r;
}

// is the session one of KDE, as detectDesktopEnvironment of Qt sees it?
static bool
wheel_kde_session () {
  string desk= get_env ("XDG_CURRENT_DESKTOP");
  if (desk != "") return upcase_all (desk) == "KDE";
  if (get_env ("KDE_FULL_SESSION") != "") return true;
  if (get_env ("GNOME_DESKTOP_SESSION_ID") != "") return false;
  string ds= get_env ("DESKTOP_SESSION");
  int slash= search_backwards ("/", ds);
  if (slash >= 0) ds= ds (slash + 1, N(ds));
  return ds == "kde";
}

static int
wheel_kde_scroll_lines () {
  static int lines= 0;
  if (lines != 0) return lines;
  lines= 3;
  if (!wheel_kde_session ()) return lines;
  string ver= get_env ("KDE_SESSION_VERSION");
  if (!is_int (ver) || as_int (ver) < 5) return lines;
  // (relative folders are ignored, as in qstandardpaths_unix.cpp)
  string home= get_env ("XDG_CONFIG_HOME");
  if (!starts (home, "/")) home= get_env ("HOME") * "/.config";
  array<string> all;
  all << home;
  array<string> dirs= tokenize (get_env ("XDG_CONFIG_DIRS"), ":");
  int n0= N(all);
  for (int k= 0; k < N(dirs); k++)
    if (starts (dirs[k], "/")) all << dirs[k];
  if (N(all) == n0) all << string ("/etc/xdg");
  for (int k= 0; k < N(all); k++) {
    if (all[k] == "") continue;
    int n= kde_wheel_lines_in (all[k] * "/kdeglobals");
    if (n > 0) { lines= n; break; }
  }
  return lines;
}
#endif

#ifdef _WIN32
// QApplication::wheelScrollLines on Windows: SPI_GETWHEELSCROLLLINES (3 by
// default; "a screen at a time", WHEEL_PAGESCROLL, is 3 in Qt too, see
// qwindowstheme.cpp). Declared here rather than with windows.h, whose
// macros clash with the names of TeXmacs
extern "C" __declspec(dllimport) int __stdcall
SystemParametersInfoW (unsigned int action, unsigned int param, void* pv,
                       unsigned int win_ini);
static int
wheel_windows_scroll_lines () {
  unsigned int n= 3;
  if (SystemParametersInfoW (0x0068 /* SPI_GETWHEELSCROLLLINES */, 0, &n, 0) == 0)
    return 3;
  if (n == 0xffffffffu) return 3;
  return (int) n;
}
#endif

// does the view glide when the events of a trackpad stop? Not where the
// system glides itself (macOS), and not in a browser at all: there a mouse
// wheel may come as deltas in pixels, which are taken for a trackpad, and
// the page went on moving for two seconds after the wheel (issue #375); the
// browsers and the systems glide after a trackpad themselves. A finger
// dragged on a touch screen glides everywhere (touch_scroll)
static bool
wheel_glides (const vue_input_state& in) {
  if (in.wheel_touch) return true;
#ifdef __EMSCRIPTEN__
  return false;
#else
  // nor where the units of a trackpad are notches (Linux): the glide went
  // on far, and the Qt port does not glide there either
  if (wheel_units_are_notches ()) return false;
  return !wheel_system_momentum;
#endif
}

// deliver a wheel delta (device pixels) to the window: to the widgets
// (mouse_action) and to the Clay scroll container under the pointer; gx,
// gy are the delta as an editor which captures the wheel (graphics) gets
// it: the movement of the fingers where a unit of a trackpad scrolls a
// notch (wheel_units_are_notches), as the Qt port does on Wayland and
// macOS with the pixels of the event. It is added up apart, each delta at
// its scale, since a frame
// may have both the travel of a notch and a trackpad. kx, ky are the delta
// for the Clay scroll containers (the same, but where the wheel scrolls as
// in the Qt port: by the steps of a QScrollArea, see wheel_event_qt)
static void
push_wheel (vue_window win, double dx, double dy, double gx, double gy,
            double kx, double ky) {
  vue_input_state& in= win->input;
  if (in.mouse_action == "wheel" && N(in.mouse_data) == 2) {
    in.mouse_data[0] += dx; // several deltas in the same frame add up
    in.mouse_data[1] += dy;
    in.wheel_capture_x += gx;
    in.wheel_capture_y += gy;
  }
  else {
    in.mouse_action= "wheel";
    in.mouse_data= array<double> (dx, dy);
    in.wheel_capture_x= gx;
    in.wheel_capture_y= gy;
  }
  with_window frame (win);
  Clay_SetPointerState ((Clay_Vector2) { (float) in.mouse_x, (float) in.mouse_y }, false);
  // a bar which only scrolls sideways takes the wheel sideways
  double cx= kx, cy= ky;
  vue_wheel_axes (cx, cy);
  // Clay scrolls its containers by ten pixels per unit of delta. The deltas
  // are applied once, before the next layout (clay_wheel_flush): each call
  // of Clay_UpdateScrollContainers forgets the containers not laid out
  // since the previous one, so that a second call in a frame (a trackpad
  // sends several events per frame) reset their scrolling to the start
  in.clay_wheel_x += cx / 10;
  in.clay_wheel_y += cy / 10;
}

static void
push_wheel (vue_window win, double dx, double dy, double gx, double gy) {
  push_wheel (win, dx, dy, gx, gy, dx, dy);
}

static void
push_wheel (vue_window win, double dx, double dy) {
  push_wheel (win, dx, dy, dx, dy, dx, dy);
}

// the Clay container which the wheel scrolls (as Clay_UpdateScrollContainers
// chooses it: the innermost under the pointer which can scroll), after
// Clay_SetPointerState
static bool
clay_wheel_target (Clay_ScrollContainerData& c) {
  Clay_ElementIdArray ids= Clay_GetPointerOverIds ();
  for (int i= ids.length - 1; i >= 0; i--) {
    c= Clay_GetScrollContainerData (ids.internalArray[i]);
    if (!c.found) continue;
    if ((c.config.vertical &&
         c.contentDimensions.height > c.scrollContainerDimensions.height) ||
        (c.config.horizontal &&
         c.contentDimensions.width > c.scrollContainerDimensions.width))
      return true;
  }
  return false;
}

// the wheel of the frame to the Clay scroll containers of the window, as
// Clay wants it, once between two layouts (win is the current window).
// After the layout which gave the wheel to the widgets, and only if none
// of them used it: an editor in a dialog scrolls, not the dialog around
// it (Clay itself gives the wheel to the innermost of its containers)
static void
clay_wheel_flush (vue_window_rep* win) {
  vue_input_state& in= win->input;
  bool taken= in.wheel_taken;
  in.wheel_taken= false;
  if (in.clay_wheel_x == 0 && in.clay_wheel_y == 0 &&
      in.clay_page_x == 0 && in.clay_page_y == 0) return;
  if (!taken) {
    Clay_SetPointerState ((Clay_Vector2) { (float) in.mouse_x, (float) in.mouse_y }, false);
    double ux= in.clay_wheel_x, uy= in.clay_wheel_y;
    Clay_ScrollContainerData c;
    if ((in.clay_page_x != 0 || in.clay_page_y != 0) && clay_wheel_target (c)) {
      // a page an event, scaled by the delta (scrollByDelta with control
      // or shift), in units of Clay (ten pixels)
      double pw= c.scrollContainerDimensions.width;
      double ph= c.scrollContainerDimensions.height;
      ux += max (-pw, min (pw, (double) (int) (in.clay_page_x * pw))) / 10;
      uy += max (-ph, min (ph, (double) (int) (in.clay_page_y * ph))) / 10;
    }
    if (ux != 0 || uy != 0) {
      Clay_UpdateScrollContainers (true, (Clay_Vector2) { (float) ux, (float) uy }, 0.01f);
      gui_needs_relayout= true; // shown at once, by another layout
    }
  }
  in.clay_wheel_x= in.clay_wheel_y= 0;
  in.clay_page_x= in.clay_page_y= 0;
}

// is a timestamp given by SDL a time of the X server in ms? SDL counts the
// timestamps in ns from its start (SDL_GetTicksNS), but on X11 it gives
// those of the smooth scrolling of XInput2 as the X server gave them, in ms
// of its own clock (SDL_x11xinput2.c, SDL 3.4); under XInput 2.1 a mouse
// wheel comes that way too (Xorg, XWayland), without it as buttons, which
// have the stamps of SDL. The X server (Xorg, XWayland) counts the ms of the
// monotonic clock on 32 bits, so that a stamp of more bits is of SDL (which
// has them after 4.3 s); a smaller one is of the server when it is near its
// clock (within a second: the loop may have been held up), and else of SDL
// only when it is very near the clock of SDL (SDL stamps the X11 events it
// reads when it reads them), so that a late stamp of the server is not taken
// for one of SDL in its first seconds; a stamp near neither (a server on
// another machine) is of the server. Only on X11: the stamps of the other
// drivers are those of SDL, even when the loop was held up for seconds
static bool
wheel_stamp_of_x (uint64_t stamp) {
#if defined(OS_MACOS) || defined(__EMSCRIPTEN__) || defined(_WIN32)
  (void) stamp;
  return false;
#else
  if (stamp == 0 || (stamp >> 32) != 0 || !wheel_x11 ()) return false;
  uint64_t now= SDL_GetTicksNS ();
  uint64_t d_sdl= (stamp > now ? stamp - now : now - stamp) / 1000000; // ms
  struct timespec ts;
  clock_gettime (CLOCK_MONOTONIC, &ts);
  uint32_t x_now= (uint32_t) ((uint64_t) ts.tv_sec * 1000 + ts.tv_nsec / 1000000);
  uint32_t d= x_now - (uint32_t) stamp, e= (uint32_t) stamp - x_now; // mod 2^32
  uint64_t d_x= (uint64_t) (d < e ? d : e);
  if (d_x <= 1000 && d_x <= d_sdl) return true;
  if (d_sdl <= 50) return false;
  return true;
#endif
}

// the interval (ms) between a wheel event of stamp stamp and the previous
// one. Divided by 10^6, the intervals between the stamps of the X server
// (wheel_stamp_of_x) were all 0: no stream of events ever ended, and a
// wheel turned after a trackpad stayed a trackpad (issue #459). A stream
// whose stamps change clock starts anew; two events of the same stamp are
// of a stream on Linux (the two axes of a motion, the same ms of the X server
// or of Wayland, whose stamps are in ms): a new stream there made the next
// delta of a swipe a notch (which an editor capturing the wheel got whole);
// elsewhere as before
static time_t
wheel_interval (vue_input_state& in, uint64_t stamp) {
  bool ms= wheel_stamp_of_x (stamp);
  time_t dt;
  if (in.wheel_stamp == 0 || ms != in.wheel_stamp_ms || stamp < in.wheel_stamp ||
      (stamp == in.wheel_stamp && !ms && !wheel_units_are_notches ()))
    dt= wheel_slow_dt;
  else if (ms) dt= (time_t) (stamp - in.wheel_stamp);
  else dt= (time_t) ((stamp - in.wheel_stamp) / 1000000);
  in.wheel_stamp= stamp;
  in.wheel_stamp_ms= ms;
  return dt;
}

// the NSEvent of the wheel event being handled (vue_mac_wheel_take), or
// NULL (a scripted event, another system)
static const qt_wheel_record* wheel_record= NULL;
// a script is pushing a wheel event (see wheel_watch)
static bool wheel_scripted= false;
// the modifiers of the wheel event being handled, as Qt has them on macOS
// (qt_wheel_latch: those of the gesture during its momentum)
static qt_wheel_latch wheel_latch;
static int wheel_mods= 0;

// the modifiers of SDL as those of Qt (on macOS command is control and
// control is meta)
static int
wheel_sdl_mods () {
  SDL_Keymod m= SDL_GetModState ();
#ifdef OS_MACOS
  return ((m & SDL_KMOD_SHIFT) ? QT_WHEEL_SHIFT : 0) |
         ((m & SDL_KMOD_GUI) ? QT_WHEEL_CONTROL : 0) |
         ((m & SDL_KMOD_ALT) ? QT_WHEEL_ALT : 0) |
         ((m & SDL_KMOD_CTRL) ? QT_WHEEL_META : 0);
#else
  return ((m & SDL_KMOD_SHIFT) ? QT_WHEEL_SHIFT : 0) |
         ((m & SDL_KMOD_CTRL) ? QT_WHEEL_CONTROL : 0) |
         ((m & SDL_KMOD_ALT) ? QT_WHEEL_ALT : 0) |
         ((m & SDL_KMOD_GUI) ? QT_WHEEL_META : 0);
#endif
}

#ifdef OS_MACOS
// the NSEvent which SDL is turning into a wheel event (wheel_event_qt): its
// serial number goes into the reserved field of the event, which SDL
// copies into its queue after the watches (SDL_PushEvent) and does not
// use; 0 for the events of scripts, which have no NSEvent behind them.
// The serial numbers wrap around after 2^32 events, which the comparisons
// allow (qt_wheel_serial_before)
static bool
wheel_watch (void* userdata, SDL_Event* event) {
  (void) userdata;
  if (event->type == SDL_EVENT_MOUSE_WHEEL)
    event->wheel.reserved= wheel_scripted ? 0 : vue_mac_wheel_attach ();
  return true;
}
#endif

// a wheel event as in the Qt port (wheel_like_qt, see above). The NSEvent
// it came from (wheel_record) gives what -[QNSView scrollWheel:] reads:
// whether its deltas are precise (a swipe of a trackpad may open with
// whole deltas, which scrolled as notches, six times too far), its deltas
// and scrolling deltas, which SDL rounds or drops, and whether it scrolls
// at all (a cancelled phase, an ended one which a momentum follows).
// Without it (a scripted event) the deltas x, y of SDL are taken: whole
// numbers of lines for a mouse wheel (the delta of the NSEvent rounded
// away from zero), the delta of the NSEvent for a trackpad (a tenth of its
// scrolling delta in points); a stream with a fractional delta is then a
// trackpad, whole deltas which open a stream a wheel. The view is the one
// of the window less its bars, as in wheel_notch_step_of. (An editor at
// the end of its document does not pass the wheel on to the Clay
// container around it, as a QTMWidget passes it to its parent: the editor
// clamps its position after the layout which used the wheel, see
// vue_widget.cpp)
static void
wheel_event_qt (vue_window win, double x, double y) {
  vue_input_state& in= win->input;
  in.wheel_ambiguous= false;
  in.wheel_over_x= in.wheel_over_y= 0;
  in.wheel_est_x= in.wheel_est_y= 0; // the system glides, not us
  const qt_wheel_record* rec= wheel_record;
  int ax, ay;          // the angle delta of Qt
  int lines= 3;        // QApplication::wheelScrollLines
  // the pixel delta of Qt, which an editor capturing the wheel gets, in
  // points; for a notch where Qt has none, see below
  double gpx= 0, gpy= 0;
  bool notch_pixels= false;
#ifdef OS_MACOS
  bool precise;
  // the deltas (lines) and scrolling deltas (points) of the NSEvent, with
  // the signs of SDL (x is minus deltaX)
  double lx, ly, px, py;
  if (rec != NULL) {
    if (rec->ignored) return;
    // a cancelled gesture: Qt zeroes its deltas, and an editor which
    // captures the wheel gets a wheel of (0, 0)
    if (rec->cancelled) { push_wheel (win, 0, 0, 0, 0, 0, 0); return; }
    precise= in.wheel_precise= rec->precise;
    lx= - rec->dx; ly= rec->dy; px= - rec->sx; py= rec->sy;
  }
  else {
    if (x != floor (x) || y != floor (y)) in.wheel_precise= true;
    precise= in.wheel_precise; // for the rest of the stream
    lx= x; ly= y; px= 10.0 * x; py= 10.0 * y;
  }
  ax= qt_wheel_mac_angle (px, lx, precise);
  ay= qt_wheel_mac_angle (py, ly, precise);
  // the scrolling delta truncated, 20 points a line for a mouse wheel
  // (without the NSEvent, the delta of SDL is taken for the line)
  if (rec != NULL || precise) {
    gpx= qt_wheel_mac_pixels (px, precise);
    gpy= qt_wheel_mac_pixels (py, precise);
  }
  else {
    gpx= qt_wheel_mac_pixels (x, false);
    gpy= qt_wheel_mac_pixels (y, false);
  }
#elif !defined(__EMSCRIPTEN__)
  (void) rec;
  // Linux and Windows: the delta of SDL is in notches on every system, as
  // the angle delta of Qt over 120 (qt_wheel_unit_angle); Qt truncates it
  // under X11, rounds it elsewhere
  bool x11= wheel_x11_driver ();
  ax= qt_wheel_unit_angle (x, x11);
  ay= qt_wheel_unit_angle (y, x11);
  // with alt, Qt turns a vertical wheel into a horizontal one, and under
  // xcb and Wayland a horizontal one into a vertical one (qt_wheel_alt_swap;
  // the deltas of SDL follow, for an editor capturing the wheel)
  if ((wheel_mods & QT_WHEEL_ALT) != 0) {
#ifdef _WIN32
    const bool windows= true;
#else
    const bool windows= false;
#endif
    qt_wheel_alt_swap (ax, ay, windows);
    qt_wheel_alt_swap (x, y, windows);
  }
#ifdef _WIN32
  lines= wheel_windows_scroll_lines ();
#else
  lines= wheel_kde_scroll_lines ();
#endif
  // the pixel delta: Qt has one for the fingers on Wayland (their pixels,
  // ten a unit of SDL) and under X11 for a touchpad whose increment is
  // above 15 (synaptics: the motion of the valuator, which SDL divides by
  // the increment, which it does not give), none for a wheel, nor for
  // libinput under X11, nor on Windows. Here the fingers (a fractional
  // delta which is no whole number of eighths, wheel_in_eighths: a guess;
  // a precision touchpad on Windows and a wheel of high resolution in
  // eighths go the other way) get ten points a unit on every system, and a
  // notch the distance it scrolls (Qt gives an editor capturing the wheel
  // nothing then, and a graphics would not move: a deliberate deviation)
  bool fingers= (x != floor (x) && !wheel_in_eighths (x)) ||
                (y != floor (y) && !wheel_in_eighths (y));
  if (fingers) { gpx= 10.0 * x; gpy= 10.0 * y; }
  else notch_pixels= true;
#else
  // (not in a browser: wheel_like_qt)
  (void) rec;
  ax= ay= 0;
#endif
  SI w, h;
  win->get_size (w, h);
  int vw= (int) max (100.0, ((double) w) / PIXEL);
  int vh= (int) max (100.0, ((double) h) / PIXEL - 120.0);
  // the bar of the dominant axis scrolls (QAbstractScrollArea::wheelEvent)
  double dx= 0, dy= 0;
  // (with command or shift, a page an event: QAbstractSliderPrivate::
  // scrollByDelta; not in the Clay containers, whose page is not known here)
  bool paging= qt_wheel_pages (wheel_mods);
  if (qt_wheel_horizontal (ax, ay))
    dx= in.wheel_qt_x.scroll (ax, qt_wheel_single_step (vw), vw, paging,
                              lines);
  else if (ay != 0)
    dy= in.wheel_qt_y.scroll (ay, qt_wheel_single_step (vh), vh, paging,
                              lines);
  // the scroll containers of Clay (menus, lists, dialogs) scroll as a
  // QScrollArea: single steps of 20 points, of which a float is enough
  // (with command or shift a page an event, when the container is known:
  // clay_page_x/y, see clay_wheel_flush)
  double kx= 0, ky= 0;
  if (paging) {
    if (qt_wheel_horizontal (ax, ay)) in.clay_page_x += ax / 120.0;
    else in.clay_page_y += ay / 120.0;
  }
  else if (qt_wheel_horizontal (ax, ay)) kx= qt_wheel_area_points (ax, lines);
  else ky= qt_wheel_area_points (ay, lines);
  // an editor which captures the wheel gets the pixel delta of the Qt port
  if (notch_pixels) {
    gpx= ax / 120.0 * lines * qt_wheel_single_step (vw);
    gpy= ay / 120.0 * lines * qt_wheel_single_step (vh);
  }
  double gx= gpx * win->density, gy= gpy * win->density;
  dx *= win->density; dy *= win->density;
  kx *= win->density; ky *= win->density;
  in.wheel_event_time= texmacs_time ();
  if (dx != 0 || dy != 0 || gx != 0 || gy != 0 || kx != 0 || ky != 0 ||
      paging)
    push_wheel (win, dx, dy, gx, gy, kx, ky);
}

// a wheel event: scroll and update the estimated speed of the wheel
// (x, y are the deltas as reported by SDL, in wheel units; stamp is the
// timestamp SDL gave the event, in ns, or in ms of the X server (see
// wheel_stamp_of_x): the events queued during a frame
// are all handled at the end of it, so the clock would report them as
// simultaneous and the intervals below would all be zero)
static void
wheel_event (vue_window win, double x, double y, time_t now, uint64_t stamp) {
  vue_input_state& in= win->input;
  in.wheel_vx= in.wheel_vy= 0; // the user took over from a glide
  time_t dt= wheel_interval (in, stamp);
  bool fresh= (dt >= wheel_slow_dt); // a new stream of events
  in.wheel_touch= false;
  if (fresh) {
    in.wheel_precise= false;
    in.wheel_over_x= in.wheel_over_y= 0;
    // a notch which comes while the tail of a swipe is still travelling
    // reaches a graphics in full, not at the scale of the swipe (the tail
    // is then a few pixels)
    in.wheel_pend_g= 1.0;
  }
  if (wheel_like_qt) { wheel_event_qt (win, x, y); return; }
  // fractional deltas are a trackpad; so is a second event which follows
  // the opening one too soon for a wheel to have turned twice (see above)
  bool precise= ((x != floor (x) && !wheel_in_eighths (x)) ||
                 (y != floor (y) && !wheel_in_eighths (y))) ||
                (wheel_bursts_are_swipes &&
                 in.wheel_ambiguous && !fresh && dt <= wheel_burst_dt);
  in.wheel_ambiguous= wheel_bursts_are_swipes && fresh && !precise;
  if (precise && !in.wheel_precise) {
    in.wheel_precise= true;
    // the stream opened with whole deltas and was taken for a notch: take
    // back the excess, of which little has been applied so far
    in.wheel_pend_x -= in.wheel_over_x;
    in.wheel_pend_y -= in.wheel_over_y;
    in.wheel_over_x= in.wheel_over_y= 0;
    // where a unit of a trackpad is a notch the distance is right, but an
    // editor which captures the wheel gets the rest of it as the fingers:
    // only when this event follows closely (a swipe which opened with whole
    // deltas), not after a notch of the wheel still travelling
    if (wheel_units_are_notches () && !fresh && dt <= wheel_stream_dt)
      in.wheel_pend_g= wheel_precise_step / wheel_notch_step_of (win);
  }
  double step= win->density * (in.wheel_precise ? wheel_precise_step_of (win)
                                                : wheel_notch_step_of (win));
  double dx= x * step, dy= y * step; // device pixels
  dt= max ((time_t) 8, min (dt, wheel_slow_dt));
  in.wheel_est_x= 0.5 * (in.wheel_est_x + dx / dt);
  in.wheel_est_y= 0.5 * (in.wheel_est_y + dy / dt);
  in.wheel_event_time= now;
  if (in.wheel_precise) { // follow the fingers
    double cf= wheel_units_are_notches () ?
                 win->density * wheel_precise_step / step : 1.0;
    push_wheel (win, dx, dy, cf * dx, cf * dy);
  }
  else {
    // a notch is travelled over the next frames, not jumped (see above)
    if (in.wheel_pend_x == 0 && in.wheel_pend_y == 0) {
      in.wheel_smooth_time= now;
      in.wheel_pend_g= 1.0;
    }
    in.wheel_pend_x += dx; in.wheel_pend_y += dy;
    double over= win->density * (wheel_notch_step - wheel_precise_step);
    in.wheel_over_x= in.wheel_ambiguous ? x * over : 0.0;
    in.wheel_over_y= in.wheel_ambiguous ? y * over : 0.0;
  }
}

// a finger dragged on a touch screen by (fx, fy) points: the view follows
// it as it follows the fingers on a trackpad, and glides when the finger
// is lifted while it moves (see touch_filter); also where the system
// glides after a trackpad (an iPad passes as a Mac), since nobody glides
// after a finger
static void
touch_scroll (vue_window win, double fx, double fy, uint64_t stamp) {
  vue_input_state& in= win->input;
  in.wheel_vx= in.wheel_vy= 0;
  time_t dt= wheel_interval (in, stamp);
  in.wheel_precise= true;
  in.wheel_touch= true;
  in.wheel_ambiguous= false;
  in.wheel_pend_x= in.wheel_pend_y= 0;
  in.wheel_over_x= in.wheel_over_y= 0;
  double dx= fx * win->density, dy= fy * win->density; // device pixels
  dt= max ((time_t) 8, min (dt, wheel_slow_dt));
  in.wheel_est_x= 0.5 * (in.wheel_est_x + dx / dt);
  in.wheel_est_y= 0.5 * (in.wheel_est_y + dy / dt);
  in.wheel_event_time= texmacs_time ();
  push_wheel (win, dx, dy);
}

// a finger put down on the screen stops the glide, as on a phone
static void
touch_stop_glide (vue_window win) {
  vue_input_state& in= win->input;
  in.wheel_vx= in.wheel_vy= 0;
  in.wheel_est_x= in.wheel_est_y= 0;
  in.wheel_pend_x= in.wheel_pend_y= 0;
}

// advance the scrolling of all windows; returns true if the loop must come
// back soon (a notch is travelling, a view glides, or a glide may start)
static bool
wheel_step () {
  bool busy= false;
  time_t now= texmacs_time ();
  iterator<int> it= iterate (id_to_window);
  while (it->busy ()) {
    vue_window win= (vue_window) id_to_window[it->next ()];
    if (win == NULL) continue;
    vue_input_state& in= win->input;
    // a stream which opened with whole deltas and got no second event in
    // time comes from a wheel after all: the notch may travel in full
    if (in.wheel_ambiguous && now - in.wheel_event_time > wheel_burst_dt) {
      in.wheel_ambiguous= false;
      in.wheel_over_x= in.wheel_over_y= 0;
    }
    // the distance asked by the wheel notches, travelled over a few frames
    if (in.wheel_pend_x != 0 || in.wheel_pend_y != 0) {
      busy= true;
      time_t dt= now - in.wheel_smooth_time;
      if (dt > 0) {
        double part= 1.0 - exp (- (double) dt / wheel_smooth_tau);
        double dx= in.wheel_pend_x * part, dy= in.wheel_pend_y * part;
        // while the notch may still turn out to be a swipe, travel no
        // further than a swipe would have: the excess (wheel_over_x/y) is
        // then taken back before any of it has been applied, and the view
        // does not have to spring back
        if (in.wheel_ambiguous) {
          if (fabs (in.wheel_pend_x - dx) < fabs (in.wheel_over_x))
            dx= in.wheel_pend_x - in.wheel_over_x;
          if (fabs (in.wheel_pend_y - dy) < fabs (in.wheel_over_y))
            dy= in.wheel_pend_y - in.wheel_over_y;
        }
        in.wheel_pend_x -= dx; in.wheel_pend_y -= dy;
        // the last half pixel is not worth another frame
        if (!in.wheel_ambiguous) {
          if (fabs (in.wheel_pend_x) < 0.5) { dx += in.wheel_pend_x; in.wheel_pend_x= 0; }
          if (fabs (in.wheel_pend_y) < 0.5) { dy += in.wheel_pend_y; in.wheel_pend_y= 0; }
        }
        in.wheel_smooth_time= now;
        if (dx != 0 || dy != 0)
          push_wheel (win, dx, dy, in.wheel_pend_g * dx, in.wheel_pend_g * dy);
      }
    }
    if (in.wheel_vx == 0 && in.wheel_vy == 0) {
      // no glide: did the events just stop with a launched trackpad?
      if (in.wheel_est_x == 0 && in.wheel_est_y == 0) continue;
      busy= true;
      if (now - in.wheel_event_time < wheel_stream_dt) continue;
      // a notch travels by itself and the system glides for a trackpad
      // where it does the momentum: neither wants a glide of ours
      if (hypot (in.wheel_est_x, in.wheel_est_y) >= wheel_launch_speed &&
          in.wheel_precise && wheel_glides (in)) {
        in.wheel_vx= in.wheel_est_x;
        in.wheel_vy= in.wheel_est_y;
        in.wheel_time= now;
      }
      in.wheel_est_x= in.wheel_est_y= 0;
      continue;
    }
    busy= true;
    time_t dt= now - in.wheel_time;
    if (dt <= 0) continue;
    double decay= exp (- (double) dt / wheel_tau);
    double dx= in.wheel_vx * wheel_tau * (1.0 - decay);
    double dy= in.wheel_vy * wheel_tau * (1.0 - decay);
    in.wheel_vx *= decay;
    in.wheel_vy *= decay;
    in.wheel_time= now;
    // the glide ends once it is too slow to be seen: an exponential decay
    // never reaches zero, and it kept the loop drawing frames of fractions
    // of a pixel for seconds
    if (hypot (in.wheel_vx, in.wheel_vy) < wheel_stop_speed)
      in.wheel_vx= in.wheel_vy= 0;
    if (dx != 0 || dy != 0) push_wheel (win, dx, dy);
  }
  return busy;
}
// an animation of ours runs until then (the smooth zoom of the editors,
// vue_widget.cpp): frames until then, as for the transitions of Clay
time_t vue_animation_until= 0;

// does a window have a Clay transition in progress? (see process_layout)
static bool
transitions_running () {
  if (texmacs_time () < vue_animation_until) return true;
  iterator<int> it= iterate (id_to_window);
  while (it->busy ()) {
    vue_window win= (vue_window) id_to_window[it->next ()];
    if (win != NULL && win->transitions_active) return true;
  }
  return false;
}

bool gui_needs_update= true;

bool event_filter (void *userdata, SDL_Event *event);

/******************************************************************************
* Frame profiler
*
* TEXMACS_VUE_PROFILE=<n> prints, every n frames of the event loop (300 by
* default), where the time of a frame went: one line per phase with the
* share of the total, the mean over the window, the worst frame, and how
* many frames the phase actually did something in. It measures wall time
* with SDL_GetTicksNS, so the "wait" phase is the time the loop spent
* asleep, which is what is left when nothing needs doing.
******************************************************************************/

enum { VP_WAIT= 0, VP_LAYOUT, VP_COMMANDS, VP_INTERPOSE, VP_REPAINT,
       VP_REDRAW, VP_CLAY, VP_FILL, VP_UPLOAD, VP_FRAME, VP_N };

static const char* vue_phase_name[VP_N]= {
  "wait", "layout", "commands", "interpose", "repaint",
  "redraw", "  of it: clay replay", "    of it: background fill",
  "  of it: surface upload", "FRAME" };

extern bool vue_profile_on;
extern uint64_t vue_clay_ns, vue_upload_ns, vue_fill_ns;
extern int vue_commands;
extern uint64_t vue_cmd_ns[12];
extern int vue_cmd_n[12];
extern uint64_t vue_text_ns, vue_editor_ns, vue_other_ns;
extern int vue_text_n, vue_editor_n, vue_other_n;

static uint64_t vue_phase_total[VP_N];
static uint64_t vue_phase_worst[VP_N];
static int      vue_phase_count[VP_N];
static int      vue_frames= 0;
static long     vue_total_commands= 0;
static int      vue_profile_every= -1; // -1: the variable has not been read

static bool
vue_profiling () {
  if (vue_profile_every < 0) {
    string s= get_env ("TEXMACS_VUE_PROFILE");
    if (N(s) == 0) vue_profile_every= 0;
    else if (is_int (s) && as_int (s) > 0) vue_profile_every= as_int (s);
    else vue_profile_every= 300;
    vue_profile_on= (vue_profile_every > 0);
  }
  return vue_profile_on;
}

static inline uint64_t
vue_now () { return vue_profiling () ? SDL_GetTicksNS () : 0; }

static void
vue_profile_add (int phase, uint64_t ns) {
  if (!vue_profiling ()) return;
  vue_phase_total[phase] += ns;
  if (ns > vue_phase_worst[phase]) vue_phase_worst[phase]= ns;
  if (ns > 0) vue_phase_count[phase]++;
}

static void
vue_profile_frame () {
  if (!vue_profiling ()) return;
  if (++vue_frames < vue_profile_every) return;
  double total= (double) vue_phase_total[VP_FRAME];
  cout << "\n--- Vue: " << vue_frames << " frames, "
       << (total / 1e6) << " ms, "
       << (total > 0 ? (vue_frames * 1e9 / total) : 0.0) << " frames/s, "
       << (vue_total_commands / vue_frames) << " render commands/frame\n";
  // the windows: their sizes and their state (hidden, minimized, occluded:
  // a window laid out at 0 x 0 has no render commands)
  iterator<SDL_Window*> wit= iterate (Window_to_window);
  while (wit->busy ()) {
    SDL_Window* sw= wit->next ();
    int ww= 0, wh= 0, pw= 0, ph= 0;
    SDL_GetWindowSize (sw, &ww, &wh);
    SDL_GetWindowSizeInPixels (sw, &pw, &ph);
    char flags[32];
    snprintf (flags, sizeof (flags), "%llx",
              (unsigned long long) SDL_GetWindowFlags (sw));
    cout << "  window " << (int) SDL_GetWindowID (sw) << ": " << ww << " x "
         << wh << " points, " << pw << " x " << ph << " pixels, flags 0x"
         << flags << "\n";
  }
  for (int i= 0; i < VP_N; i++) {
    double t= (double) vue_phase_total[i];
    cout << "  " << vue_phase_name[i] << "\t"
         << (total > 0 ? (100.0 * t / total) : 0.0) << "%\t mean "
         << (t / 1e6 / vue_frames) << " ms\t worst "
         << (vue_phase_worst[i] / 1e6) << " ms\t in "
         << vue_phase_count[i] << " frames\n";
  }
  static const char* ty[12]= { "?0", "rectangle", "border", "text", "image",
    "scissor start", "scissor end", "overlay", "overlay end", "custom",
    "?10", "?11" };
  cout << "  replay by command type:\n";
  for (int i= 0; i < 12; i++)
    if (vue_cmd_n[i] > 0)
      cout << "    " << ty[i] << "\t" << (vue_cmd_ns[i] / 1e6 / vue_frames)
           << " ms/frame\t" << (vue_cmd_n[i] / vue_frames) << " per frame\n";
  cout << "    custom: text\t" << (vue_text_ns / 1e6 / vue_frames)
       << " ms/frame\t" << (vue_text_n / vue_frames) << " per frame\n"
       << "    custom: editors\t" << (vue_editor_ns / 1e6 / vue_frames)
       << " ms/frame\t" << (vue_editor_n / vue_frames) << " per frame\n"
       << "    custom: other\t" << (vue_other_ns / 1e6 / vue_frames)
       << " ms/frame\t" << (vue_other_n / vue_frames) << " per frame\n";
  vue_text_ns= vue_editor_ns= vue_other_ns= 0;
  vue_text_n= vue_editor_n= vue_other_n= 0;
  for (int i= 0; i < 12; i++) { vue_cmd_ns[i]= 0; vue_cmd_n[i]= 0; }
  cout << LF;
  for (int i= 0; i < VP_N; i++) {
    vue_phase_total[i]= 0; vue_phase_worst[i]= 0; vue_phase_count[i]= 0;
  }
  vue_frames= 0;
  vue_total_commands= 0;
}

// The resize watch (event_filter) runs a whole frame, and SDL calls it
// from inside whatever SDL call pumps the events -- SDL_ShowWindow among
// them, which process_layout calls in the middle of a frame. It may do so
// only while the loop is waiting for events, which is also where a live
// resize (the window dragged) delivers them; anywhere else the event is
// left to the next frame, whose layout reads the size of the window anyway.
// Running a frame from inside SDL_ShowWindow repainted an editor whose view
// was not yet attached to its window: with a file on the command line,
// TeXmacs stopped at once ("no window attached to view").
static bool watch_may_run= false;

#ifdef __EMSCRIPTEN__
// In the browser the loop never waits: the frames are callbacks of the page
// (see gui_start_loop). A resize comes from an event of the page (the page
// resized, or the column of the tabs at its left dragged: frame.js), which
// clears the canvas at once; left to the next frame, it showed an empty
// canvas, for as long as the drag lasted, since the frames which have
// events waiting do not repaint the editors. It is therefore handled at
// once too, as the desktop does while it waits, when it comes from outside
// an iteration of the loop, once the loop runs.
static bool web_in_iteration= false, web_loop_started= false;
#endif

// The focus a window was given when first laid out (default_focus), set
// just before the interpose handler, so that it applies the change of the
// editor before anything is repainted (see vue_texmacs_widget_rep). A window
// which has closed in between is no longer in the table.
static void
apply_default_focus () {
  iterator<int> it= iterate (id_to_window);
  while (it->busy ()) {
    vue_window win= (vue_window) id_to_window [it->next ()];
    if (win == NULL || is_nil (win->default_focus)) continue;
    vue_widget w= win->default_focus;
    win->default_focus= vue_widget ();
    if (is_nil (win->kbd_focus)) set_kbd_focus (win, w);
  }
}

static bool
loop_poll (SDL_Event* event) {
  watch_may_run= true;
  bool r= SDL_PollEvent (event);
  watch_may_run= false;
  last_pump_time= texmacs_time ();
  return r;
}

#ifdef __EMSCRIPTEN__
static bool   web_busy= true;      // the last iteration had work in progress
static time_t web_idle_since= 0;   // the end of the last iteration
#endif

static void
loop_wait (int ms) {
#ifdef __EMSCRIPTEN__
  (void) ms; // the browser paces the frames (see gui_start_loop)
#else
  watch_may_run= true;
  SDL_WaitEventTimeout (NULL, ms);
  watch_may_run= false;
  last_pump_time= texmacs_time ();
#endif
}

// headless: no window, no event; the interpose handler runs the commands of
// the command line and the delayed ones, until one of them quits (quitting
// ends the process, see quit_texmacs_internal)
static void
headless_loop () {
  while (true) {
    if (!is_nil (cmd_list)) {
      list<command> l= reverse (cmd_list);
      cmd_list= list<command> ();
      for (; !is_nil (l); l= l->next) l->item->apply ();
    }
    if (the_interpose_handler != NULL) the_interpose_handler ();
    // the steps of a test of the driver (gui-test-run), as in the loop
    // with a display: the tests of the windows which need no drawing
    // run headless (tests/Plugins/Vue/close-refused.scm)
    if (script_pump) call ("gui-test-pump");
    usleep (10000);
  }
}

// The characters of a text committed at once (by an input method) are
// delivered as one key each, as the Qt port does (QTMWidget.cpp): the
// window takes one key per layout, so the rest waits here and goes before
// any later event (in the browser, several in a frame: web_more_events)
static array<string> pending_keys;
static int pending_keys_win= -1;

static bool
deliver_pending_key () {
  if (N(pending_keys) == 0) return false;
  string k= pending_keys[0];
  array<string> rest;
  for (int i= 1; i < N(pending_keys); i++) rest << pending_keys[i];
  pending_keys= rest;
  if (!id_to_window->contains (pending_keys_win)) {
    pending_keys= array<string> (); // the window closed meanwhile
    return false;
  }
  vue_window win= (vue_window) id_to_window [pending_keys_win];
  if (win == NULL) return false;
  win->input.key_event= k;
  win->input.key_time= texmacs_time ();
  win->input.last_key= k;
  win->input.key_stamp= 0;
  return true;
}

// Is a full frame needed although the iteration was woken without any
// event (the pause of the loop is over)? Only when something may have
// changed: a request of the editors, a widget replaced, an editor to
// repaint, a window waiting to be shown, a snapshot of the test driver.
// The loop wakes up every 40 ms while a socket is open, and laid out and
// redrew every window each time.
extern list<vue_simple_widget_rep*> paint_list; // vue_widget.cpp

static bool
frame_wanted () {
  if (gui_needs_update || gui_needs_relayout || request_partial_redraw ||
      !is_nil (cmd_list) || N(pending_keys) > 0 || N(snapshot_name) > 0)
    return true;
  iterator<int> it= iterate (id_to_window);
  while (it->busy ()) {
    vue_window win= (vue_window) id_to_window [it->next ()];
    if (win != NULL && win->visible_requested && !win->shown) return true;
  }
  // (through the widget interface: the backing stores are not ours)
  list<vue_simple_widget_rep*> l= paint_list;
  for (; !is_nil (l); l= l->next)
    if (open_box<bool> (l->item->query (SLOT_INVALID, type_helper<bool>::id)))
      return true;
  return false;
}

// a full frame at least this often, whatever frame_wanted says: a change
// which asks for nothing (a label rewritten by a delayed command) still
// shows up in time
static const time_t vue_idle_frame_dt= 250;

// One event into the input of its window (or the next key of a text
// committed at once); the wheel and motion events queued behind a wheel or
// a motion come with it. False when there was none
// the event just handled must be alone in its pass: a finger which turned
// into a pressed mouse (touch_filter) gave its press in place of a move
static bool touch_unbatch= false;

static bool
take_event () {
  if (deliver_pending_key ()) return true;
  SDL_Event event;
  if (!loop_poll (&event)) return false;
  bool batchable= (event.type == SDL_EVENT_MOUSE_WHEEL ||
                   event.type == SDL_EVENT_MOUSE_MOTION);
  touch_unbatch= false;
  process_event (&event);
  if (touch_unbatch) batchable= false;
  gui_needs_update= true;
  // A frame costs more than the interval between the events of a
  // trackpad or of a fast pointer: handle the wheel and motion events
  // which are already queued in this frame too (their deltas add up,
  // the last position wins), so that the view keeps up with the
  // fingers. Only when the first event was itself a motion or a wheel:
  // the motion handler overwrites mouse_action, so batching after a
  // press or a release would drop it before any widget sees it (a
  // click on a trackpad almost always comes with a small motion).
  while (batchable &&
         SDL_PeepEvents (&event, 1, SDL_PEEKEVENT,
                         SDL_EVENT_FIRST, SDL_EVENT_LAST) == 1 &&
         (event.type == SDL_EVENT_MOUSE_WHEEL ||
          event.type == SDL_EVENT_MOUSE_MOTION) &&
         loop_poll (&event)) {
    process_event (&event);
  }
  return true;
}

// the commands of the editors and of the widgets (exec_delayed)
static void
run_commands () {
  if (is_nil (cmd_list)) return;
  list<command> l= reverse (cmd_list);
  cmd_list= list<command> ();
  while (!is_nil (l)) {
    if (DEBUG_VUE_WIDGETS) debug_widgets << "run command " << l->item << LF;
    l->item->apply ();
    l= l->next;
  }
}

#ifdef __EMSCRIPTEN__
// The browser calls the loop once per frame, and an iteration takes one
// event: a keystroke is three (its key down, its text, its key up), so a
// burst of keys (a key held down, fast typing, a text committed at once)
// came in at a character every three frames, 40 a second at 120 Hz and 20
// at 60, and the text lagged behind the keys. The keyboard events queued
// in a frame are therefore taken in that frame: each is handed to the
// widgets by a layout (a window holds one key at a time, which its widgets
// read while it is laid out) and followed by the commands it asked for and
// the interpose handler, as an iteration of the desktop; the editors are
// repainted and the windows drawn once, after them, as the Qt port does with its queue
// (process_queued_events). Not past a window which is still to be shown (a
// key which opened a dialog: the next keys are for it), and within a
// budget, so that a long burst still shows its progress.
static const uint64_t web_events_ns= 8000000;

static bool
keyboard_event (Uint32 type) {
  return type == SDL_EVENT_KEY_DOWN || type == SDL_EVENT_KEY_UP ||
         type == SDL_EVENT_TEXT_INPUT || type == SDL_EVENT_TEXT_EDITING;
}

static bool
window_to_show () {
  iterator<int> it= iterate (id_to_window);
  while (it->busy ()) {
    vue_window win= (vue_window) id_to_window [it->next ()];
    if (win != NULL && win->visible_requested && !win->shown) return true;
  }
  return false;
}

static void
web_more_events () {
  uint64_t end= vue_now () + web_events_ns;
  while (vue_now () < end) {
    SDL_Event next;
    bool key= N(pending_keys) > 0 ||
      (SDL_PeepEvents (&next, 1, SDL_PEEKEVENT,
                       SDL_EVENT_FIRST, SDL_EVENT_LAST) == 1 &&
       keyboard_event (next.type));
    if (!key) return;
    uint64_t t_ns= vue_now ();
    process_layout (); // the event taken last, to its widgets
    vue_profile_add (VP_LAYOUT, vue_now () - t_ns);
    run_commands ();
    // as the step 5 of an iteration: the interpose handler typesets the
    // editors which changed (apply_changes), which the next key may need
    // (a cursor motion is ignored in a document not typeset since its last
    // change: go_left...)
    deliver_focus ();
    apply_default_focus ();
    vue_simple_widget_rep::notify_resizes ();
    if (the_interpose_handler != NULL) the_interpose_handler ();
    if (nr_windows == 0 || window_to_show ()) return;
    if (!take_event ()) return;
  }
}
#endif

// One iteration of the main loop: the events, the layout, the commands, the
// interpose handler, the repaint of the editors and the redraw of the
// windows. The desktop calls it in a loop, the browser once per frame (it
// may not keep control: see gui_start_loop).
static int loop_delay= 10; // the pause of the loop, which grows when idle

static void loop_iteration_body ();

// An error of TeXmacs (FAILED, ASSERT: a menu of Scheme which gives no
// widget, an error at the C++ boundary) throws a string. The editor catches
// those of its events (edit_keyboard.cpp, edit_mouse.cpp); the rest reached
// the browser, which stopped the page ("uncaught exception", reload): it is
// reported here, as handle_exceptions does on the desktop, and the loop goes
// on with a redraw.
#ifdef OS_MACOS
// the autorelease pools of the Objective-C runtime (as @autoreleasepool)
extern "C" void* objc_autoreleasePoolPush (void);
extern "C" void  objc_autoreleasePoolPop (void* pool);
#endif

static void
loop_iteration () {
#ifdef __EMSCRIPTEN__
  web_in_iteration= true;
  web_loop_started= true;
#endif
#ifdef OS_MACOS
  // each turn of the loop has its pool: the objects which Metal and AppKit
  // give back autoreleased (the drawables of the windows, the command
  // buffers...) were released only by a pool which was never drained. With
  // a window wholly behind another, whose drawables the system does not
  // show, nextDrawable then waited a second at each redraw (the cursor
  // moved slowly) and made a new drawable each time: 145 GB in three
  // minutes, until macOS ran out of memory
  void* pool= objc_autoreleasePoolPush ();
#endif
  try {
    loop_iteration_body ();
  }
  catch (string msg) {
    handle_exceptions ();
    try { call ("set-message", "Error: " * msg, ""); }
    catch (string msg2) {}
    gui_wait= false;
    request_partial_redraw= true;
  }
#ifdef OS_MACOS
  objc_autoreleasePoolPop (pool);
#endif
#ifdef __EMSCRIPTEN__
  web_in_iteration= false;
#endif
}

// A font whose file could not be read when TeXmacs first asked for it (the
// network did not bring it: see fetchFont in misc/wasm/packages.js) has
// come. It was kept as a bad font, whose characters are drawn as missing
// (a question mark in a box for the command sign of the shortcuts): the
// fonts are forgotten, the documents typeset again and the widgets laid
// out again, which makes them anew. The page calls vue_web_font_arrived
// from outside the loop, which does the work at its next iteration.
static bool fonts_arrived= false;

#ifdef __EMSCRIPTEN__
extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_font_arrived () {
  fonts_arrived= true;
  gui_needs_update= true;
}
#endif

static void
vue_follow_fonts () {
  if (!fonts_arrived) return;
  fonts_arrived= false;
  fonts_forget ();
  mupdf_fonts_forget ();
  text_extents_stale= true;
  array<url> vs= get_all_views ();
  for (int i= 0; i < N(vs); i++) {
    editor ed= view_to_editor (vs[i]);
    if (!is_nil (ed)) ed->typeset_invalidate_all ();
  }
  gui_needs_relayout= true;
  gui_needs_update= true;
}

// The interface scaling of the preferences, followed at once: the windows
// take their new factors (update_density) and, as their contents, grow or
// shrink by the ratio of the two scalings; everything is laid out and the
// documents are drawn again. The loop calls it at each iteration: a lookup
// in the preferences.
static void
vue_follow_interface_scale () {
  float was= vue_interface_scale ();
  float now= read_interface_scale ();
  if (now == was) return;
  interface_scale= now;
  float ratio= now / was;
  set_retina_factor (vue_drawing_factor ((float) primary_factor));
  iterator<SDL_Window*> it= iterate (Window_to_window);
  while (it->busy ()) {
    SDL_Window* sw= it->next ();
    vue_sdl_base_window_rep* win= (vue_sdl_base_window_rep*) Window_to_window [sw];
    if (win == NULL) continue;
#ifndef __EMSCRIPTEN__
    // (in the browser the page gives the canvas its size)
    if (!(SDL_GetWindowFlags (sw) & (SDL_WINDOW_FULLSCREEN | SDL_WINDOW_MAXIMIZED))) {
      SI min_w, min_h, max_w, max_h;
      win->get_size_limits (min_w, min_h, max_w, max_h);
      double f= win->size_points ();
      SDL_SetWindowMinimumSize (sw, max (sdl_points (min_w, f), 0), max (sdl_points (min_h, f), 0));
      SDL_SetWindowMaximumSize (sw, max (sdl_points (max_w, f), 0), max (sdl_points (max_h, f), 0));
      int w= 0, h= 0;
      SDL_GetWindowSize (sw, &w, &h);
      SDL_SetWindowSize (sw, max (1, (int) (w * ratio + 0.5f)),
                             max (1, (int) (h * ratio + 0.5f)));
    }
#endif
    win->update_density ();
  }
  int hx= 0, hy= 0;
  bool host_grows= false;
  if (the_host != NULL) {
    SDL_GetWindowPosition (the_host->sdl_win, &hx, &hy);
#ifndef __EMSCRIPTEN__
    host_grows= !(SDL_GetWindowFlags (the_host->sdl_win) &
                  (SDL_WINDOW_FULLSCREEN | SDL_WINDOW_MAXIMIZED));
#endif
  }
  for (int i= 0; i < N(virtual_windows); i++) {
    vue_virtual_window_rep* v= virtual_windows[i];
    v->update_density ();
    v->rescale (ratio, (float) hx, (float) hy, host_grows);
  }
  // (once all of them have their size: the first clamp notices the new
  // size of the host and clamps every window, see host_changed)
  for (int i= 0; i < N(virtual_windows); i++) virtual_windows[i]->clamp ();
  vue_simple_widget_rep::invalidate_all_editors ();
  gui_needs_relayout= true;
  gui_needs_update= true;
}

#ifdef __EMSCRIPTEN__
static const time_t web_frame_dt= 12; // the least time between two frames (ms)
#endif

#ifdef OS_MACOS
// the autorelease pools of the Objective-C runtime (as @autoreleasepool)
extern "C" void* objc_autoreleasePoolPush (void);
extern "C" void  objc_autoreleasePoolPop (void* pool);
#endif

static void
loop_iteration_body () {
  int& delay= loop_delay;
  time_t t1= 0, t2= 0;
  if (dismiss_finished_wait ()) gui_needs_update= true;
  vue_follow_icon_set (); // a change of the icon set shows at once
  vue_follow_interface_scale (); // and one of the interface scaling
  vue_follow_fonts (); // and a font which came late
  // and one of the glyphs (those of the GPU, and those of MuPDF)
  if (vue_gpu_follow_glyph_settings () | mupdf_follow_glyph_settings ()) {
    vue_simple_widget_rep::invalidate_all_editors ();
    gui_needs_update= true;
  }
#ifdef __EMSCRIPTEN__
  // The browser calls this once per frame (60 or 120 times a second), where
  // the desktop sleeps until an event comes or the pause ends (loop_wait,
  // the pause growing to a second while nothing happens). An iteration with
  // nothing to do laid out the windows and drew them again all the same:
  // some 7 ms a frame, and a canvas to composite, with the page idle. As
  // on the desktop, a frame does nothing until an event, a request of the
  // page or of TeXmacs (gui_needs_update, gui_needs_relayout, commands) or
  // the end of the pause, unless the last iteration was busy (a wheel
  // which glides, a transition, a repaint which was interrupted).
  {
    int pause= notifiers_active () ? min (delay, 40) : delay;
    if (gui_wait && !web_busy && !gui_needs_update && !gui_needs_relayout &&
        !request_partial_redraw && is_nil (cmd_list) &&
        SDL_PollEvent (NULL) == 0 && texmacs_time () - web_idle_since < pause)
      return;
  }
  // No more than some 60 frames a second. On a display of 120 Hz the
  // browser asks for a frame every 8 ms, and the whole canvas is drawn
  // again for each: with a large window the graphics card does not keep
  // up, the browser then holds the frames back for 70 to 90 ms at a time,
  // and a transition (a menu which drops in) stops halfway; the sooner
  // the more there is to draw, after 4 frames at an interface scaling of
  // 2 where it took 10. (web_frame_dt, 12 ms: every frame at 60 Hz, every
  // other one at 120 Hz.)
  {
    static time_t web_last_frame= 0;
    time_t now= texmacs_time ();
    if (now - web_last_frame < web_frame_dt) return;
    web_last_frame= now;
  }
  web_busy= false;
#endif
  uint64_t t_frame= vue_now (); // the whole iteration, wait included
  static time_t last_frame= 0; // the last full frame (see frame_wanted)
  bool active= false; // an event, or something moving by itself

  // the windows which left the screen a moment ago, see retire_sdl_window
  retire_windows (false);
  loop_turns++;

  // 1. process events
  if (script_pump) call ("gui-test-pump"); // may push synthetic events
  if (take_event ()) {
    active= true;
#ifdef __EMSCRIPTEN__
    web_more_events ();
#endif
  }
  if (transitions_running ()) {
    // a transition animates: keep the frames coming (paced, woken by events)
    gui_needs_update= true;
#ifdef __EMSCRIPTEN__
    web_busy= true;
#endif
    if (!loop_poll (NULL)) loop_wait (8);
  }
  if (vue_gpu_deferred) {
    // a window to draw as soon as its screen takes a frame again: at the
    // next refresh, whose display link wakes the loop up (Metal), else
    // after a pause of 2 ms; any event wakes it up too (the 20 ms are in
    // case no refresh comes)
    vue_gpu_deferred= false;
    gui_needs_update= true;
    if (!loop_poll (NULL)) loop_wait (vue_gpu_wakes_when_ready () ? 20 : 2);
  }
  if (wheel_step ()) {
    // keep the frames coming while the view moves by itself (or while a
    // stream of wheel events is being watched for a launch), paced at
    // 5 ms but woken up by any event: a plain sleep here added its
    // length to the latency of every wheel event
    gui_needs_update= true;
#ifdef __EMSCRIPTEN__
    web_busy= true;
#endif
    if (!loop_poll (NULL)) loop_wait (5);
  }

  if (gui_needs_update) {
    active= true;
    delay= 10;
    gui_wait= false;
    gui_needs_update= false;
  }
      
  // 2. wait for events on all channels
  // (always without a window: nothing else paces the loop then, which spun
  // at full speed while a server kept it going)
  if (gui_wait || nr_windows == 0) {
    // sleep until an event arrives, or at most 'delay' (the interpose
    // handler and the delayed Scheme commands need periodic calls; the
    // pause grows while nothing happens). A plain SDL_Delay here made the
    // first event after a pause wait for the end of the pause: up to 1 s
    // before a scroll started to move
    // sockets and pipes (plugins, the TeXmacs client/server) are polled
    // by the interpose handler (perform_select): keep the pause short
    // while any is open, they have no event of their own to wake us
    int pause= notifiers_active () ? min (delay, 40) : delay;
    uint64_t t_wait= vue_now ();
    loop_wait (pause);
    vue_profile_add (VP_WAIT, vue_now () - t_wait);
    delay += (delay/5);
    if (delay > 1000) delay= 1000;
  }

  // an iteration woken by the end of its pause, with nothing to show, lays
  // out and draws nothing (see frame_wanted); the interpose handler still
  // runs, and whatever it changes gets a frame at once
  bool quiet= !active && !frame_wanted () &&
              texmacs_time () - last_frame < vue_idle_frame_dt;

  // 3. process layout and handle events
  if (!quiet) {
    t2= texmacs_time ();
    uint64_t t_ns= vue_now ();
    process_layout ();
    vue_profile_add (VP_LAYOUT, vue_now () - t_ns);
    t1= t2; t2= texmacs_time ();
    if (DEBUG_VUE && t2 - t1 >= 30) debug_widgets << "layout took " << t2 - t1 << "ms" << LF;
  }
  
  // 4. exec commands if present
  uint64_t t_cmd= vue_now ();
  run_commands ();
  vue_profile_add (VP_COMMANDS, vue_now () - t_cmd);
  
  // 5. interpose
  uint64_t t_int= vue_now ();
  t2= texmacs_time ();
  deliver_focus (); // the changes of focus of the virtual windows
  apply_default_focus ();
  vue_simple_widget_rep::notify_resizes ();
  if (the_interpose_handler != NULL) the_interpose_handler ();
  if (nr_windows == 0) { gui_wait= true; return; }
  vue_profile_add (VP_INTERPOSE, vue_now () - t_int);
  t1= t2; t2= texmacs_time ();
  if (DEBUG_VUE && t2 - t1 >= 30) debug_widgets << "interpose took " << t2-t1 << "ms" << LF;

  if (quiet && !frame_wanted ()) { gui_wait= true; return; }
  last_frame= texmacs_time ();

  // the commands and the interpose handler may have replaced widgets
  // (menus, tools, dialogs): the render commands of the last layout would
  // draw freed widgets, so lay the windows out again first (a quiet
  // iteration has not laid them out yet)
  if (gui_needs_relayout || quiet) process_layout ();

  // 6. repaint all the editors
  uint64_t t_rep= vue_now ();
  t2= texmacs_time ();
  // The editors are repainted when no event is waiting, so that a burst
  // of input is handled before the pixels are computed. A trackpad
  // delivers its events faster than a frame is drawn, though, and its
  // stream never runs dry: the repaint then never got its turn for as
  // long as a swipe lasted and the page stood still. It is therefore
  // done anyway once it is older than vue_repaint_dt. When a present
  // shows the frame at once (Metal on macOS, by IOSurfaces, issue #988) it
  // is not put off at all: the events queued meanwhile were taken with the
  // one which started this turn (see take_event), and a repaint put off
  // for the next ones added up to 16 ms to the latency of a wheel event.
  static time_t last_repaint= 0;
  time_t now_rep= texmacs_time ();
  int n_events= SDL_PollEvent (NULL);
  bool at_once= gpu_presents_at_once ();
  if (n_events == 0 || request_partial_redraw || at_once ||
      now_rep - last_repaint >= vue_repaint_dt) {
    last_repaint= now_rep;
    request_partial_redraw= false;

    interrupted= false;
    interrupt_time= texmacs_time () + (100 / (n_events + 1));

    vue_simple_widget_rep::repaint_all ();
    // note that repaint can be interrupted if events are present
    //FIXME: we should redraw the focused editor first, then the others

    request_partial_redraw= interrupted;
  }
  vue_profile_add (VP_REPAINT, vue_now () - t_rep);
  t1= t2; t2= texmacs_time ();
  if (DEBUG_VUE && t2 - t1 >= 30) debug_widgets << "repaint took " << t2 - t1 << "ms" << LF;

  // 7. redraw the UI
  // the repaint runs the typesetter, which may execute Scheme and replace
  // widgets (a tool rebuilt from a document change, say): lay the windows
  // out again, or the interface would be drawn as it was before. A layout
  // which frees a widget asks for another one, hence the loop, bounded in
  // case one never settles; drawing commands which are one layout old is
  // safe, they hold their widgets (see render_ref).
  for (int pass= 0; gui_needs_relayout && pass < 4; pass++) process_layout ();
  uint64_t t_draw= vue_now ();
  vue_clay_ns= 0; vue_upload_ns= 0; vue_fill_ns= 0; vue_commands= 0;
  process_redraw ();
  vue_profile_add (VP_REDRAW, vue_now () - t_draw);
  vue_profile_add (VP_CLAY, vue_clay_ns);
  vue_profile_add (VP_FILL, vue_fill_ns);
  vue_profile_add (VP_UPLOAD, vue_upload_ns);
  vue_total_commands += vue_commands;
  t1= t2; t2= texmacs_time ();
  if (DEBUG_VUE && t2 - t1 >= 50) debug_widgets << "redraw took " << t2 - t1 << "ms" << LF;
  vue_profile_add (VP_FRAME, vue_now () - t_frame);
  vue_profile_frame ();
  frame_sync (); // the tabs, to the page
  gui_wait= true;
#ifdef __EMSCRIPTEN__
  web_idle_since= texmacs_time ();
#endif
}

void gui_start_loop () {
  // start the main loop
  if (is_headless ()) { headless_loop (); return; }
  request_partial_redraw= true;

  // FIXME: Don't typeset when resizing window

  // SDL_EVENT_QUIT asks TeXmacs to quit (see process_event), so SDL must
  // not send it when the last window is closed: that window may only be
  // hidden, and TeXmacs decides itself what closing it means
  SDL_SetHint (SDL_HINT_QUIT_ON_LAST_WINDOW_CLOSE, "0");
  SDL_AddEventWatch (&event_filter, NULL);
  script_init ();

#ifdef __EMSCRIPTEN__
  // The browser calls an iteration per animation frame and the loop may not
  // wait (loop_wait does nothing). Control does not come back: the stack is
  // unwound, which is why the server of TeXmacs_main is not on it there.
  emscripten_set_main_loop (loop_iteration, 0, true);
#else
  while (nr_windows > 0 || number_of_servers () > 0) {
#ifdef OS_MACOS
    // each turn of the loop has its pool: the objects which Metal and
    // AppKit give back autoreleased (the drawables of the windows, the
    // command buffers...) were released only by a pool which was never
    // drained. With a window wholly behind another, whose drawables the
    // system does not show, nextDrawable then waited a second at each
    // redraw (the cursor moved slowly) and made a new drawable each time:
    // 145 GB in three minutes, until macOS ran out of memory
    void* pool= objc_autoreleasePoolPush ();
    loop_iteration ();
    objc_autoreleasePoolPop (pool);
#else
    loop_iteration ();
#endif
  }
#endif
}

void process_layout () {
  // reset memory pools: the render commands of the previous layout are
  // about to be replaced, so what was held for them is released here (a
  // widget which left the widget tree meanwhile dies at this point)
  styled_strings= array<styled_string>();
  release_layout_widgets ();
  gui_needs_relayout= false; // widgets deleted while laying out are not drawn
  
  array<SDL_Window*> sl;
  iterator<SDL_Window*> it= iterate (Window_to_window);
  while (it->busy()) sl << it->next ();
  for (int i= 0; i < N(sl); i++) {
    if (!Window_to_window->contains (sl[i])) continue; // deleted meanwhile
    vue_window_rep *win= (vue_window_rep*) Window_to_window [sl[i]];
    win->process_layout ();
    delete_windows_later ();
  }
  // the virtual windows (single-window mode); the array may change while
  // they are laid out
  array<vue_virtual_window_rep*> vl= virtual_windows;
  array<int> vids;
  for (int i= 0; i < N(vl); i++) vids << vl[i]->id;
  for (int i= 0; i < N(vl); i++) {
    // (by the id taken before: a window deleted meanwhile, during the
    // layout of another one, is freed; the ids are never reused)
    if (!id_to_window->contains (vids[i])) continue;
    if (vl[i]->tab && vl[i]->shown && vl[i] != active_tab) continue; // hidden tab
    vl[i]->process_layout ();
    delete_windows_later ();
  }
}

void process_redraw () {
  iterator<SDL_Window*> it= iterate (Window_to_window);
  while (it->busy()) { // and then the other windows
    vue_window_rep *win= (vue_window_rep*) Window_to_window [it->next()];
    win->process_redraw ();
  }
}

static vue_window
get_window_from_ID (Uint32 ID) {
  SDL_Window *w= SDL_GetWindowFromID (ID);
  if (w == NULL) return NULL;
  vue_window win= (vue_window) Window_to_window [w];
  return win;
}

/******************************************************************************
* Scripted events (development aid)
*
* When TEXMACS_TEST_SCRIPT (or TEXMACS_VUE_SCRIPT) names a file, its lines
* are executed one by one (a line is executed only when no SDL event is
* pending). The driver is in Scheme, (check gui-script), which reads the
* file, runs its own commands (wait, scheme, idle, activate, expect, port,
* exit) and those below through gui_test_raw (script_exec here), at each
* turn of the loop (gui_test_pump); see docs/gui-scripting.md. Coordinates
* are in window points, relative to the content area of the target window:
*
*   window main                     the first window with an editor
*   window <substring of title>     select the target window (default: last created)
*   window #<id>                    select the target window by its id
*   move x y                        pointer motion
*   press x y [left|right|middle]   button down
*   release x y [left|right|middle] button up
*   click x y [left|right|middle] [n]  press followed by release; n: the
*                                   count of a double (2) or triple (3) click
*   wheel x y dx dy                 wheel event at (x, y)
*   key [S-][C-][A-][M-]<name>      key press, e.g. Return, Escape, Tab, Down,
*                                   with shift/control/option/command prefixes
*                                   ("_" for a space: Keypad_1)
*   key <key> <text>                the key with the text the system sends too
*   text <string>                   text input, one event per character
*   commit <string>                 text input, one event (an input method)
*   compose <text>                  composition of an input method (empty: end it)
*   focus                           pretend the target window got the keyboard focus
*   drop x y <path>|text:<text>     drag and drop of one item at that position
*   open <path>                     a file given by the system (the Finder, open -a)
*   repaint                         invalidate every editor (repaint from scratch)
*   snapshot <name>                 save the target window as <TEXMACS_VUE_SNAPSHOT>/<name>.png
*   resize w h                      resize the target window (points)
*   close                           ask to close the target window
*   tab <id>                        show the tab #id (single-window mode)
*   clipboard <text>                put the text (as TeXmacs text) on the
*                                   clipboard of the script (while a script
*                                   runs, the clipboard is its own)
******************************************************************************/

static void
script_init () {
  gui_test_start (); // TEXMACS_TEST_SCRIPT, or TEXMACS_VUE_SCRIPT
}

static bool script_no_target= false; // the last "window" command matched nothing

static vue_window
script_target () {
  if (script_no_target) return NULL; // the commands are skipped until a "window" matches
  if (script_win != NULL && id_to_window->contains (script_win->id))
    return script_win;
  return last_created_window;
}

// the SDL window which receives the events meant for win, and the position
// (x, y) in it: a virtual window gets them through its host, with the
// coordinates shifted, so that the routing of single-window mode is tested
static Uint32
script_window_id (vue_window win, float& x, float& y) {
  if (win->platform_window () != NULL)
    return SDL_GetWindowID ((SDL_Window*) win->platform_window ());
  vue_virtual_window_rep* v= dynamic_cast<vue_virtual_window_rep*> (win);
  if (v == NULL || the_host == NULL) return 0;
  float hx, hy, hw, hh;
  host_geometry (hx, hy, hw, hh);
  x += v->x - hx;
  y += v->y - hy;
  return SDL_GetWindowID (the_host->sdl_win);
}

static Uint32
script_window_id (vue_window win) {
  float x= 0, y= 0;
  return script_window_id (win, x, y);
}

static Uint8
script_button (array<string> a, int i) {
  if (N(a) > i && a[i] == "right") return SDL_BUTTON_RIGHT;
  if (N(a) > i && a[i] == "middle") return SDL_BUTTON_MIDDLE;
  return SDL_BUTTON_LEFT;
}

static void
script_push_button (vue_window win, float x, float y, Uint8 button, bool down,
                    int clicks= 1) {
  SDL_Event ev;
  SDL_zero (ev);
  ev.type= down ? SDL_EVENT_MOUSE_BUTTON_DOWN : SDL_EVENT_MOUSE_BUTTON_UP;
  ev.button.timestamp= SDL_GetTicksNS ();
  ev.button.windowID= script_window_id (win, x, y);
  ev.button.button= button;
  ev.button.down= down;
  ev.button.clicks= (Uint8) clicks;
  ev.button.x= x;
  ev.button.y= y;
  if (down) script_buttons |= SDL_BUTTON_MASK (button);
  else script_buttons &= ~SDL_BUTTON_MASK (button);
  SDL_PushEvent (&ev);
}

static void
script_push_motion (vue_window win, float x, float y) {
  SDL_Event ev;
  SDL_zero (ev);
  ev.type= SDL_EVENT_MOUSE_MOTION;
  ev.motion.timestamp= SDL_GetTicksNS ();
  ev.motion.windowID= script_window_id (win, x, y);
  ev.motion.state= script_buttons;
  ev.motion.x= x;
  ev.motion.y= y;
  SDL_PushEvent (&ev);
}

// one command of a script: 0 run, 1 run and the next one may follow in
// the same turn of the loop, 2 unknown (see gui_test_raw)
static int
script_exec (string line) {
  array<string> a= tokenize (line, " ");
  string cmd= a[0];
  vue_window win= script_target ();
  if (cmd == "window" && N(a) > 1) {
    string title= line (N(cmd)+1, N(line));
    // no match: the following commands are skipped rather than sent to
    // the previous target (e.g. closing the main window by mistake)
    script_win= NULL;
    iterator<int> it= iterate (id_to_window);
    while (it->busy ()) {
      vue_window w= (vue_window) id_to_window [it->next ()];
      if (title == "main") {
        // the editor (the first window which holds one), on every port
        if (vue_is_editor_window (w->content) &&
            (script_win == NULL || w->id < script_win->id)) script_win= w;
      }
      else if (title == "#" * as_string (w->id) ||
          occurs (title, w->name) || occurs (title, w->get_name ())) script_win= w;
    }
    script_no_target= (script_win == NULL);
    if (script_win == NULL) {
      cout << "vue script: no window matches " << title << "; there are";
      iterator<int> it2= iterate (id_to_window);
      while (it2->busy ()) {
        vue_window w= (vue_window) id_to_window [it2->next ()];
        cout << " #" << w->id << " [" << w->get_name () << "]"
             << (is_nil (w->content) ? string ("") : " " * w->content->type);
      }
      cout << LF;
    }
    else {
      SI wx, wy, ww, wh;
      script_win->get_position (wx, wy);
      script_win->get_size (ww, wh);
      cout << "vue script: window at " << wx/PIXEL << "," << -wy/PIXEL
           << " size " << ww/PIXEL << "x" << wh/PIXEL
           << (script_win->platform_window () == NULL ? " (virtual)" : "") << LF;
    }
    return 1;
  }
  if (cmd == "clipboard") {
    // the clipboard of the script (a script never reads or writes the
    // clipboard of the system): the text, as TeXmacs text (a paste from
    // the system gives it converted from plain text)
    script_clipboard (line (min (N(line), N(cmd)+1), N(line)));
    return 1;
  }
  if (cmd == "open" && N(a) > 1) {
    // "open <path>": a file given by the system (the Finder, open -a), as
    // SDL's delegate of the application sends it on macOS: a drop with no
    // window (#768). A relative path is taken from the current directory.
    // SDL keeps the pointer of the pushed event: one buffer for each of the
    // last 8 commands, so that several "open" in a row keep their paths
    static char obufs[8][1024];
    static int  onext= 0;
    char* obuf= obufs[onext]; onext= (onext + 1) % 8;
    string path= line (N(cmd) + 1, N(line)); // (as the system gives it)
    if (N(path) > 0 && path[0] != '/')
      path= concretize (url_pwd ()) * "/" * path;
    c_string cpath (path);
    int n= min ((int) strlen (cpath), 1023);
    for (int i= 0; i < n; i++) obuf[i]= ((char*) cpath)[i];
    obuf[n]= 0;
    SDL_Event ev;
    SDL_zero (ev);
    ev.type= SDL_EVENT_DROP_BEGIN;
    ev.drop.timestamp= SDL_GetTicksNS ();
    SDL_PushEvent (&ev);
    SDL_zero (ev);
    ev.type= SDL_EVENT_DROP_FILE;
    ev.drop.timestamp= SDL_GetTicksNS ();
    ev.drop.data= obuf;
    SDL_PushEvent (&ev);
    SDL_zero (ev);
    ev.type= SDL_EVENT_DROP_COMPLETE;
    ev.drop.timestamp= SDL_GetTicksNS ();
    SDL_PushEvent (&ev);
    return 0;
  }
  if (win == NULL) {
    // after a "window" which matched nothing: skipped, until one matches
    cout << "vue script: no window, skipped: " << line << LF;
    return 1;
  }
  if (cmd == "move" && N(a) > 2)
    script_push_motion (win, as_double (a[1]), as_double (a[2]));
  else if (cmd == "press" && N(a) > 2)
    script_push_button (win, as_double (a[1]), as_double (a[2]), script_button (a, 3), true);
  else if (cmd == "release" && N(a) > 2)
    script_push_button (win, as_double (a[1]), as_double (a[2]), script_button (a, 3), false);
  else if (cmd == "click" && N(a) > 2) {
    // the count of a double or triple click, as SDL gives it (the
    // presses before it are the script's own clicks)
    int clicks= (N(a) > 4 && is_int (a[4])) ? max (1, as_int (a[4])) : 1;
    script_push_motion (win, as_double (a[1]), as_double (a[2]));
    script_push_button (win, as_double (a[1]), as_double (a[2]), script_button (a, 3), true, clicks);
    script_push_button (win, as_double (a[1]), as_double (a[2]), script_button (a, 3), false, clicks);
  }
  else if (cmd == "wheel" && N(a) > 4) {
    SDL_Event ev;
    SDL_zero (ev);
    ev.type= SDL_EVENT_MOUSE_WHEEL;
    ev.wheel.timestamp= SDL_GetTicksNS ();
    float wx= as_double (a[1]), wy= as_double (a[2]);
    ev.wheel.windowID= script_window_id (win, wx, wy);
    ev.wheel.mouse_x= wx;
    ev.wheel.mouse_y= wy;
    ev.wheel.x= as_double (a[3]);
    ev.wheel.y= as_double (a[4]);
    // (no NSEvent behind it: see event_filter)
    wheel_scripted= true;
    SDL_PushEvent (&ev);
    wheel_scripted= false;
  }
  else if (cmd == "key" && N(a) > 1) {
    // "key [S-][C-][A-][M-]<SDL key name>": the prefixes are the shift,
    // control, option and command modifiers
    SDL_Event ev;
    SDL_zero (ev);
    string kn= a[1];
    SDL_Keymod mod= SDL_KMOD_NONE;
    while (N(kn) > 2 && kn[1] == '-') {
      if (kn[0] == 'S') mod |= SDL_KMOD_LSHIFT;
      else if (kn[0] == 'C') mod |= SDL_KMOD_LCTRL;
      else if (kn[0] == 'A') mod |= SDL_KMOD_LALT;
      else if (kn[0] == 'M') mod |= SDL_KMOD_LGUI;
      else break;
      kn= kn (2, N(kn));
    }
    // the names with spaces ("Keypad 1") are written with underscores
    c_string name (replace (kn, "_", " "));
    ev.type= SDL_EVENT_KEY_DOWN;
    ev.key.timestamp= SDL_GetTicksNS ();
    ev.key.windowID= script_window_id (win);
    ev.key.scancode= SDL_GetScancodeFromName (name);
    ev.key.key= SDL_GetKeyFromScancode (ev.key.scancode, SDL_KMOD_NONE, false);
    ev.key.mod= mod;
    ev.key.down= true;
    SDL_PushEvent (&ev);
    if (N(a) > 2) {
      // "key <name> <text>": the text which the system sends with the
      // key, at once (a digit of the keypad)
      static c_string ktext ("");
      ktext= c_string (a[2]);
      SDL_zero (ev);
      ev.type= SDL_EVENT_TEXT_INPUT;
      ev.text.timestamp= SDL_GetTicksNS ();
      ev.text.windowID= script_window_id (win);
      ev.text.text= ktext;
      SDL_PushEvent (&ev);
    }
  }
  else if (cmd == "text" && N(a) > 1) {
    // one text input event per (utf8) character, as SDL does. The events
    // keep pointers to the text: the characters of the line are kept
    // until the next "text" command, which comes once these events have
    // all been handled (the driver waits for an empty queue); a ring of
    // 64 slots was overwritten by a longer line before it was read
    static array<c_string> buffers;
    buffers= array<c_string> ();
    string txt= line (N(cmd)+1, N(line));
    int i= 0;
    while (i < N(txt)) {
      int start= i;
      // the length of the utf8 sequence from its lead byte
      unsigned char c= (unsigned char) txt[i];
      int len= (c < 0x80) ? 1 : (c >= 0xF0) ? 4 : (c >= 0xE0) ? 3 : (c >= 0xC0) ? 2 : 1;
      i= min (N(txt), start + len);
      buffers << c_string (txt (start, i));
      SDL_Event ev;
      SDL_zero (ev);
      ev.type= SDL_EVENT_TEXT_INPUT;
      ev.text.timestamp= SDL_GetTicksNS ();
      ev.text.windowID= script_window_id (win);
      ev.text.text= buffers[N(buffers) - 1];
      SDL_PushEvent (&ev);
    }
  }
  else if (cmd == "snapshot" && N(a) > 1) {
    snapshot_win= win;
    snapshot_name= a[1];
  }
  else if (cmd == "resize" && N(a) > 2)
    win->set_size (as_int (a[1]) * PIXEL, as_int (a[2]) * PIXEL);
  else if (cmd == "repaint") // every editor from scratch (checks the incremental paths)
    vue_simple_widget_rep::invalidate_all_editors ();
  else if (cmd == "focus") {
    // pretend the window got the keyboard focus (a test instance launched
    // while another application is in use never gets it)
    // (a virtual window: the host gets it, and that window the keys)
    vue_virtual_window_rep* v= dynamic_cast<vue_virtual_window_rep*> (win);
    if (v != NULL) { v->raise (); focus_virtual (v); }
    SDL_Event ev;
    SDL_zero (ev);
    ev.type= SDL_EVENT_WINDOW_FOCUS_GAINED;
    ev.window.timestamp= SDL_GetTicksNS ();
    ev.window.windowID= script_window_id (win);
    SDL_PushEvent (&ev);
  }
  else if (cmd == "commit" && N(a) > 1) {
    // the text committed by an input method: several characters in one
    // text input event
    static c_string ctext ("");
    ctext= c_string (line (N(cmd)+1, N(line)));
    SDL_Event ev;
    SDL_zero (ev);
    ev.type= SDL_EVENT_TEXT_INPUT;
    ev.text.timestamp= SDL_GetTicksNS ();
    ev.text.windowID= script_window_id (win);
    ev.text.text= ctext;
    SDL_PushEvent (&ev);
  }
  else if (cmd == "compose") {
    // the composition of an input method: "compose <text>" (no text ends it)
    static string composed; // SDL keeps the pointer: the string must live on
    composed= (N(a) > 1) ? line (N(cmd)+1, N(line)) : string ("");
    static c_string ctext ("");
    ctext= c_string (composed);
    SDL_Event ev;
    SDL_zero (ev);
    ev.type= SDL_EVENT_TEXT_EDITING;
    ev.edit.timestamp= SDL_GetTicksNS ();
    ev.edit.windowID= script_window_id (win);
    ev.edit.text= ctext;
    ev.edit.start= N(composed);
    ev.edit.length= 0;
    SDL_PushEvent (&ev);
  }
  else if (cmd == "drop" && N(a) > 3) {
    // "drop x y <path>" or "drop x y text:<text>": a synthetic drop of
    // one item, as the system sends it (begin, item, complete)
    static char buf[1024];
    string item= line (N(cmd) + N(a[1]) + N(a[2]) + 3, N(line));
    bool is_text= starts (item, "text:");
    if (is_text) item= item (5, N(item));
    c_string citem (item);
    int n= min ((int) strlen (citem), 1023);
    for (int i= 0; i < n; i++) buf[i]= ((char*) citem)[i];
    buf[n]= 0;
    float dx= as_double (a[1]), dy= as_double (a[2]);
    Uint32 wid= script_window_id (win, dx, dy);
    if (wid == 0) {
      // (a window 0 would be a file given by the system, see "open")
      cout << "vue script: no SDL window for the drop, skipped" << LF;
      return 0;
    }
    drop_scripted= true;
    SDL_Event ev;
    SDL_zero (ev);
    ev.type= SDL_EVENT_DROP_BEGIN;
    ev.drop.timestamp= SDL_GetTicksNS ();
    ev.drop.windowID= wid;
    SDL_PushEvent (&ev);
    SDL_zero (ev);
    ev.type= is_text ? SDL_EVENT_DROP_TEXT : SDL_EVENT_DROP_FILE;
    ev.drop.timestamp= SDL_GetTicksNS ();
    ev.drop.windowID= wid;
    ev.drop.x= dx;
    ev.drop.y= dy;
    ev.drop.data= buf;
    SDL_PushEvent (&ev);
    SDL_zero (ev);
    ev.type= SDL_EVENT_DROP_COMPLETE;
    ev.drop.timestamp= SDL_GetTicksNS ();
    ev.drop.windowID= wid;
    ev.drop.x= dx;
    ev.drop.y= dy;
    SDL_PushEvent (&ev);
  }

  else if (cmd == "tab" && N(a) > 1) {
    // show the tab (a window of an editor in single-window mode) #id
    vue_virtual_window_rep* t= find_tab (as_int (a[1]));
    if (t != NULL && t->shown) activate_tab (t);
    else cout << "vue script: no tab " << a[1] << LF;
  }
  else if (cmd == "close" && win->platform_window () == NULL)
    win->destroy_event (); // a virtual window: as its close box does
  else if (cmd == "close") {
    SDL_Event ev;
    SDL_zero (ev);
    ev.type= SDL_EVENT_WINDOW_CLOSE_REQUESTED;
    ev.window.timestamp= SDL_GetTicksNS ();
    ev.window.windowID= SDL_GetWindowID ((SDL_Window*) win->platform_window ());
    SDL_PushEvent (&ev);
  }
  else {
    cout << "vue script: unknown command " << line << LF;
    return 2;
  }
  return 0; // one command per loop iteration
}

/******************************************************************************
* The hooks of the tests (gui_test.hpp)
******************************************************************************/

// a text or an icon at the box b of the window being drawn, in the points
// of the window, those of the scripts (the layout is in pixels, density of
// them per point): "x\ty\tw\th\t<path>\t<text>"
static void
gt_record (Clay_BoundingBox b, string e) {
  float d= gt_render_win->density > 0 ? gt_render_win->density : 1.0f;
  gt_texts (gt_render_win->id)
    << (as_string ((int) (b.x / d)) * "\t" * as_string ((int) (b.y / d)) *
        "\t" * as_string ((int) (b.width / d)) * "\t" *
        as_string ((int) (b.height / d)) * "\t" * e);
}

bool   vue_testing= false;
string vue_test_context;
string vue_test_label;

void
vue_test_note_label (string s) {
  if (N(vue_test_label) == 0) vue_test_label= s;
}

// (nothing is made unless a script runs: the layout goes through it often)
with_test_context::with_test_context (const char* name): saved (NULL) {
  if (vue_testing) enter (string (name));
}

with_test_context::with_test_context (const string& name): saved (NULL) {
  if (vue_testing) enter (name);
}

void
with_test_context::enter (const string& name) {
  saved= tm_new<string> (vue_test_context);
  if (N(name) > 0)
    vue_test_context= N(*saved) == 0 ? name : *saved * " > " * name;
}

with_test_context::~with_test_context () {
  if (saved == NULL) return;
  vue_test_context= *saved;
  tm_delete (saved);
}

static void
gt_frame_start (vue_window win) {
  gt_render_win= win;
  if (script_pump && win != NULL) gt_texts (win->id)= array<string> ();
}

string gui_test_port () { return "vue"; }

int
gui_test_raw (string line) {
  line= trim_spaces (line);
  if (N(line) == 0) return 1;
  return script_exec (line);
}

bool
gui_test_busy () {
  // events, keys still to be given one per turn (a text committed at once),
  // or an animation (a menu which slides in: the places of its items change
  // until it ends)
  if (is_headless ()) return N(pending_keys) > 0; // (no SDL)
  return SDL_PollEvent (NULL) || N(pending_keys) > 0 || transitions_running ();
}

array<string>
gui_test_windows () {
  array<string> r;
  iterator<int> it= iterate (id_to_window);
  while (it->busy ()) {
    vue_window w= (vue_window) id_to_window [it->next ()];
    r << w->get_name ();
  }
  return r;
}

array<string>
gui_test_texts () {
  vue_window win= script_target ();
  if (win == NULL || !gt_texts->contains (win->id)) return array<string> ();
  return gt_texts [win->id];
}

void
gui_test_pump (bool on) {
  script_pump= on;
  vue_testing= on;
  // a script starts afresh, and leaves nothing behind
  script_win= NULL;
  script_no_target= false;
  script_buttons= 0;
  vue_test_forget_icons ();
  script_active= on; // the buttons are those the script holds (mouse_buttons)
  if (!on) gt_texts= hashmap<int,array<string> > (array<string> ());
}

// the state of the buttons and of the modifiers, as TeXmacs encodes it
static unsigned int
mouse_bits (Uint32 buttons, SDL_Keymod mods) {
  unsigned int state= 0;
  if ((buttons & SDL_BUTTON_LMASK) != 0)  state += 1;
  if ((buttons & SDL_BUTTON_MMASK) != 0)  state += 2;
  if ((buttons & SDL_BUTTON_RMASK) != 0)  state += 4;
  if ((buttons & SDL_BUTTON_X1MASK) != 0) state += 8;
  if ((buttons & SDL_BUTTON_X2MASK) != 0) state += 16;
  if ((mods & SDL_KMOD_SHIFT) != 0) state += 256;
  if ((mods & SDL_KMOD_CTRL)  != 0) state += 1024;
  if ((mods & SDL_KMOD_ALT)   != 0) state += 2048;
  if ((mods & SDL_KMOD_GUI)   != 0) state += 4096;
#ifdef OS_MACOS
  // a one button mouse: control and option with the button make a right
  // and a middle click, as in the Qt port (QTMWidget.cpp), which passes
  // the modifiers too. Only with the button: the lost-release check of the
  // widgets (gui_init_context) takes a bare control for a held button
  if ((buttons & SDL_BUTTON_LMASK) != 0) {
    if ((mods & SDL_KMOD_CTRL) != 0) state |= 4;
    if ((mods & SDL_KMOD_ALT)  != 0) state |= 2;
  }
#endif
  return state;
}

static Uint32
mouse_buttons () {
  float x, y;
#ifdef __EMSCRIPTEN__
  // in a browser the "global" state of SDL follows the mouse events of the
  // page, which a touch screen sends only once the finger is lifted (an
  // iPad): a tap was then a press with the buttons up, taken for a press
  // whose release went elsewhere (gui_init_context), and no menu item was
  // ever clicked. The state of the events SDL got counts the fingers, and
  // SDL gets the releases outside the canvas itself
  Uint32 buttons= SDL_GetMouseState (&x, &y);
#else
  Uint32 buttons= SDL_GetGlobalMouseState (&x, &y);
#endif
  if (script_active) buttons= script_buttons; // synthetic events
  return buttons;
}

static void update_mouse_state () {
  mouse_state= mouse_bits (mouse_buttons (), SDL_GetModState ());
}

static string
mouse_decode (unsigned int mstate) {
  // we check (mstate & 1) at last since it is usually set
  if (mstate & 2)       return "middle";
  else if (mstate & 4)  return "right";
  else if (mstate & 8)  return "up";
  else if (mstate & 16) return "down";
  else if (mstate & 1)  return "left";
  return "unknown";
}

SDL_Keycode 
postprocess_key_event (SDL_Scancode scancode, SDL_Keymod *current_mod, bool is_key_event) {
  SDL_Keycode out_key;

  // Test all combinations of shift and alt
  static SDL_Keymod combinations[4]= {
    SDL_KMOD_NONE,
    SDL_KMOD_SHIFT,
    SDL_KMOD_ALT,
    SDL_KMOD_SHIFT | SDL_KMOD_ALT
  };

  SDL_Keycode results[4];
  for (int i = 0; i < 4; i++) {
    results[i]= SDL_GetKeyFromScancode (scancode, combinations[i], is_key_event);
  }

  // Check if the base key (results[0]) is a modifier
  bool is_modifier = (results[0] == SDLK_LSHIFT   || results[0] == SDLK_RSHIFT ||
                      results[0] == SDLK_LCTRL    || results[0] == SDLK_RCTRL ||
                      results[0] == SDLK_LALT     || results[0] == SDLK_RALT ||
                      results[0] == SDLK_LGUI     || results[0] == SDLK_RGUI ||
                      results[0] == SDLK_LMETA    || results[0] == SDLK_RMETA ||
                      results[0] == SDLK_CAPSLOCK || results[0] == SDLK_NUMLOCKCLEAR ||
                      results[0] == SDLK_SCROLLLOCK);

  if (is_modifier) {
    return SDLK_UNKNOWN;
  }

  // Remove modifiers in current event are already used to compose key.
  // On macOS option composes a character, except in a shortcut: with
  // command or control it stays a modifier (M-A-x, A-C-x), as in the Qt
  // port; option+s with command was taken for the "ß" of M-ß
  bool fold_alt= true;
#ifdef OS_MACOS
  if ((*current_mod & (SDL_KMOD_CTRL | SDL_KMOD_GUI)) != 0) fold_alt= false;
#endif
  if (!fold_alt) {
    if ((*current_mod & SDL_KMOD_SHIFT) && (results[1] != results[0])) {
      *current_mod&= ~SDL_KMOD_SHIFT;
      out_key= results[1];
    }
    else out_key= results[0];
  }
  else if ( (*current_mod & SDL_KMOD_SHIFT) && (*current_mod & SDL_KMOD_ALT) && (results[3] != results[0])) {
    *current_mod&= ~(SDL_KMOD_SHIFT | SDL_KMOD_ALT);
    out_key= results[3];
  } else if ( (*current_mod & SDL_KMOD_ALT) && (results[2] != results[0])) {
    *current_mod&= ~SDL_KMOD_ALT;
    out_key= results[2];
  } else if ( (*current_mod & SDL_KMOD_SHIFT) && (results[1] != results[0])) {
    *current_mod&= ~SDL_KMOD_SHIFT;
    out_key= results[1];
  } else {
    out_key= results[0];
  }
  return out_key;
}

// While a popup window is visible it grabs the pointer: mouse events sent to
// other windows are redirected to the popup when the pointer is over it, and
// dropped otherwise (except for a button press, which dismisses the popup by
// reaching its target). This mimics the X11 grab which edit_mouse relies on.
static vue_window
visible_popup () {
  iterator<SDL_Window*> it= iterate (Window_to_window);
  while (it->busy ()) {
    SDL_Window* sw= it->next ();
    vue_window w= (vue_window) Window_to_window [sw];
    if (w->popup && !w->tooltip &&
        sdl_window_shown (sw)) return w;
  }
  return NULL;
}

static bool
popup_grab (vue_window& win, float& x, float& y, bool press) {
  vue_window pop= visible_popup ();
  if (pop == NULL || win == NULL || win == pop) return true;
  int wx, wy, px, py, pw, ph;
  SDL_GetWindowPosition ((SDL_Window*) win->platform_window (), &wx, &wy);
  SDL_GetWindowPosition ((SDL_Window*) pop->platform_window (), &px, &py);
  SDL_GetWindowSize ((SDL_Window*) pop->platform_window (), &pw, &ph);
  float sx= wx + x, sy= wy + y; // screen coordinates
  if (sx >= px && sx < px + pw && sy >= py && sy < py + ph) {
    win= pop;
    x= sx - px;
    y= sy - py;
    return true;
  }
  if (!press) return false;
  // a press outside dismisses the popup and reaches its target
  pop->set_visibility (false);
  return true;
}

// The pointer over a tooltip (a balloon of TeXmacs) is over the window under
// it, to which its events go, with (x, y) made relative to it: else the
// editor did not see the pointer go, and the balloon stayed, over the words
// which the pointer was then on (#399). win itself if it is no tooltip.
static vue_window
under_tooltip (vue_window win, float& x, float& y) {
  if (win == NULL || !win->tooltip) return win;
  SDL_Window* tw= (SDL_Window*) win->platform_window ();
  int tx= 0, ty= 0;
  SDL_GetWindowPosition (tw, &tx, &ty);
  // a tooltip of SDL (see making_tooltip), which the systems usually let
  // the pointer go through, is placed relative to its parent
  SDL_Window* parent= SDL_GetWindowParent (tw);
  if (parent != NULL && Window_to_window->contains (parent)) {
    x += tx; y += ty;
    return (vue_window) Window_to_window [parent];
  }
  float sx= tx + x, sy= ty + y; // screen coordinates
  SDL_Window* focus= SDL_GetKeyboardFocus ();
  SDL_Window* best= NULL;
  iterator<SDL_Window*> it= iterate (Window_to_window);
  while (it->busy ()) {
    SDL_Window* sw= it->next ();
    vue_window w= (vue_window) Window_to_window [sw];
    if (w->popup || !sdl_window_shown (sw)) continue;
    int wx, wy, ww, wh;
    SDL_GetWindowPosition (sw, &wx, &wy);
    SDL_GetWindowSize (sw, &ww, &wh);
    if (sx >= wx && sx < wx + ww && sy >= wy && sy < wy + wh &&
        (best == NULL || sw == focus)) best= sw;
  }
  if (best == NULL) return NULL;
  int bx, by;
  SDL_GetWindowPosition (best, &bx, &by);
  x= sx - bx;
  y= sy - by;
  return (vue_window) Window_to_window [best];
}

// a text of a drop, with its HTML when there is one (UTF-8): the HTML and the
// text are given to dropped-object (kbd-handlers.scm), which reads the one
// which the mode where the drop lands takes, as the Qt and Cocoa ports do
// (#927), when the editor takes the drop, not in the handler of the event
// (a long text takes long); a plain text alone (empty HTML) is read as a
// pasted one there (#918), and as names of files by the handlers which
// look for them (dropped-plain)
static void
drop_add_text (string html, string text) {
  if (N(html) == 0 && N(text) == 0) return;
  drop_doc << compound ("dropped-html", html, text);
}

// SDL gives a dropped text cut at its line breaks, one event a line (Cocoa,
// X11, Wayland, Windows: strtok on "\r\n", which also drops the empty
// lines): the lines of one drop, put together again when it is complete
static array<string> drop_lines;

static void
drop_add_lines () {
  if (N(drop_lines) == 0) return;
  string r;
  for (int i=0; i<N(drop_lines); i++) {
    if (i > 0) r << '\n';
    r << drop_lines[i];
  }
  drop_lines= array<string> ();
  drop_add_text ("", r);
}

// a file of a drop: images are inserted as such, everything else by name
static void
drop_add_file (string item) {
  // item: a path of the system, in Cork as the names in a document. It
  // names one file: a*b.png or a:b.png is not a pattern nor a list of
  // paths, which inserted it as text (#905); the picture is measured by
  // its name on the disk, in UTF-8
  url u= url_system_literal (item);
  string ext= locase_all (suffix (u));
  if (ext == "png" || ext == "jpg" || ext == "jpeg" || ext == "gif" ||
      ext == "tif" || ext == "tiff" || ext == "bmp" || ext == "svg" ||
      ext == "pdf" || ext == "ps" || ext == "eps") {
    string iw, ih;
    vue_pretty_image_size (url_system_literal (cork_to_utf8 (item)), iw, ih);
    drop_doc << tree (IMAGE, as_string (u), iw, ih, "", "");
  }
  else drop_doc << as_string (u);
}

// A file URL of the system as a path ("file:///a%20b" gives "/a b"); other
// URLs (tmfs://...) are left as they are. SDL gives the URLs of kAEGetURL
// (handleURLEvent:) as they come, and the files of application:openFile:
// as paths
static string
system_file_path (string s) {
  if (!starts (s, "file://")) return s;
  s= s (7, N(s));
  if (starts (s, "localhost/")) s= s (9, N(s));
  string r;
  for (int i= 0; i < N(s); i++)
    if (s[i] == '%' && i + 2 < N(s) && is_hex_digit (s[i+1]) &&
        is_hex_digit (s[i+2])) {
      r << (char) from_hexadecimal (s (i+1, i+3));
      i += 2;
    }
    else r << s[i];
  return r;
}

// The files given by the system, outside of any window: on macOS, SDL's
// delegate of the application turns the files of the Finder, the Dock and
// "open" (application:openFile:, and the URLs of kAEGetURL) into a drop
// with no window (windowID 0). They are opened as by the Cocoa and Qt
// ports, by load-buffer-from-system (tm-files.scm, #739), which reuses the
// untouched startup buffer, and otherwise opens a new window (#768)
static array<string> system_files;

static void
system_files_deliver () {
  for (int i= 0; i < N(system_files); i++) {
    if (DEBUG_VUE_EVENTS)
      debug_events << "file given by the system: " << system_files[i] << LF;
    // a path is taken as it is: a*b.tm or a:b.tm is not a pattern nor a
    // list of paths (#905); a url (tmfs://...) is parsed
    string f= system_files[i];
    url u= starts (f, "/")? url_system_literal (f): url_system (f);
    exec_delayed (scheme_cmd (list_object (symbol_object ("load-buffer-from-system"),
                                           object (u))));
  }
  system_files= array<string> ();
  gui_needs_update= true;
}

// the items of the drop, at (x, y) of win (points), to the editor there
static void
drop_deliver (vue_window win, float x, float y) {
  win= route_pointer (win, x, y, 3);
  if (win == NULL || N(drop_doc) == 0) { drop_doc= tree (CONCAT); return; }
  vue_input_state& in= win->input;
  in.mouse_action= "drop";
  in.mouse_time= texmacs_time ();
  in.mouse_x= (int) (x * win->density);
  in.mouse_y= (int) (y * win->density);
  in.mouse_ticket= ++drop_serial;
  // (the window under the pointer now, as route_pointer makes it for a
  // motion: the one it was over before leaves its hovered element)
  if (single_window_mode () && win != pointer_hover) {
    vue_window old= pointer_hover;
    pointer_hover= win;
    if (old != NULL) pointer_left (old);
  }
  // the element under the drop is the one under the pointer: no motion
  // comes while something is dragged (neither from the browser nor from
  // SDL), and the pointer was elsewhere, or out of the window, so that the
  // editor did not take the drop unless the pointer had been left on it
  {
    with_window frame (win);
    Clay_SetPointerState ((Clay_Vector2) { (float) in.mouse_x, (float) in.mouse_y },
                         false);
  }
  // a text alone as such, for dropped-object; with other items, read as
  // HTML (no port gives a text with files in one drop: SDL takes either;
  // this is in case one does)
  if (N(drop_doc) == 1 && is_compound (drop_doc[0], "dropped-html", 2))
    payloads (in.mouse_ticket)= drop_doc[0];
  else {
    for (int i=0; i<N(drop_doc); i++)
      if (is_compound (drop_doc[i], "dropped-html", 2))
        drop_doc[i]= as_tree (call ("dropped-html", drop_doc[i][0]->label,
                                    drop_doc[i][1]->label));
    payloads (in.mouse_ticket)= drop_doc;
  }
  if (DEBUG_VUE_EVENTS)
    debug_events << "drop of " << N(drop_doc) << " item(s) at "
                 << in.mouse_x << "," << in.mouse_y << LF;
  drop_doc= tree (CONCAT);
  gui_needs_update= true;
}

#ifdef __EMSCRIPTEN__
// The page (misc/wasm/files.js) asks: images dropped at (x, y) of the canvas
// (paths separated by newlines, in the file system of the page), and a
// document to open
extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_drop_files (float x, float y, const char* paths) {
  drop_doc= tree (CONCAT);
  array<string> l= tokenize (utf8_to_cork (string (paths)), "\n");
  for (int i= 0; i < N(l); i++)
    if (N(l[i]) > 0) drop_add_file (l[i]);
  if (the_host != NULL) drop_deliver (the_host, x, y);
}

// and a text dropped at (x, y) of the canvas, with the HTML of the drop
// (text/html and text/plain of its DataTransfer, UTF-8; empty when it has
// none): SDL gives the plain text alone (#927)
extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_drop_text (float x, float y, const char* html, const char* text) {
  drop_doc= tree (CONCAT);
  drop_add_text (string (html), string (text));
  if (the_host != NULL) drop_deliver (the_host, x, y);
}

static vue_virtual_window_rep* find_tab_of (widget w);
static void activate_tab (vue_virtual_window_rep* v);

// a Scheme command from the page (its tests, and its console:
// _vue_web_scheme (stringToUTF8OnStack ("(...)")) under withStackSave),
// run by the loop as the delayed commands are
// The text of a Scheme command in the encoding of TeXmacs: the characters
// which are not ASCII in Cork, the others as they are (utf8_to_cork makes
// "<" and ">" symbols of their own: (url->string u) became url-<gtr>string)
static string
web_scheme_text (string s) {
  string r;
  int i= 0, n= N(s);
  while (i < n) {
    if (((unsigned char) s[i]) < 128) { r << s[i]; i++; continue; }
    int j= i + 1;
    while (j < n && (((unsigned char) s[j]) & 0xC0) == 0x80) j++;
    r << utf8_to_cork (s (i, j));
    i= j;
  }
  return r;
}

// a plugin which is a Web Worker sent something (misc/wasm/workers.js): the
// loop, which sleeps while nothing happens, takes it at its next pass (the
// interpose handler of the server, process_all_workers)
extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_wake () {
  gui_needs_update= true;
}

extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_scheme (const char* cmd) {
  exec_delayed (scheme_cmd (web_scheme_text (string (cmd))));
  gui_needs_update= true;
}

// The composition of the browser (misc/wasm/ime.js): SDL has no input method
// on the web (its text comes from keypress events, one character each), and
// a dead key, the accents of a Mac or a CJK input method compose in a hidden
// text area of the page instead. Its composition comes here as the pre-edit
// of SDL (SDL_EVENT_TEXT_EDITING, shown by the editor as the Qt port does),
// its committed text as text input (one key per character, see
// SDL_EVENT_TEXT_INPUT): commit 0, the text being composed (empty: none),
// commit 1, the text composed. SDL keeps the pointers of the events: their
// texts live in a ring of buffers.
static const char*
web_compose_text (string s) {
  static c_string ring[16];
  static int next= 0;
  next= (next + 1) % 16;
  ring[next]= c_string (s);
  return (const char*) (char*) ring[next];
}

static void
web_push_editing (SDL_WindowID id, string text) {
  SDL_Event ev;
  SDL_zero (ev);
  ev.type= SDL_EVENT_TEXT_EDITING;
  ev.edit.timestamp= SDL_GetTicksNS ();
  ev.edit.windowID= id;
  ev.edit.text= web_compose_text (text);
  // the cursor at the end of the composition (in characters)
  int n= 0;
  for (int i= 0; i < N(text); i++)
    if ((((unsigned char) text[i]) & 0xC0) != 0x80) n++;
  ev.edit.start= n;
  ev.edit.length= 0;
  SDL_PushEvent (&ev);
}

extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_compose (const char* text, int commit) {
  SDL_Window* w= SDL_GetKeyboardFocus ();
  SDL_WindowID id= (w != NULL) ? SDL_GetWindowID (w) : 0;
  string t (text);
  if (!commit) web_push_editing (id, t);
  else {
    web_push_editing (id, "");
    if (N(t) > 0) {
      SDL_Event ev;
      SDL_zero (ev);
      ev.type= SDL_EVENT_TEXT_INPUT;
      ev.text.timestamp= SDL_GetTicksNS ();
      ev.text.windowID= id;
      ev.text.text= web_compose_text (t);
      SDL_PushEvent (&ev);
    }
  }
  gui_needs_update= true;
}

// TeXmacs.scheme (misc/wasm/javascript.js): a Scheme expression evaluated
// now, for the JavaScript of the page, its value as text in UTF-8 (a string
// as it is, the rest as object->string writes it, an error as (error ...)).
// Only out of TeXmacs: from an event, a timer or a promise of the page, not
// from code which TeXmacs runs. The text stays until the next call.
extern "C" EMSCRIPTEN_KEEPALIVE const char*
vue_web_scheme_eval (const char* cmd) {
  static char* last= NULL;
  string expr= "(let ((r (catch #t (lambda () (begin " *
               web_scheme_text (string (cmd)) *
               "\n)) (lambda args (cons 'error args)))))"
               " (if (string? r) r (object->string r)))";
  string r;
  try {
    object o= eval (expr);
    r= is_string (o) ? as_string (o) : string ("");
  }
  catch (string msg) { // an error of TeXmacs (see loop_iteration)
    handle_exceptions ();
    r= "(error " * scm_quote (msg) * ")";
  }
  if (last != NULL) tm_delete_array (last);
  // (text, whose newlines and tabs stay newlines and tabs: #439)
  last= as_charp (cork_text_to_utf8 (r));
  gui_needs_update= true;
  return last;
}

// a document of the page is shown in its tab if it has one, else opened in
// a new one (a new window of TeXmacs)
extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_open_document (const char* path) {
  // (a path of the page's files is taken as it is: a*b.tm or a:b.tm is
  // not a pattern nor a list of paths, #905)
  // (in UTF-8, the encoding of the names of files, as the files given by
  // the system, system_files_deliver)
  string p (path);
  url u= starts (p, "/")? url_system_literal (p): url_system (p);
  try {
    array<url> ws= buffer_to_windows (u);
    for (int i= 0; i < N(ws); i++) {
      tm_window tw= concrete_window (ws[i]);
      vue_virtual_window_rep* t= (tw != NULL) ? find_tab_of (tw->win) : NULL;
      if (t != NULL) { activate_tab (t); gui_needs_update= true; return; }
    }
  }
  catch (string msg) { handle_exceptions (); } // (see loop_iteration)
  exec_delayed (scheme_cmd (list_object (symbol_object ("load-buffer-in-new-window"),
                                         object (u))));
  gui_needs_update= true;
}

// the document of a tab, for the page (the menu of a tab, frame.js, which
// moves it to a new tab of the browser): its file in UTF-8, or "" (the text
// stays until the next call)
extern "C" EMSCRIPTEN_KEEPALIVE const char*
vue_web_tab_document (int id) {
  static char* last= NULL;
  string r;
  try {
    vue_virtual_window_rep* t= find_tab (id);
    array<url> ws= windows_list ();
    for (int i= 0; t != NULL && i < N(ws); i++) {
      tm_window tw= concrete_window (ws[i]);
      if (tw != NULL && find_tab_of (tw->win) == t) {
        r= as_string (window_to_buffer (ws[i]));
        break;
      }
    }
  }
  catch (string msg) { handle_exceptions (); } // (see loop_iteration)
  if (last != NULL) tm_delete_array (last);
  last= as_charp (cork_to_utf8 (r));
  return last;
}
#endif
// The wheel with control (command on macOS) alone zooms the editor rather
// than scrolling it, as in the Qt port (QTMWidget::wheelEvent): by the
// sixteenth root of the displacement (in degrees for a notch of a wheel, in
// points for a trackpad) for each event. It is the editor with the keyboard
// focus in the window under the pointer, which is the current one when the
// window is. Returns true if the event was used; not when the editor
// captures the wheel.
static bool
wheel_zooms (vue_window win, double y, const qt_wheel_record* rec,
             double px, double py) {
#ifdef OS_MACOS
  const SDL_Keymod zoom_mod= SDL_KMOD_GUI;
#else
  const SDL_Keymod zoom_mod= SDL_KMOD_CTRL;
#endif
#if !defined(__EMSCRIPTEN__)
  // control alone (command on macOS), as Qt has it (during a gesture and
  // its momentum on macOS)
  (void) zoom_mod;
  if (!qt_wheel_zooms (wheel_mods)) return false;
  // and over the editor, as in Qt only a QTMWidget zooms: elsewhere (a
  // menu, a list, a dialog: a QScrollArea in Qt) command pages
  if (vue_simple_widget_rep* ed=
        dynamic_cast<vue_simple_widget_rep*> (win->kbd_focus.rep)) {
    with_window frame (win);
    Clay_SetPointerState ((Clay_Vector2) { (float) px, (float) py }, false);
    if (!Clay_PointerOver (CLAY_IDI ("simple_widget", ed->id))) return false;
  }
#else
  (void) px; (void) py;
  const SDL_Keymod all= SDL_KMOD_SHIFT | SDL_KMOD_CTRL | SDL_KMOD_ALT | SDL_KMOD_GUI;
  SDL_Keymod mods= SDL_GetModState () & all;
  if (mods == 0 || (mods & ~zoom_mod) != 0) return false;
#endif
  if (dynamic_cast<vue_simple_widget_rep*> (win->kbd_focus.rep) == NULL) return false;
  // as in Qt, the editor gets the wheel when it captures it (graphics)
  if (as_bool (call ("wheel-capture?"))) return false;
  if (rec != NULL) {
    // as QTMWidget::wheelEvent with the deltas of -[QNSView scrollWheel:]
    // (those of a cancelled gesture are zeroes), as the Cocoa port does
    double f= 0;
    if (!rec->cancelled)
      f= qt_wheel_zoom (qt_wheel_mac_pixels (rec->sx, rec->precise),
                        qt_wheel_mac_pixels (rec->sy, rec->precise),
                        qt_wheel_mac_angle (rec->sx, rec->dx, rec->precise),
                        qt_wheel_mac_angle (rec->sy, rec->dy, rec->precise));
    if (f == 0 || fabs (f) <= 1.0) return true;
    string cmd= (f > 0 ? "(zoom-in " : "(zoom-out ") * as_string (fabs (f)) * ")";
    exec_delayed (scheme_cmd (cmd));
    return true;
  }
#if !defined(OS_MACOS) && !defined(__EMSCRIPTEN__)
  {
    // Linux and Windows, as QTMWidget::wheelEvent: by the pixel delta, which
    // Qt has for the fingers on Wayland (their pixels, ten a unit of SDL)
    // and under X11 for a touchpad of synaptics (its increment above 15),
    // which SDL does not let us know: there by the degrees, as for the
    // others, else by the angle delta in degrees
    bool x11= wheel_x11_driver ();
    const char* d= SDL_GetCurrentVideoDriver ();
    bool wayland= (d != NULL && strcmp (d, "wayland") == 0);
    int pix= 0;
    if (wayland && y != floor (y) && !wheel_in_eighths (y))
      pix= (int) (10.0 * y + (y >= 0 ? 0.5 : -0.5));
    double f= qt_wheel_zoom (0, pix, 0, qt_wheel_unit_angle (y, x11));
    if (f == 0 || fabs (f) <= 1.0) return true;
    string cmd= (f > 0 ? "(zoom-in " : "(zoom-out ") * as_string (fabs (f)) * ")";
    exec_delayed (scheme_cmd (cmd));
    return true;
  }
#endif
  if (y == 0) return true; // a sideways wheel does not scroll either
  // (where a unit of a trackpad is a notch, its fractions zoom as a wheel)
  double m= (y == floor (y) || wheel_units_are_notches ()) ? 15.0 * fabs (y)
                                                          : wheel_precise_step * fabs (y);
  double f= pow (max (m, 1.0), 1.0 / 16.0);
  if (f <= 1.0) return true;
  string cmd= (y > 0 ? "(zoom-in " : "(zoom-out ") * as_string (f) * ")";
  exec_delayed (scheme_cmd (cmd));
  return true;
}

/******************************************************************************
* Touch screens
*
* SDL makes a mouse of the first finger (SDL_TOUCH_MOUSEID): its press, its
* moves and its release. As such a dragged finger selected text, and no
* document could be scrolled without a mouse or a trackpad (an iPad). Here
* the press of a finger is kept until it is known what the finger does:
* - lifted where it was put down, it is a click: the press and the release
*   are queued again, one after the other, for the widgets (each one has a
*   pass of its own, see take_event);
* - moved by more than touch_slop first, it drags the view under it, as two
*   fingers on a trackpad do, and glides when it is lifted while moving
*   (touch_scroll); the press and the release never reach the widgets;
* - resting touch_hold first and then moved, it is a mouse with its button
*   pressed: it selects, or drags a scroll bar;
* - put down on the thumb of a scroll bar, it is a mouse at once: it drags
*   the thumb (it panned the view, in the opposite direction).
******************************************************************************/

static const float touch_slop= 8.0;   // points: still a tap
static const Uint64 touch_hold= 400;  // ms: a press which then drags
static const Uint64 touch_rest= 60;   // ms: a finger lifted after resting does not glide

static struct {
  bool down= false;     // a finger is on the screen
  bool scrolling= false;
  bool dragging= false; // the press has been given to the widgets
  int  replays= 0;      // button events queued again, which pass the filter
  float x0= 0, y0= 0, lx= 0, ly= 0;
  Uint64 t0= 0, tlast= 0;
  SDL_Event press;
} finger;

static bool
is_touch_mouse (SDL_Event* event) {
  switch (event->type) {
    case SDL_EVENT_MOUSE_BUTTON_DOWN:
    case SDL_EVENT_MOUSE_BUTTON_UP:
      return event->button.which == SDL_TOUCH_MOUSEID;
    case SDL_EVENT_MOUSE_MOTION:
      return event->motion.which == SDL_TOUCH_MOUSEID;
    default:
      return false;
  }
}

// is the point (x, y) of the window (points) on the thumb of a scroll bar
// of its last layout?
static bool
touch_on_bar (vue_window win, float x, float y) {
  if (N(win->input.bar_zones) == 0) return false;
  with_window frame (win);
  float px= x * win->density, py= y * win->density;
  for (int i=0; i<N(win->input.bar_zones); i++) {
    Clay_ElementData d= Clay_GetElementData ((Clay_ElementId) { .id= win->input.bar_zones[i] });
    Clay_BoundingBox b= d.boundingBox;
    if (d.found && px >= b.x && px < b.x + b.width && py >= b.y && py < b.y + b.height)
      return true;
  }
  return false;
}

// true when the event has been taken (process_event does nothing more)
static bool
touch_filter (SDL_Event* event) {
  if (!is_touch_mouse (event)) return false;
  bool button= (event->type != SDL_EVENT_MOUSE_MOTION);
  if (button && finger.replays > 0) { finger.replays--; return false; }
  if (event->type == SDL_EVENT_MOUSE_BUTTON_DOWN) {
    if (event->button.button != SDL_BUTTON_LEFT) return false;
    finger.down= true;
    finger.scrolling= finger.dragging= false;
    finger.x0= finger.lx= event->button.x;
    finger.y0= finger.ly= event->button.y;
    finger.t0= finger.tlast= SDL_NS_TO_MS (event->button.timestamp);
    finger.press= *event;
    vue_window win= get_window_from_ID (event->button.windowID);
    float x= event->button.x, y= event->button.y;
    win= route_pointer (win, x, y, 3);
    if (win) touch_stop_glide (win);
    if (win && touch_on_bar (win, x, y)) {
      finger.dragging= true; // the moves and the release go through too
      return false;
    }
    return true;
  }
  if (!finger.down || finger.dragging) {
    if (event->type == SDL_EVENT_MOUSE_BUTTON_UP) finger.down= false;
    return false;
  }
  Uint64 now= SDL_NS_TO_MS (button ? event->button.timestamp
                                   : event->motion.timestamp);
  if (event->type == SDL_EVENT_MOUSE_MOTION) {
    float x= event->motion.x, y= event->motion.y;
    if (!finger.scrolling) {
      if (hypot (x - finger.x0, y - finger.y0) < touch_slop) return true;
      if (now - finger.t0 >= touch_hold) {
        // a press, then a drag: the press now, in this pass, before the
        // moves already queued (the editor drags only after a press), and
        // alone in it (touch_unbatch); the moves which follow are the drag
        finger.dragging= true;
        finger.replays++;
        SDL_Event press= finger.press;
        process_event (&press);
        touch_unbatch= true;
        return true;
      }
      finger.scrolling= true;
    }
    vue_window win= get_window_from_ID (event->motion.windowID);
    float wx= finger.x0, wy= finger.y0; // the view under the finger scrolls
    win= route_pointer (win, wx, wy, 3);
    if (win) {
      vue_input_state& in= win->input;
      in.mouse_x= (int) (wx * win->density);
      in.mouse_y= (int) (wy * win->density);
      touch_scroll (win, x - finger.lx, y - finger.ly, event->motion.timestamp);
    }
    finger.lx= x; finger.ly= y;
    finger.tlast= now;
    return true;
  }
  // the release
  finger.down= false;
  if (finger.scrolling) {
    // a finger which rested before it was lifted does not glide
    if (now - finger.tlast > touch_rest) {
      vue_window win= get_window_from_ID (event->button.windowID);
      float wx= finger.x0, wy= finger.y0;
      win= route_pointer (win, wx, wy, 3);
      if (win) win->input.wheel_est_x= win->input.wheel_est_y= 0;
    }
    return true;
  }
  // a tap: the press and the release, each in a pass of its own
  finger.replays += 2;
  SDL_PushEvent (&finger.press);
  SDL_Event release= *event;
  SDL_PushEvent (&release);
  return true;
}

void
process_event (SDL_Event *event) {
  // note: events are stored in the input state of their window and cleared
  // once that window has been laid out (see gui_finalize_context)
  vue_window win;
  if (touch_filter (event)) return;
  if (DEBUG_VUE_EVENTS && event->type != SDL_EVENT_MOUSE_MOTION)
    sdl_log_event (event);
  if (vue_file_watch_event != 0 && event->type == vue_file_watch_event) {
    if (vue_commands_open) file_watch_dispatch ();
    return;
  }
  if (vue_dialog_event != 0 && event->type == vue_dialog_event) {
    // the result of a file dialog, pushed by its callback (which may run
    // on another thread): the command runs here, on the main thread
    vue_dialog_finish ((vue_dialog_result*) event->user.data1,
                       (char*) event->user.data2, event->user.code);
    return;
  }
  switch (event->type) {
    case SDL_EVENT_QUIT:
      // the Quit of the application menu or of the Dock, a signal: as the
      // Quit of TeXmacs, which asks about the unsaved documents (SDL does
      // not send it any more when the last window closes, gui_start_loop)
      exec_delayed (scheme_cmd ("(safely-quit-TeXmacs)"));
      break;
    case SDL_EVENT_WINDOW_CLOSE_REQUESTED:
      win= get_window_from_ID (event->window.windowID);
      if (win) win->destroy_event();
      break;
    case SDL_EVENT_WINDOW_MOUSE_LEAVE:
      // popup menus are dismissed as soon as the pointer leaves them (not
      // the tooltips, which TeXmacs closes: one hidden here stayed open
      // for it, and was not shown again)
      win= get_window_from_ID (event->window.windowID);
      if (win && win->tooltip) break;
      if (win && win->popup) win->set_visibility (false);
      else if (win) {
        // no element is under the pointer any more (no hovered button left
        // highlighted behind); an element being dragged stays active and
        // keeps the last position inside the window, so that it freezes
        // there instead of jumping to an extreme
        with_window frame (win);
        Clay_SetPointerState ((Clay_Vector2) { -1, -1 }, false);
        win->input.mouse_action= "move";
        win->input.mouse_time= texmacs_time ();
        // nor of the virtual window it was over (single-window mode)
        if (is_host (win) && pointer_hover != win) pointer_left (pointer_hover);
        if (is_host (win)) pointer_hover= NULL;
      }
      break;
    case SDL_EVENT_SYSTEM_THEME_CHANGED:
    {
      // the system switched between its light and dark appearance: the
      // widgets follow it when the preference does not force a theme
      string pref= get_preference ("gui theme", "default");
      if (pref != "light" && pref != "dark") {
        set_vue_theme (pref);
        gui_needs_relayout= true;
        vue_simple_widget_rep::invalidate_all_editors ();
      }
      break;
    }
    case SDL_EVENT_DISPLAY_ADDED:
    case SDL_EVENT_DISPLAY_REMOVED:
    case SDL_EVENT_DISPLAY_DESKTOP_MODE_CHANGED:
    case SDL_EVENT_DISPLAY_CONTENT_SCALE_CHANGED:
      // the factor of the points of the primary display (see points_factor)
      update_display_points ();
      break;
    case SDL_EVENT_WINDOW_SHOWN:
    case SDL_EVENT_WINDOW_DISPLAY_CHANGED:
    case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED:
    case SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED:
      // the window moved to a display of another density: the layout and
      // the backing stores of its editors follow (their pixel size changes
      // with the density, which the repaint notices); shown, it takes the
      // factor of the points of its display (follow_display, from
      // update_density), known on Wayland only then
      win= get_window_from_ID (event->window.windowID);
      if (win) {
        int was= win->retina;
        win->update_density ();
        if (win->retina != was) {
          with_window frame (win);
          vue_simple_widget_rep::invalidate_all_editors ();
          gui_needs_relayout= true;
        }
      }
      break;
    case SDL_EVENT_WINDOW_EXPOSED:
      // a new frame is wanted (the loop draws the windows after any event,
      // see vue_sdl_gpu_window_rep::exposed)
      win= get_window_from_ID (event->window.windowID);
      if (win) win->exposed ();
      break;
    case SDL_EVENT_WINDOW_FOCUS_GAINED:
    case SDL_EVENT_WINDOW_FOCUS_LOST:
      // tell the focused widget of the window (e.g. the editor, which hides
      // its cursor) whether the window has the keyboard focus
      win= get_window_from_ID (event->window.windowID);
      if (win) notify_window_focus (route_keys (win), event->type == SDL_EVENT_WINDOW_FOCUS_GAINED);
      // (its decorations are drawn again, see vue_sdl_gpu_window_rep::exposed)
      if (win) win->exposed ();
      break;
    case SDL_EVENT_MOUSE_BUTTON_DOWN:
    case SDL_EVENT_MOUSE_BUTTON_UP:
    {
      // Control and a click on a Mac, in a browser: the browser makes it a
      // right click, but only the press (button 2, with a "contextmenu");
      // the release is of the left button. That release ends the right
      // click, or it would never end (and a widget would see a right press
      // then a left release: no click at all)
      static bool right_from_left= false;
      if (event->type == SDL_EVENT_MOUSE_BUTTON_DOWN)
        right_from_left= (event->button.button == SDL_BUTTON_RIGHT &&
                          (SDL_GetModState () & SDL_KMOD_CTRL) != 0);
      else if (right_from_left && event->button.button == SDL_BUTTON_LEFT) {
        event->button.button= SDL_BUTTON_RIGHT;
        right_from_left= false;
      }
      update_mouse_state ();
      win= get_window_from_ID (event->button.windowID);
      float bx= event->button.x, by= event->button.y;
      win= under_tooltip (win, bx, by);
      bool down= (event->button.type == SDL_EVENT_MOUSE_BUTTON_DOWN);
      if (down) mouse_presses++;
      if (down) dismiss_wait_indicator ();
      win= route_pointer (win, bx, by, down ? 1 : 2);
      if (win && popup_grab (win, bx, by, down)) {
        // the button of the event, whatever the state says by now (a
        // release comes with the button already up), with the modifiers
        // which make it another button (see mouse_bits)
        unsigned int bits= mouse_bits (mouse_buttons () | SDL_BUTTON_MASK (event->button.button),
                                       SDL_GetModState ());
        string action= (down ? "press-" : "release-") * mouse_decode (bits);
        vue_input_state& in= win->input;
        in.mouse_action= action;
        if (down) in.mouse_clicks= max (1, (int) event->button.clicks);
        in.mouse_time= texmacs_time();
        in.mouse_x= (int) (bx * win->density);
        in.mouse_y= (int) (by * win->density);
        with_window frame (win);
        Clay_SetPointerState ((Clay_Vector2) { (float) in.mouse_x, (float) in.mouse_y },
                             (event->button.button == SDL_BUTTON_LEFT) &&
                             (event->button.type == SDL_EVENT_MOUSE_BUTTON_DOWN));
      }
      break;
    } // case SDL_EVENT_MOUSE_BUTTON_DOWN:
    case SDL_EVENT_MOUSE_WHEEL:
    {
      // the NSEvent of the wheel event, taken before anything returns, so
      // that no record outlives its event (see qt_wheel_queue)
      qt_wheel_record rec;
      bool has_rec= false;
#ifdef OS_MACOS
      has_rec= vue_mac_wheel_take (event->wheel.reserved, rec);
#endif
      update_mouse_state ();
      // nor does any widget see an event which Qt drops (the end of a
      // gesture which a momentum follows), also no zoom
      if (has_rec && rec.ignored) break;
      wheel_mods= wheel_latch.update (has_rec ? rec.mods : wheel_sdl_mods (),
                                      has_rec && rec.momentum);
#ifdef OS_MACOS
      // the modifiers which an editor capturing the wheel gets, as Qt's
      // wheel_state (QTMWidget.cpp) reads those of the event: the latched
      // ones (command is control for Qt, GUI for SDL)
      mouse_state= mouse_bits (mouse_buttons (), (SDL_Keymod)
        (((wheel_mods & QT_WHEEL_SHIFT) ? SDL_KMOD_SHIFT : 0) |
         ((wheel_mods & QT_WHEEL_CONTROL) ? SDL_KMOD_GUI : 0) |
         ((wheel_mods & QT_WHEEL_ALT) ? SDL_KMOD_ALT : 0) |
         ((wheel_mods & QT_WHEEL_META) ? SDL_KMOD_CTRL : 0)));
#endif
      if (DEBUG_VUE_EVENTS)
        SDL_Log ("Window %d got wheel event %f %f (stamp %llu%s)",
                 event->wheel.windowID, event->wheel.x, event->wheel.y,
                 (unsigned long long) event->wheel.timestamp,
                 wheel_stamp_of_x (event->wheel.timestamp) ? " ms, X server" : " ns");
      win= get_window_from_ID (event->wheel.windowID);
      float wx= event->wheel.mouse_x, wy= event->wheel.mouse_y;
      win= under_tooltip (win, wx, wy);
      win= route_pointer (win, wx, wy, 3);
      if (win && wheel_zooms (win, event->wheel.y, has_rec ? &rec : NULL,
                              wx * win->density, wy * win->density)) break;
      if (win) {
        vue_input_state& in= win->input;
        in.mouse_time= texmacs_time();
        in.mouse_x= (int) (wx * win->density);
        in.mouse_y= (int) (wy * win->density);
        wheel_record= has_rec ? &rec : NULL;
        wheel_event (win, event->wheel.x, event->wheel.y, in.mouse_time,
                     event->wheel.timestamp); // see "Scrolling with the wheel"
        wheel_record= NULL;
      }
      break;
    } // case SDL_EVENT_MOUSE_WHEEL:
    case SDL_EVENT_MOUSE_MOTION:
    {
      close_help_balloon (); // it lives until the pointer or a key moves
      update_mouse_state ();
      // a finger sends a last move with its release: handled after it, the
      // move would find the button up, which the editor takes for the end
      // of the drag, and the release which follows for a click, which
      // dropped the selection just made; the move has its own state
      if (event->motion.which == SDL_TOUCH_MOUSEID)
        mouse_state= mouse_bits (event->motion.state, SDL_GetModState ());
      win= get_window_from_ID (event->motion.windowID);
      float mx= event->motion.x, my= event->motion.y;
      win= under_tooltip (win, mx, my);
      win= route_pointer (win, mx, my, 0);
      if (win && popup_grab (win, mx, my, false)) {
        with_window frame (win);
        Clay_SetPointerState ((Clay_Vector2) { mx * win->density, my * win->density },
                             (event->motion.state & SDL_BUTTON_LMASK) != 0);
        vue_input_state& in= win->input;
        in.mouse_action= "move";
        in.mouse_time= texmacs_time();
        in.mouse_x= (int) (mx * win->density);
        in.mouse_y= (int) (my * win->density);
      }
      break;
    } // case SDL_EVENT_MOUSE_MOTION:
    case SDL_EVENT_KEY_DOWN:
    {
      close_help_balloon ();
      dismiss_wait_indicator ();
      if (DEBUG_VUE_EVENTS) {
        c_string buf (print_key_info (&(event->key)));
        SDL_Log ("Keydown: %s ", (char*) buf);
      }
      win= route_keys (get_window_from_ID (event->key.windowID));
      if (win) {
        if (event->key.scancode == SDL_SCANCODE_F1 && clay_debug_key () &&
            (event->key.mod & (SDL_KMOD_SHIFT | SDL_KMOD_CTRL |
                               SDL_KMOD_ALT | SDL_KMOD_GUI)) == 0) {
          // toggle the debug mode for the current window (a development
          // aid: otherwise F1 is a key of TeXmacs, the help)
          win->clay_debug = !win->clay_debug;
          if (DEBUG_VUE) debug_widgets << "Clay debug view " << (win->clay_debug ? "on" : "off") << LF;
          break;
        }

        bool produces_text= false;
        string echo;
        string key= lookup_key (event->key.scancode, event->key.mod, &produces_text, &echo);
        if (produces_text) {
          // the text event of this keystroke follows (or not: a dead key)
          if (N(key) > 0) request_partial_redraw= true;
          break;
        }
        
        if (N(key)>0) {
          //cout << "Press " << key << " at " << (time_t) ev->xkey.time
          //<< " (" << texmacs_time() << ")\n";
          kbd_count++;
          // SDL3 timestamps are nanoseconds; they were cast to 32 bits and
          // compared with milliseconds, which wrapped every 4.3 seconds and
          // set request_partial_redraw at random
          Uint32 stamp= (Uint32) (event->key.timestamp / 1000000ull);
          synchronize_time (stamp);
          if (texmacs_time () - remote_time (stamp) < 100 ||
              (kbd_count & 15) == 0)
            request_partial_redraw= true;
          //cout << "key   : " << key << "\n";
          //cout << "redraw: " << request_partial_redraw << "\n";
          //if (N(key)>0) win->key_event (key);

          win->input.key_event= key;
          win->input.key_time= texmacs_time();
          win->input.last_key= key;
          // only a keystroke with a modifier may still get a text event of
          // its own; without one, the text which follows is the next key's,
          // unless it is the very text this key types (see kbd_echo)
          bool with_mods= (event->key.mod & (SDL_KMOD_CTRL | SDL_KMOD_ALT | SDL_KMOD_GUI)) != 0;
          win->input.key_stamp= with_mods ? event->key.timestamp : 0;
          kbd_echo= echo;
          kbd_echo_stamp= event->key.timestamp;
        }
      }
      break;
    } // case SDL_EVENT_KEY_DOWN:
    case SDL_EVENT_TEXT_INPUT:
    {
      // the text typed by a keystroke (see SDL_EVENT_KEY_DOWN), as the key
      // names of TeXmacs for the characters which have one
      string txt= (event->text.text != NULL) ? string (event->text.text) : string ("");
      win= route_keys (get_window_from_ID (event->text.windowID));
      // the text of a key delivered as a key (a digit of the keypad,
      // shift+space), which SDL sends as well: it was typed twice
      bool echo= N(kbd_echo) > 0 && txt == kbd_echo &&
                 event->text.timestamp - kbd_echo_stamp < 30000000ull;
      kbd_echo= "";
      if (win && N(txt) > 0) {
        // a text event right after a key delivered as a key (a command
        // modifier, an unconsumed alt) belongs to that keystroke
        if (echo || (win->input.key_stamp != 0 &&
                     event->text.timestamp - win->input.key_stamp < 30000000ull)) {
          if (DEBUG_VUE_EVENTS) {
            c_string lk (win->input.last_key);
            SDL_Log ("Text input '%s' follows the key %s: ignored", event->text.text, (char*) lk);
          }
        } else {
          // one key per character: an input method commits a whole word
          // at once, and the editor takes a key for one character (the Qt
          // port splits it too, QTMWidget::inputMethodEvent); the others
          // wait in pending_keys, one per frame
          string r= utf8_to_cork (txt);
          array<string> keys;
          int pos= 0;
          while (pos < N(r)) {
            int start= pos;
            tm_char_forwards (r, pos);
            if (pos <= start) pos= start + 1;
            string k= cork_key (r (start, pos));
            if (k == " ") k= "space";
            keys << k;
          }
          if (N(keys) > 0) {
            win->input.key_event= keys[0];
            win->input.key_time= texmacs_time();
            win->input.last_key= keys[0];
            for (int i= 1; i < N(keys); i++) pending_keys << keys[i];
            if (N(keys) > 1) pending_keys_win= win->id;
          }
        }
      }
      break;
    } //case SDL_EVENT_TEXT_INPUT


    // Drag and drop: SDL sends DROP_BEGIN, then one DROP_FILE or DROP_TEXT
    // per item, then DROP_COMPLETE. The items are collected in a tree and
    // handed to the editor as a "drop" mouse action carrying a ticket; the
    // editor reads the payload back (call_drop_event in edit_mouse.cpp) and
    // calls mouse-drop-event.
    // A drop with no window (windowID 0) is a file given by the system,
    // to open (see system_files above).
    case SDL_EVENT_DROP_BEGIN:
      if (event->drop.windowID == 0) system_files= array<string> ();
      else {
        drop_doc= tree (CONCAT); drop_lines= array<string> ();
        drop_text_taken= false;
      }
      break;
    case SDL_EVENT_DROP_FILE:
    case SDL_EVENT_DROP_TEXT:
    {
      if (event->drop.data == NULL) break;
      string raw (event->drop.data, (int) strlen (event->drop.data));
      if (event->drop.windowID == 0) {
        // (the path stays UTF-8, the encoding of the names of files: in
        // Cork, a document named with an accent opened empty, #905)
        system_files << system_file_path (raw);
        break;
      }
      if (event->type == SDL_EVENT_DROP_TEXT) {
#ifdef OS_MACOS
        // the whole text and its HTML, from the pasteboard of the drag
        // (SDL gives one line at a time, and no HTML)
        // (asked once a drop: at its first line)
        if (drop_text_taken) break;
        char *text= NULL, *html= NULL;
        bool first= (N(drop_lines) == 0);
        if (first && !drop_scripted &&
            vue_mac_drag_text (event->drop.data, &text, &html)) {
          drop_add_text (html == NULL ? string ("") : string (html),
                         string (text));
          free (text);
          if (html != NULL) free (html);
          drop_text_taken= true;
          break;
        }
#endif
        drop_lines << raw;
      }
      else drop_add_file (utf8_to_cork (raw));
      break;
    }
    case SDL_EVENT_DROP_COMPLETE:
      if (event->drop.windowID == 0) system_files_deliver ();
      else {
        drop_add_lines ();
        drop_deliver (get_window_from_ID (event->drop.windowID),
                      event->drop.x, event->drop.y);
      }
      drop_scripted= false;
      drop_text_taken= false;
      break;
    case SDL_EVENT_TEXT_EDITING:
    {
      // the composition of an input method (dead keys, CJK...): the editor
      // shows it as a pre-edit ("pre-edit:<cursor>:<text>", an empty text
      // ends it), as the Qt port does; the committed text comes as a text
      // input event
      win= route_keys (get_window_from_ID (event->edit.windowID));
      if (win) {
        string t= (event->edit.text != NULL) ? utf8_to_cork (string (event->edit.text)) : string ("");
        string k= "pre-edit:";
        if (N(t) > 0) k << as_string (max (0, (int) event->edit.start)) << ":" << t;
        if (DEBUG_VUE_EVENTS) debug_events << "key press: " << k << LF;
        win->input.key_event= k;
        win->input.key_time= texmacs_time ();
        win->input.key_stamp= 0;
      }
      break;
    }
  } // switch (event->type)
}

// the editors drawn in a window: in single-window mode (always so in the
// browser) the editors are in the virtual windows which the host holds
// (their tabs), not in the host itself, so that those of the host were
// none, and a resize of the host showed the old picture of the editor (at
// its old place: the page jumped at each step of a drag of the edge)
static void
repaint_editors_of (vue_window win) {
  if (single_window_mode () && win == (vue_window) the_host)
    vue_simple_widget_rep::repaint_all ();
  else vue_simple_widget_rep::repaint_all_in_window (win);
}

bool event_filter (void *userdata, SDL_Event *event) {
  if (event->type == SDL_EVENT_WINDOW_RESIZED) {
    // A resize is handled here, inside SDL's event pump, so that the window
    // never shows stale content while it is dragged. The pump runs from
    // every SDL_PollEvent/SDL_WaitEventTimeout/SDL_PushEvent, hence also
    // from inside a frame: without this guard a whole frame (layout, the
    // interpose handler with its Scheme, repaint, redraw) could start in
    // the middle of another one.
    static bool busy= false;
    if (busy) return true;
    // only while the main loop waits for events (see watch_may_run): the
    // event stays in the queue, and the next frame lays the window out at
    // its new size
    bool may_run= watch_may_run;
#ifdef __EMSCRIPTEN__
    if (web_loop_started && !web_in_iteration) may_run= true;
#endif
    if (!may_run) return true;
    vue_window win= get_window_from_ID (event->window.windowID);
    if (win) {
      busy= true;
      with_window frame (win);
      Clay_SetLayoutDimensions ((Clay_Dimensions) { (float) event->window.data1, (float) event->window.data2 });
      // one window only, so the pools are not released here: the commands
      // of the other windows still name their widgets and their texts. A
      // drag therefore accumulates one layout's worth of each per event,
      // until the loop runs process_layout again when the drag ends.
      // the interpose handler and the repaint run Scheme, which may close
      // the window: it is looked up again after them (by its id and its
      // SDL window, a new window may have been given its address)
      int vid= win->id;
      Uint32 sid= event->window.windowID;
      auto alive= [vid, sid, win] () {
        return id_to_window->contains (vid) && get_window_from_ID (sid) == win; };
      // in single-window mode (always so in the browser) the editors are in
      // the virtual windows the host holds, fitted to it by their own
      // layout: the host alone left them at their old size, and the frame
      // drawn here showed them as they were. All the windows are laid out
      // (and the host draws them all), so the pools may be released
      if (single_window_mode () && win == (vue_window) the_host) process_layout ();
      else win->process_layout();
      vue_simple_widget_rep::notify_resizes ();
      if (the_interpose_handler != NULL) the_interpose_handler ();
      if (gui_needs_relayout) process_layout ();
      // a repaint of its own, as the loop starts one (else the flag of a
      // repaint of the loop which was interrupted cut this one short, and
      // the frame showed the editor as it was)
      interrupted= false;
      interrupt_time= texmacs_time () + 100;
      if (alive ()) repaint_editors_of (win);
      // the repaint is what finds the new size of an editor (a new backing
      // store, a texture with the GPU renderer): the editor is told of it
      // only at the next notify_resizes. It is told now, and painted again,
      // so that the frame drawn here is the last of this size (with the GPU
      // it showed the page where it was, and the next frame where it goes:
      // the page jumped at each step of a drag of the column)
      if (alive ()) {
        vue_simple_widget_rep::notify_resizes ();
        if (the_interpose_handler != NULL) the_interpose_handler ();
        run_commands ();
        if (gui_needs_relayout) process_layout ();
        if (alive ()) repaint_editors_of (win);
      }
      // the repaint may have replaced widgets, see gui_start_loop
      for (int pass= 0; gui_needs_relayout && pass < 4; pass++) process_layout ();
      if (alive ()) win->process_redraw();
      busy= false;
      return true; // the return value of a watch is ignored by SDL anyway
    }
  }
  return true;
}


/******************************************************************************
* Font support
******************************************************************************/

void set_default_font (string name) {
  // set the name of the default font
  //FIXME: ignore?
}

font get_default_font (bool tt, bool mini, bool bold) {
  // get the default font, depending on desired characteristics:
  // tt for a monospaced font, mini for a smaller font and bold for a bold font
  string s= "";
  string series= (bold? string ("bold"): string ("medium"));
  if (s == "") s= "ecrm11@300";
  int i, j, n= N(s);
  for (j=0; j<n; j++) if (is_digit (s[j])) break;
  string fam= s (0, j);
  if (mini && fam == "ecrm") fam= "ecss";
  if (bold && fam == "ecrm") fam= "ecbx";
  if (bold && fam == "ecss") fam= "ecsx";
  for (i=j; j<n; j++) if (s[j] == '@') break;
  int sz= (j<n? as_int (s (i, j)): 10);
  if (j<n) j++;
  int dpi= (j<n? as_int (s (j, n)): 300);
  if (mini) { sz= (int) (0.6 * sz); dpi= (int) (1.3333333 * dpi); }
#ifdef __EMSCRIPTEN__
  // the browser: Fira, which comes with TeXmacs (the TeX fonts of the
  // fallback below have no glyph for the arrows and marks of the widgets)
  if (tt) return unicode_font (bold ? "FiraMono-Bold" : "FiraMono-Regular", sz, dpi);
  return unicode_font (bold ? "FiraSans-Bold" : "FiraSans-Regular",
                       sz, (int) (0.95 * dpi));
#endif
  if (tt) {
    // WIDGET_STYLE_MONOSPACED: a typewriter font, whatever the platform
    tree tt_fn= tuple ("modern", "tt", series, "right");
    tt_fn << as_string (sz) << as_string (dpi);
    return find_font (tt_fn);
  }
  if (use_macos_fonts ()) {
    // The family is named directly rather than through the "apple-lucida"
    // tuple: the rule which translates that name (fonts-truetype.scm) maps
    // it to the regular face whatever the series is asked for, so every
    // bold label came out in the regular weight. The Qt port does not go
    // through this at all, it asks Qt for a bold QFont.
    return find_font ("Lucida Grande", "ss", series, "right",
                      sz, (int) (0.95 * dpi));
  }
  // elsewhere a sans serif too, as the system font of the Qt port: Fira,
  // which comes with TeXmacs, as in the browser. The TeX fonts below were
  // the look of the X11 port (issue #391); they stay for the languages
  // which Fira does not write
  string lan= get_output_language ();
  if (lan != "chinese" && lan != "taiwanese" &&
      lan != "japanese" && lan != "korean")
    return unicode_font (bold ? "FiraSans-Bold" : "FiraSans-Regular",
                         sz, (int) (0.95 * dpi));
  if (N(fam) >= 2) {
    string ff= fam (0, 2);
    string out_lan= get_output_language ();
    if (((out_lan == "bulgarian") || (out_lan == "russian") ||
   (out_lan == "ukrainian")) &&
  ((ff == "cm") || (ff == "ec"))) {
      fam= "la" * fam (2, N(fam)); ff= "la"; if (sz<100) sz *= 100; }
    if (out_lan == "japanese" || out_lan == "korean") {
      tree modern_fn= tuple ("modern", "ss", series, "right");
      modern_fn << as_string (sz) << as_string (dpi);
      return find_font (modern_fn);
    }
    if (out_lan == "chinese" || out_lan == "taiwanese")
      return unicode_font ("fireflysung", sz, dpi);
    if (out_lan == "greek")
      return unicode_font ("Stix", sz, dpi);
    //if (out_lan == "japanese")
    //return unicode_font ("ipagui", sz, dpi);
    //if (out_lan == "korean")
    //return unicode_font ("UnDotum", sz, dpi);
    if (ff == "ec")
      return tex_ec_font (tt? ff * "tt": fam, sz, dpi);
    if (ff == "la")
      return tex_la_font (tt? ff * "tt": fam, sz, dpi, 1000);
    if (ff == "pu") tt= false;
    if ((ff == "cm") || (ff == "pn") || (ff == "pu"))
      return tex_cm_font (tt? ff * "tt": fam, sz, dpi);
  }
  return tex_font (fam, sz, dpi);
  // if (out_lan == "german") return tex_font ("ygoth", 14, 300, 0);
  // return tex_font ("rpagk", 10, 300, 0);
  // return tex_font ("rphvr", 10, 300, 0);
  // return ps_font ("b&h-lucidabright-medium-r-normal", 11, 300);
  return NULL;
}

void load_system_font (string family, int size, int dpi,
                       font_metric& fnm, font_glyphs& fng) {
  // load the metric and glyphs of a system font
  // you are not obliged to provide any system fonts
  FAILED("this should not be called");
}

/******************************************************************************
* Clipboard support
******************************************************************************/

// Internal storage for selections (for primary/mouse selections not supported by SDL)
static hashmap<string,tree> selection_t ("none");
static hashmap<string,string> selection_s ("");

// The clipboard commands keep their selections in selection_t and
// selection_s alone, without the clipboard of the system:
// - while a script runs: the tests share the clipboard of the system
//   neither with the user's session nor with each other (gui_test_pump);
// - under -headless, as in Qt and Cocoa (#708): SDL has no video subsystem
//   there, hence no clipboard, and the copies were lost (#894);
// - with TEXMACS_VUE_CLIPBOARD=private, a testing aid which the test
//   runners set for their runs with a window (as TEXMACS_NS_PASTEBOARD=
//   private for Cocoa), so that their copies never replace the user's.
// TEXMACS_VUE_CLIPBOARD=emulated, another testing aid, is the opposite: the
// clipboard of the system is emulated inside TeXmacs (the formats a copy
// offers, given back as SDL would give them, see emulated_clipboard), even
// under -headless, so that the suites check the paths of the system
// clipboard without a window and without touching the user's clipboard.
// The variable is read at each use: a test sets it for its own checks.
static bool
emulated_clipboard () {
  return get_env ("TEXMACS_VUE_CLIPBOARD") == "emulated";
}

static bool
private_clipboard () {
  if (emulated_clipboard ()) return false;
  if (script_pump || is_headless ()) return true;
  return get_env ("TEXMACS_VUE_CLIPBOARD") == "private";
}

// the clipboard of a script (its command "clipboard"): the text as a paste
// from the system gives it
static void
script_clipboard (string txt) {
  selection_t ("primary")= tuple ("extern", txt);
  selection_s ("primary")= txt;
}

#ifdef __EMSCRIPTEN__
// In the browser, SDL has no clipboard of the system: the page keeps what
// it knows of it (tmClipboard in misc/wasm/clipboard.js: what TeXmacs
// copied last, or what the last paste event of the browser brought), and
// gives TeXmacs' copies to the system. Its text has no room for the TeXmacs
// format: that stays here, and is pasted as long as the text of the
// clipboard is the one which was copied with it.
EM_JS_DEPS (vue_web_clipboard, "$stringToNewUTF8,$UTF8ToString");

// the copy, to the page: its text and its HTML in UTF-8, and the TeXmacs
// format (n bytes, in the encoding of TeXmacs), which the page puts into the
// HTML it gives to the system, so that another page of TeXmacs (another tab,
// the page reloaded) pastes it with its structure
EM_JS (void, vue_web_clipboard_write, (const char* plain, const char* html,
                                       const char* tm, int n), {
  if (typeof tmClipboard !== 'undefined')
    tmClipboard.write (UTF8ToString (plain), UTF8ToString (html),
                       n > 0 ? HEAPU8.slice (tm, tm + n) : null);
});

// the TeXmacs format which came with the clipboard of the page (from a copy
// of another page of TeXmacs, in its HTML): its length, then its bytes
EM_JS (int, vue_web_clipboard_texmacs_length, (), {
  var t = (typeof tmClipboard !== 'undefined') ? tmClipboard.texmacs () : null;
  return t ? t.length : 0;
});

EM_JS (void, vue_web_clipboard_texmacs_take, (char* buf), {
  var t = tmClipboard.texmacs ();
  if (t) HEAPU8.set (t, buf);
});

EM_JS (char*, vue_web_clipboard_read, (const char* mime), {
  var s = (typeof tmClipboard !== 'undefined') ? tmClipboard.read (UTF8ToString (mime)) : null;
  return s === null ? 0 : stringToNewUTF8 (s);
});

static string web_clip_plain, web_clip_texmacs;

static void*
web_clipboard_get (const char* mime, size_t* size) {
  string m (mime);
  if (m == "application/x-texmacs-clipboard") {
    char* p= vue_web_clipboard_read ("text/plain");
    bool same= (p != NULL) && string (p) == web_clip_plain;
    free (p);
    if (N(web_clip_texmacs) == 0 || !same) {
      // the TeXmacs format of a copy made in another page of TeXmacs
      int n= vue_web_clipboard_texmacs_length ();
      if (n <= 0) return NULL;
      char* r= (char*) SDL_malloc (n + 1);
      vue_web_clipboard_texmacs_take (r);
      r[n]= '\0';
      *size= n;
      return r;
    }
    c_string c (web_clip_texmacs);
    void* r= SDL_malloc (N(web_clip_texmacs) + 1);
    memcpy (r, (char*) c, N(web_clip_texmacs) + 1);
    *size= N(web_clip_texmacs);
    return r;
  }
  char* p= vue_web_clipboard_read (mime);
  if (p == NULL) return NULL;
  size_t n= strlen (p);
  void* r= SDL_malloc (n + 1);
  memcpy (r, p, n + 1);
  free (p);
  *size= n;
  return r;
}

static bool
web_clipboard_has (const char* mime) {
  size_t n= 0;
  void* p= web_clipboard_get (mime, &n);
  SDL_free (p);
  return p != NULL;
}

static char*
web_clipboard_text () {
  size_t n= 0;
  return (char*) web_clipboard_get ("text/plain", &n);
}

// get_selection reads the clipboard of the page as SDL's
#define SDL_HasClipboardData web_clipboard_has
#define SDL_GetClipboardData web_clipboard_get
#define SDL_GetClipboardText web_clipboard_text
#endif

// Structure to hold clipboard data for the callback
struct clipboard_data {
  string texmacs_data;    // TeXmacs native format
  string pid;             // the process which copied (default format only)
  string plain_text;      // Plain text (verbatim)
  string html_text;       // HTML format
  string format_type;     // Format type (default, verbatim, html, latex)

  // C string versions (owned by this structure, must persist until cleanup)
  c_string c_texmacs_data;
  c_string c_pid;
  c_string c_plain_text;
  c_string c_html_text;

  // the c_string members start empty (c_string (NULL) resolved to the
  // length constructor with a zero length by accident)
  clipboard_data (): format_type ("default") {}
};

// the data of the latest selection put on the clipboard; macOS may still
// ask for the formats of a former one (a request of another program made
// before the next copy), whose userdata SDL has freed meanwhile: the
// callback reads only this one, which TeXmacs owns
static clipboard_data* clipboard_current= NULL;

// the copy on the emulated clipboard (emulated_clipboard): its own, so that
// the emulation never changes what the system gets from clipboard_current
static clipboard_data* emulated_current= NULL;

// Clipboard data callback - called when the OS requests clipboard data
static const void* SDLCALL
clipboard_data_callback (void *userdata, const char *mime_type, size_t *size) {
  // the emulated clipboard reads its copy through here, as the system does
  clipboard_data* data = userdata == (void*) &emulated_current?
                         emulated_current: clipboard_current;
  if (!data || !mime_type) {
    *size = 0;
    return NULL;
  }

  string mime_str (mime_type);

  // the process which made the copy (see get_selection)
  if (mime_str == "application/x-texmacs-pid") {
    *size = N(data->pid);
    return N(data->pid) > 0 ? (const void*) data->c_pid : NULL;
  }
  // TeXmacs native format
  if (mime_str == "application/x-texmacs-clipboard") {
    *size = N(data->texmacs_data);
    return (const void*) data->c_texmacs_data;
  }
  // HTML format
  else if (mime_str == "text/html") {
    if (N(data->html_text) > 0) {
      *size = N(data->html_text);
      return (const void*) data->c_html_text;
    }
  }
  // Plain text (UTF-8)
  else if (mime_str == "text/plain" || mime_str == "text/plain;charset=utf-8" ||
           mime_str == "UTF8_STRING" || mime_str == "STRING" || mime_str == "TEXT") {
    if (N(data->plain_text) > 0) {
      *size = N(data->plain_text);
      return (const void*) data->c_plain_text;
    } else {
      *size = N(data->texmacs_data);
      return (const void*) data->c_texmacs_data;
    }
  }

  // Default: return texmacs data
  *size = N(data->texmacs_data);
  return (const void*) data->c_texmacs_data;
}

// Clipboard cleanup callback - called when clipboard is cleared or replaced
// (the data stays: it is freed when the next selection replaces it)
static void SDLCALL
clipboard_cleanup_callback (void *userdata) {
  (void) userdata;
}

// The clipboard of the system, or its emulation (emulated_clipboard): the
// formats which set_selection offered, read through clipboard_data_callback
// as the system reads them
static array<string> emulated_mimes;

static bool
clip_has (const char* mime) {
  if (!emulated_clipboard ()) return SDL_HasClipboardData (mime);
  if (emulated_current == NULL) return false;
  for (int i= 0; i < N(emulated_mimes); i++)
    if (emulated_mimes[i] == string (mime)) return true;
  return false;
}

static void*
clip_get (const char* mime, size_t* size) {
  if (!emulated_clipboard ()) return SDL_GetClipboardData (mime, size);
  *size= 0;
  if (!clip_has (mime)) return NULL;
  const void* p= clipboard_data_callback ((void*) &emulated_current, mime, size);
  if (p == NULL) { *size= 0; return NULL; }
  char* r= (char*) SDL_malloc (*size + 1);
  memcpy (r, p, *size);
  r[*size]= '\0';
  return r;
}

static char*
clip_text () {
  if (!emulated_clipboard ()) return SDL_GetClipboardText ();
  size_t n= 0;
  return (char*) clip_get ("text/plain", &n);
}

static void
clip_clear () {
  if (!emulated_clipboard ()) { SDL_ClearClipboardData (); return; }
  if (emulated_current) delete emulated_current;
  emulated_current= NULL;
  emulated_mimes= array<string> ();
}

// a text in Latin-1 as UTF-8 (the clipboard of SDL is in UTF-8)
static string
latin1_to_utf8 (string s) {
  string r;
  for (int i= 0; i < N(s); i++) {
    unsigned char c= (unsigned char) s[i];
    if (c < 0x80) r << (char) c;
    else { r << (char) (0xC0 | (c >> 6)); r << (char) (0x80 | (c & 0x3F)); }
  }
  return r;
}

// the size in pixels of a PNG image, from its header; false if it is none
static bool
png_size (string s, int& w, int& h) {
  if (N(s) < 24 || s (0, 8) != string ("\x89PNG\r\n\x1a\n", 8) ||
      s (12, 16) != "IHDR") return false;
  w= 0; h= 0;
  for (int i= 16; i < 20; i++) w= (w << 8) | (unsigned char) s[i];
  for (int i= 20; i < 24; i++) h= (h << 8) | (unsigned char) s[i];
  return w > 0 && h > 0;
}

bool set_selection (string key, tree t,
                    string s, string sv, string sh, string format) {

  // Copy a selection 't' of a given 'format' to the clipboard 'cb',
  // where 's' contains the string serialization of t according to the format
  // and possibly the variants 'sv' and 'sh' for verbatim and html
  // Returns true on success

  // Store selection internally
  selection_t (key)= copy (t);
  selection_s (key)= copy (s);

  // SDL3 only supports the system clipboard, not primary/mouse selections
  // So we only set the system clipboard for "primary" key, and not even
  // that one when the clipboard is private (private_clipboard)
  if (key != "primary" || private_clipboard ()) return true;

  // Prepare clipboard data structure
  clipboard_data* clip_data = new clipboard_data();
  clip_data->texmacs_data = s;
  clip_data->format_type = format;

  // Handle encoding for plain text
  string plain_text = sv;
  if (format == "verbatim" || format == "default") {
    if (format == "default" && N(sv) > 0) {
      plain_text = sv;
    } else if (N(sv) == 0) {
      plain_text = s;
    }

    // the clipboard holds UTF-8: the verbatim text is in the encoding of
    // the preference, taken for Latin-1 unless it is UTF-8 (as the Qt port
    // does, qt_gui.cpp)
    string enc = get_preference ("texmacs->verbatim:encoding");
    if (enc == "auto")
      enc = get_locale_charset ();
    if (enc != "utf-8" && enc != "UTF-8")
      plain_text = latin1_to_utf8 (plain_text);
    clip_data->plain_text = plain_text;
  }
  else if (format == "html") {
    clip_data->html_text = s;
    clip_data->plain_text = s; // Also provide as plain text fallback
  }
  else if (format == "latex") {
    string enc = get_preference ("texmacs->latex:encoding");
    if (enc == "utf-8" || enc == "UTF-8" || enc == "cork")
      clip_data->plain_text= s;
    else clip_data->plain_text= latin1_to_utf8 (s);
  }
  else {
    clip_data->plain_text = s;
  }

  if (N(sh) > 0) {
    clip_data->html_text = sh;
  }

  // Initialize c_string versions (these will persist until cleanup callback)
  clip_data->c_texmacs_data = c_string (clip_data->texmacs_data);
  if (format == "default") {
    clip_data->pid = as_string ((int) getpid ());
    clip_data->c_pid = c_string (clip_data->pid);
  }
  if (N(clip_data->plain_text) > 0) {
    clip_data->c_plain_text = c_string (clip_data->plain_text);
  }
  if (N(clip_data->html_text) > 0) {
    clip_data->c_html_text = c_string (clip_data->html_text);
  }

  // Build list of MIME types to offer
  const char* mime_types[10];
  size_t num_mime_types = 0;

  // The TeXmacs format and the process which copied, only for a copy in
  // that format, as Qt does: the text of an export (Copy to > LaTeX...) is
  // no TeXmacs snippet, and is pasted back as what it is
  if (format == "default") {
    mime_types[num_mime_types++] = "application/x-texmacs-clipboard";
    mime_types[num_mime_types++] = "application/x-texmacs-pid";
  }

  // Offer HTML if available
  if (N(clip_data->html_text) > 0) {
    mime_types[num_mime_types++] = "text/html";
  }

  // Always offer plain text (UTF-8)
  mime_types[num_mime_types++] = "text/plain;charset=utf-8";
  mime_types[num_mime_types++] = "text/plain";
  // and as the X11 applications ask for text (xclip, xterm, the older
  // toolkits): SDL offers the types of data it is given, and only
  // SDL_SetClipboardText adds these (the text copied from TeXmacs could
  // not be pasted there, issue #391)
  if (strcmp (SDL_GetCurrentVideoDriver () ? SDL_GetCurrentVideoDriver () : "", "x11") == 0) {
    mime_types[num_mime_types++] = "UTF8_STRING";
    mime_types[num_mime_types++] = "STRING";
    mime_types[num_mime_types++] = "TEXT";
  }

  if (emulated_clipboard ()) {
    emulated_mimes= array<string> ();
    for (size_t i= 0; i < num_mime_types; i++)
      emulated_mimes << string (mime_types[i]);
    clipboard_data* former= emulated_current;
    emulated_current= clip_data;
    if (former) delete former;
    return true;
  }

#ifdef __EMSCRIPTEN__
  string plain= N(clip_data->plain_text) > 0 ? clip_data->plain_text
                                             : clip_data->texmacs_data;
  web_clip_plain  = plain;
  web_clip_texmacs= format == "default" ? clip_data->texmacs_data : string ("");
  c_string c_plain (plain), c_html (clip_data->html_text), c_tm (web_clip_texmacs);
  vue_web_clipboard_write (c_plain, c_html, c_tm, N(web_clip_texmacs));
  delete clip_data;
  return true;
#endif

  // Set clipboard data with callbacks
  clipboard_data* former= clipboard_current;
  clipboard_current= clip_data;
  if (!SDL_SetClipboardData (clipboard_data_callback,
                              clipboard_cleanup_callback,
                              clip_data,
                              mime_types,
                              num_mime_types)) {
    SDL_Log ("Failed to set clipboard data: %s", SDL_GetError ());
    clipboard_current= former;
    delete clip_data;
    return false;
  }
  if (former) delete former;

  return true;
}

// an image on the clipboard, for the "Copy to > Image" of the edit menu
// (graphics_file_to_clipboard, edit_main.cpp): the contents of the file
// under the MIME type of its format, as qt_gui_rep::put_graphics_on_
// clipboard does; SDL gives the type to the system (public.png, ...)
struct image_clipboard {
  string mime, bytes;
};

// (the latest one, as clipboard_current)
static image_clipboard* image_current= NULL;

static const void* SDLCALL
image_clipboard_callback (void *userdata, const char *mime_type, size_t *size) {
  (void) userdata;
  image_clipboard* img= image_current;
  if (img == NULL || mime_type == NULL || img->mime != string (mime_type)) {
    *size= 0;
    return NULL;
  }
  *size= N(img->bytes);
  return (const void*) &(img->bytes[0]);
}

static void SDLCALL
image_clipboard_cleanup (void *userdata) {
  (void) userdata;
}

bool
vue_put_graphics_on_clipboard (url file) {
  // no image is put on a private clipboard (as without a pasteboard in
  // Cocoa and without a clipboard in Qt), nor on an emulated one
  if (private_clipboard () || emulated_clipboard ()) return false;
  string ext= locase_all (suffix (file));
  string mime;
  if (ext == "png") mime= "image/png";
  else if (ext == "jpg" || ext == "jpeg") mime= "image/jpeg";
  else if (ext == "bmp") mime= "image/bmp";
  else if (ext == "tif" || ext == "tiff") mime= "image/tiff";
  else if (ext == "svg") mime= "image/svg+xml";
  else if (ext == "pdf") mime= "application/pdf";
  else if (ext == "eps" || ext == "ps") mime= "application/postscript";
  else return false;
  image_clipboard* img= tm_new<image_clipboard> ();
  img->mime= mime;
  if (load_string (file, img->bytes, false) || N(img->bytes) == 0) {
    tm_delete (img);
    return false;
  }
  c_string cmime (mime);
  const char* mime_types[1]= { (const char*) cmime };
  image_clipboard* former= image_current;
  image_current= img;
  if (!SDL_SetClipboardData (image_clipboard_callback, image_clipboard_cleanup,
                             img, mime_types, 1)) {
    SDL_Log ("Failed to set clipboard data: %s", SDL_GetError ());
    image_current= former;
    tm_delete (img);
    return false;
  }
  if (former) tm_delete (former);
  return true;
}

bool get_selection (string key, tree& t, string& s, string format) {
  // Retrieve the selection 't' of a given 'format' from the clipboard 'cb',
  // where 's' is the string serialization of t according to the format
  // Returns true on success; sets t to (extern s) for external selections

  bool direct_selection = (key == "extern");
  if (direct_selection) key = "primary";

  s = "";
  t = "none";

  // The keys other than "primary" are the internal buffers of TeXmacs
  // ("secondary", "ternary", "temp", "wrapbuf", the registers): they live
  // in our own storage, which set_selection fills. This used to sit after
  // a "return false" for every such key, so nothing was ever read back.
  // So does "primary" when the clipboard is private (private_clipboard).
  if (key != "primary" || private_clipboard ()) {
    if (!selection_t->contains (key)) return false;
    t = copy (selection_t [key]);
    s = copy (selection_s [key]);
    return true;
  }

  // Our own copy, still on the clipboard of the system: the selection kept
  // with it, which knows the mode it was copied in (a part of a formula is
  // pasted into a text as a formula, #1099), as Qt (the pid it offers) and
  // Cocoa (owns_pasteboard) do. The TeXmacs format of the clipboard is only
  // the serialization of the tree, without its mode. Both are offered only
  // for a copy in the TeXmacs format (set_selection). The copy is ours when
  // it has our pid and the TeXmacs format set_selection gave: a copy made
  // since by another program, or another TeXmacs, has replaced them. The
  // browser has no pid on the clipboard of the page: web_clipboard_get
  // gives our TeXmacs format only while the text of the clipboard is the
  // one copied with it. This is for a paste in the TeXmacs format only:
  // the other imports (Paste from > Verbatim, the input fields of the
  // interface, which ask for "verbatim") want the text of the clipboard.
  if (format == "default" &&
      selection_t->contains ("primary") && N(selection_s ["primary"]) > 0) {
    bool ours= true;
#ifndef __EMSCRIPTEN__
    size_t m= 0;
    void* q= clip_get ("application/x-texmacs-pid", &m);
    ours= (q != NULL) && string ((char*) q, (int) m) == as_string ((int) getpid ());
    if (q != NULL) SDL_free (q);
#endif
    size_t n= 0;
    void* p= ours? clip_get ("application/x-texmacs-clipboard", &n): NULL;
    if (p != NULL) {
      ours= (string ((char*) p, (int) n) == selection_s ["primary"]);
      SDL_free (p);
      if (ours) {
        t = copy (selection_t ["primary"]);
        s = copy (selection_s ["primary"]);
        return true;
      }
    }
  }

  // Try to get clipboard data from SDL
  string input_format = "";
  size_t data_size = 0;
  void* data_ptr = NULL;

  // Try different formats based on what's requested and available
  if (format == "default") {
    // Try TeXmacs native format first
    if (clip_has ("application/x-texmacs-clipboard")) {
      data_ptr = clip_get ("application/x-texmacs-clipboard", &data_size);
      if (data_ptr) {
        s = string ((char*)data_ptr, data_size);
        SDL_free (data_ptr);
        input_format = "texmacs-snippet";
      }
    }
    // an image (a screenshot...), inserted as a PNG, as in the Qt port
    else if (clip_has ("image/png")) {
      data_ptr = clip_get ("image/png", &data_size);
      if (data_ptr) {
        s = string ((char*)data_ptr, data_size);
        SDL_free (data_ptr);
        input_format = "picture";
      }
    }
    // Try HTML format
    else if (clip_has ("text/html")) {
      data_ptr = clip_get ("text/html", &data_size);
      if (data_ptr) {
        s = string ((char*)data_ptr, data_size);
        SDL_free (data_ptr);
        input_format = "html-snippet";
      }
    }
    // Try UTF-8 plain text
    else if (clip_has ("text/plain;charset=utf-8")) {
      data_ptr = clip_get ("text/plain;charset=utf-8", &data_size);
      if (data_ptr) {
        s = string ((char*)data_ptr, data_size);
        SDL_free (data_ptr);
        input_format = "verbatim-snippet";
      }
    }
    // Fall back to plain text
    else if (clip_has ("text/plain")) {
      data_ptr = clip_get ("text/plain", &data_size);
      if (data_ptr) {
        s = string ((char*)data_ptr, data_size);
        SDL_free (data_ptr);
        input_format = "verbatim-snippet";
      }
    }
    // Last resort: use simple text
    else {
      char* text = clip_text ();
      if (text) {
        s = string (text);
        SDL_free (text);
        input_format = "verbatim-snippet";
      }
    }
  }
  else if (format == "verbatim") {
    // For verbatim, always get plain text
    if (get_preference ("verbatim->texmacs:encoding") == "utf-8" ||
        get_preference ("verbatim->texmacs:encoding") == "auto") {
      char* text = clip_text ();
      if (text) {
        s = string (text);
        SDL_free (text);
      }
    }
    else {
      // Try to get with specific encoding if needed
      data_ptr = clip_get ("text/plain", &data_size);
      if (data_ptr) {
        s = string ((char*)data_ptr, data_size);
        SDL_free (data_ptr);
      }
    }
  }
  else if (format == "html" && clip_has ("text/html")) {
    // the HTML of the clipboard, when it has some (a page of a browser):
    // its text would lose the markup the import is asked for
    data_ptr = clip_get ("text/html", &data_size);
    if (data_ptr) {
      s = string ((char*)data_ptr, data_size);
      SDL_free (data_ptr);
    }
    if (seems_buggy_html_paste (s)) s = correct_buggy_html_paste (s);
  }
  else {
    // For other formats, get plain text
    char* text = clip_text ();
    if (text) {
      s = string (text);
      SDL_free (text);
    }
  }

  // If no data was retrieved, return false
  if (N(s) == 0) return false;

  // Apply buggy paste corrections if needed
  if (input_format == "html-snippet" && seems_buggy_html_paste (s))
    s = correct_buggy_html_paste (s);
  if (input_format != "picture" && seems_buggy_paste (s))
    s = correct_buggy_paste (s);

  // Convert to TeXmacs format if needed
  if (input_format != "" && input_format != "picture" && !direct_selection) {
    s = as_string (call ("convert", s, input_format, "texmacs-snippet"));
  }

  if (input_format == "picture") {
    tree im (IMAGE);
    int ww= 0, hh= 0;
    string w, h;
    if (png_size (s, ww, hh)) vue_pretty_image_size (ww, hh, w, h);
    im << tuple (tree (RAW_DATA, s), "png") << w << h << "" << "";
    s = as_string (call ("convert", im, "texmacs-tree", "texmacs-snippet"));
  }

  if (input_format == "html-snippet") {
    tree t_temp = as_tree (call ("convert", s, "texmacs-snippet", "texmacs-tree"));
    t_temp = default_with_simplify (t_temp);
    s = as_string (call ("convert", t_temp, "texmacs-tree", "texmacs-snippet"));
  }

  t = tuple ("extern", s);

  return true;
}

void clear_selection (string key) {
  // Clear the selection on clipboard 'cb'

  // Clear internal storage
  selection_t->reset (key);
  selection_s->reset (key);

  // SDL3 only supports system clipboard, not primary/mouse selections
  if (key != "primary" || private_clipboard ()) return;

#ifdef __EMSCRIPTEN__
  web_clip_texmacs= ""; // the clipboard of the system stays as it is
  if (emulated_clipboard ()) clip_clear ();
#else
  // Clear the SDL clipboard, if it holds what we put there: the contents
  // copied by another application stay (as in qt_gui.cpp)
  // (the emulated clipboard holds only copies of TeXmacs)
  if (emulated_clipboard () || clip_has ("application/x-texmacs-clipboard"))
    clip_clear ();
#endif
}

/******************************************************************************
* Miscellaneous
******************************************************************************/

bool is_headless ();

void beep () {
  if (is_headless ()) return;
  // Issue a beep: the system alert sound on macOS, the console bell
  // elsewhere (SDL has no beep of its own)
#ifdef OS_MACOS
  mac_beep ();
#else
  cerr << "\a" << flush;
#endif
}

void needs_update () {
  // the editor asks for a frame: wake the loop and shorten its pause, as
  // an event would (clearing the flag here dropped the request)
  gui_needs_update= true;
}

bool check_event (int type) {
  // Check whether an event of one of the above types has occurred;
  // we check for keyboard events while repainting windows
  bool status;
  switch (type) {
  case INTERRUPT_EVENT:
    if (interrupted) return true;
    else {
      int n=1; // n=XPending (dpy);
      time_t now= texmacs_time ();
      if (now - interrupt_time < 0) return false;
      else interrupt_time= now + (100 / (n + 1));
      // the queue only holds what the last pump fetched from the system,
      // which was before the repaint began: without a pump a key typed
      // during a long repaint never interrupted it (the checks are spaced
      // by interrupt_time; the resize watch does not run from here, see
      // watch_may_run)
      SDL_PumpEvents ();
      interrupted= (SDL_HasEvent (SDL_EVENT_KEY_DOWN) == true) ||
                   (SDL_HasEvent (SDL_EVENT_MOUSE_BUTTON_DOWN) == true);
      return interrupted;
    }
  case INTERRUPTED_EVENT:
    return interrupted;
  case ANY_EVENT:
    // SDL leaves a poll sentinel in the queue after each pump (it marks the
    // end of a poll): it is not an event of ours, and counting it made the
    // editor never idle (idle_time stayed 0: no delayed :idle commands, no
    // pre-edit of the input methods, which waits for 100 ms of idleness)
    return SDL_HasEvents (SDL_EVENT_FIRST, SDL_EVENT_POLL_SENTINEL - 1) ||
           SDL_HasEvents (SDL_EVENT_POLL_SENTINEL + 1, SDL_EVENT_USER - 1);
  case MOTION_EVENT:
    status= (SDL_HasEvent (SDL_EVENT_MOUSE_MOTION) == true);
    return status;
  case DRAG_EVENT:
    {
      // SDL_PeepEvents returns the number of events, or -1 on failure (as
      // under -headless, where SDL is not set up): only an event which was
      // really peeked may be read (a nonzero test read an uninitialised
      // event, a drag then never reached mouse_drag, #939)
      status= false;
      SDL_Event event;
      if (SDL_PeepEvents (&event, 1, SDL_PEEKEVENT,
                          SDL_EVENT_MOUSE_MOTION, SDL_EVENT_MOUSE_MOTION) > 0) {
        if (event.motion.state) {
          status= true;
        }
      }
    }
    return status;
  case MENU_EVENT:
    status= (SDL_HasEvent (SDL_EVENT_MOUSE_BUTTON_UP) == true);
    if (!status) {
      SDL_Event event;
      if (SDL_PeepEvents (&event, 1, SDL_PEEKEVENT,
                          SDL_EVENT_MOUSE_MOTION, SDL_EVENT_MOUSE_MOTION) > 0) {
        status=  (event.motion.state != 0);
      }
    }
    return status;
  }
  return interrupted;
}

void image_gc (string name) {
  // Garbage collect images of a given name (may use wildcards): the
  // renderer caches the decoded images, the patterns and their images
  mupdf_image_gc (name);
}

// the balloon shown by show_help_balloon, and the wait indicator: both are
// popup windows of our own, dismissed from the main loop
static widget help_balloon_wid;
static widget wait_indicator_wid;
static list<string> wait_messages;

// called from the loop: the balloon goes away at the first key or motion
void
close_help_balloon () {
  if (is_nil (help_balloon_wid)) return;
  set_visibility (help_balloon_wid, false);
  destroy_window_widget (help_balloon_wid);
  help_balloon_wid= widget ();
}

void show_help_balloon (widget balloon, SI x, SI y) {
  // Display a help balloon at position (x, y), which is relative to the
  // window of the editor; it disappears as soon as the user presses a key
  // or moves the mouse (see process_event)
  close_help_balloon ();
  if (!has_current_window ()) return;
  SI wx= 0, wy= 0;
  get_position (get_window (concrete_window () -> win), wx, wy);
  help_balloon_wid= popup_window_widget (balloon, "Balloon");
  set_position (help_balloon_wid, x + wx, y + wy);
  set_visibility (help_balloon_wid, true);
}

static void
close_wait_window () {
  if (is_nil (wait_indicator_wid)) return;
  set_visibility (wait_indicator_wid, false);
  destroy_window_widget (wait_indicator_wid);
  wait_indicator_wid= widget ();
}

// A key or a click: the loop takes events again, so the operation which
// asked for the wait indicator is over, and the messages it did not take
// back go (the manuals push one per pass and never pop them; the last one,
// "Finishing manual", stayed on the screen)
void
dismiss_wait_indicator () {
  if (is_nil (wait_messages)) return;
  wait_messages= list<string> ();
  close_wait_window ();
}

// The loop runs again, so the operation which asked for the wait indicator
// is over, though it did not take its message back (Update -> All pushes
// "Updating current buffer" and never pops it: the panel stayed until a
// key). An operation made of several steps shows it again at each step,
// which comes before this delay
static time_t wait_shown_at= 0;

bool
dismiss_finished_wait () {
  if (is_nil (wait_messages) || texmacs_time () - wait_shown_at < 500)
    return false;
  dismiss_wait_indicator ();
  return true;
}

void show_wait_indicator (widget base, string message, string argument) {
  // Display a wait indicator with a message and an optional argument, at
  // the centre of the window which triggered the lengthy operation; an
  // empty message pops the last one (the calls are nested). It is a panel
  // with the icon of TeXmacs, the outermost operation in bold and, when
  // operations are nested, the innermost one under it (as the Qt port
  // shows the first and the last message)
  (void) base;
  if (is_headless ()) return;
  if (N(message) > 0) {
    string msg= message;
    if (argument != "") msg= msg * " " * argument * "...";
    wait_messages= list<string> (msg, wait_messages);
  }
  else if (!is_nil (wait_messages)) wait_messages= wait_messages->next;

  close_wait_window ();
  if (is_nil (wait_messages) || !has_current_window ()) return;
  wait_shown_at= texmacs_time ();

  string outer= wait_messages->item, inner;
  for (list<string> l= wait_messages; !is_nil (l); l= l->next) outer= l->item;
  if (!is_nil (wait_messages->next)) inner= wait_messages->item;
  array<widget> lines;
  lines << text_widget (outer, WIDGET_STYLE_BOLD, black);
  if (N(inner) > 0)
    lines << glue_widget (false, false, 0, 3*PIXEL)
          << text_widget (inner, WIDGET_STYLE_GREY, black);
  else
    lines << glue_widget (false, false, 0, 3*PIXEL)
          << text_widget (translate ("Please wait"), WIDGET_STYLE_GREY, black);
  array<widget> row;
  row << xpm_widget (url_system ("$TEXMACS_PATH/misc/images/texmacs-vue-64.png"))
      << glue_widget (false, false, 14*PIXEL, 0)
      << vertical_list (lines);
  widget panel= division_widget ("wait-panel", horizontal_list (row));
  wait_indicator_wid= popup_window_widget (panel, "Wait");
  SI wx= 0, wy= 0, ww= 0, wh= 0;
  widget win= get_window (concrete_window () -> win);
  get_position (win, wx, wy);
  get_size (win, ww, wh);
  set_position (wait_indicator_wid, wx + ww/2, wy - wh/2);
  set_visibility (wait_indicator_wid, true);
  // the window must appear now: the operation which asked for it is about
  // to block the loop. It is centred once laid out, when its size is known
  process_layout ();
  SI pw= 0, ph= 0;
  get_size (wait_indicator_wid, pw, ph);
  if (pw > 0 && ph > 0) {
    set_position (wait_indicator_wid, wx + (ww - pw)/2, wy - (wh - ph)/2);
    process_layout ();
  }
  process_redraw ();
}

void external_event (string type, time_t t) {
  // External events, such as pushing a button of a remote infrared
  // commander: they reach the focused editor as a key
  if (current_window == NULL) return;
  vue_simple_widget_rep* ed=
    dynamic_cast<vue_simple_widget_rep*> (current_window->kbd_focus.rep);
  if (ed != NULL) ed->handle_keypress (type, t);
}

//*****************************************************************************
// chooser_widget platform dependent dialog code

// SDL may invoke the callback of a file dialog from another thread (it
// does with the portal and zenity backends), where neither Scheme nor the
// widget tree may be touched. The callback only copies the result and
// pushes an event; the main loop runs the command (process_event below).
// The result holds a reference to the chooser, so that a widget released
// while the panel is open stays alive until we are done with it.
struct vue_dialog_result {
  widget wid;
  string file;
  bool   chosen;
};

Uint32 vue_dialog_event= 0; // registered in gui_open

static void SDLCALL
file_dialog_callback (void* userdata, const char* const* filelist,
                     int filter_index)
{
  // No TeXmacs object is made or freed here (their allocator is not thread
  // safe): the name is copied with SDL's allocator, and the result is
  // filled and freed by vue_dialog_finish, on the main thread
  (void) filter_index;
  char* file= NULL;
  int code= 0; // 0 cancelled, 1 chosen, 2 no dialog (file: the error)
  if (filelist == NULL) {
    SDL_Log ("File dialog error: %s", SDL_GetError ());
    file= SDL_strdup (SDL_GetError ());
    code= 2;
  }
  else if (*filelist != NULL) { // NULL: cancelled
    file= SDL_strdup (*filelist);
    code= (file != NULL) ? 1 : 0;
  }
  SDL_Event ev;
  SDL_zero (ev);
  ev.type= vue_dialog_event;
  ev.user.code= code;
  ev.user.data1= userdata;
  ev.user.data2= file;
  if (!SDL_PushEvent (&ev)) {
    // the result is lost (and leaks: it may not be freed here)
    SDL_Log ("cannot deliver the result of the file dialog: %s", SDL_GetError ());
    SDL_free (file);
  }
}

// The answer of the file chooser of TeXmacs (progs/utils/misc/file-
// chooser.scm), given to the chooser widget as that of a dialog of SDL:
// the system path chosen, or anything else when it was cancelled. The
// path names one file, as that of a dialog of the system: it is taken as
// it is, not as a pattern or a list of paths (a*b.tm, a:b.tm, #922)
class vue_chooser_answer_rep: public command_rep {
  widget wid;
public:
  vue_chooser_answer_rep (widget w): wid (w) {}
  void answer (object args) {
    vue_chooser_widget_rep* w=
      dynamic_cast<vue_chooser_widget_rep*> (wid.rep);
    if (w == NULL) return;
    if (is_string (args)) {
      c_string name (as_string (args));
      w->callback ((char*) name, true);
    }
    else if (is_list (args) && !is_null (args) && is_string (car (args))) {
      // an image with the width, height and position typed: as Widkit's
      // chooser gives it, (list url "w" "h" "x" "y")
      string r= "(list (system-literal->url " * scm_quote (as_string (car (args))) * ")";
      for (object l= cdr (args); is_list (l) && !is_null (l); l= cdr (l))
        r << " " << scm_quote (is_string (car (l)) ? as_string (car (l)) : string (""));
      w->file= r * ")";
      w->cmd ();
      if (!is_nil (w->quit)) w->quit ();
    }
    else w->callback (NULL);
  }
  void apply () { answer (object (false)); }
  void apply (object args) { answer (args); }
  tm_ostream& print (tm_ostream& out) { return out << "<file chooser answer>"; }
};

// called from the main loop when the event pushed above arrives
static void
vue_dialog_finish (vue_dialog_result* res, char* file, int code) {
  if (code == 2 && res != NULL &&
      dynamic_cast<vue_chooser_widget_rep*> (res->wid.rep) != NULL) {
    // no dialog of the system could be shown: on Linux, SDL shows those of
    // the desktop portal or of the program zenity, and the system may have
    // neither (issue #374): the file chooser of TeXmacs, made of its
    // widgets, comes instead (SDL's error is on the terminal)
    SDL_free (file);
    vue_chooser_widget_rep* w=
      dynamic_cast<vue_chooser_widget_rep*> (res->wid.rep);
    command c= tm_new<vue_chooser_answer_rep> (res->wid);
    object done= tmscm_to_object (blackbox_to_tmscm (close_box<command> (c)));
    array<object> args;
    args << done << object (w->win_title) << object (w->file_type)
         << object (w->prompt != "") << object (w->directory)
         << object (w->file);
    call ("open-file-chooser", args);
    tm_delete (res);
    return;
  }
  if (res == NULL) { SDL_free (file); return; }
  bool chosen= (code == 1);
  res->chosen= chosen && file != NULL;
  if (res->chosen) res->file= string (file, (int) strlen (file));
  SDL_free (file);
  vue_chooser_widget_rep* w=
    dynamic_cast<vue_chooser_widget_rep*> (res->wid.rep);
  if (w != NULL) {
    if (res->chosen) {
      c_string name (res->file);
      w->callback ((char*) name, true); // a path of the system (#905)
    }
    else w->callback (NULL);
  }
  tm_delete (res);
}

#ifdef __EMSCRIPTEN__
/******************************************************************************
* The file dialogs of the browser
*
* SDL has none there: the dialogs are the panel of the files of the page
* (tmFiles in misc/wasm/files.js), which shows the home directory kept in
* the browser and brings files in (upload of files, folders, zips) and out
* (a copy of a saved file is downloaded); its answer is handed over as
* SDL's callback would.
******************************************************************************/

EM_JS_DEPS (vue_web_dialogs, "$withStackSave,$stringToUTF8OnStack,$UTF8ToString");

EM_JS (void, vue_web_open_dialog, (void* res, const char* accept), {
  tmFiles.open (UTF8ToString (accept), function (path) {
    withStackSave (function () {
      _vue_web_dialog_done (res, path ? stringToUTF8OnStack (path) : 0);
    });
  });
});

EM_JS (void, vue_web_save_dialog, (void* res, const char* name), {
  tmFiles.save (UTF8ToString (name), function (path) {
    withStackSave (function () {
      _vue_web_dialog_done (res, path ? stringToUTF8OnStack (path) : 0);
    });
  });
});

// the answer of a dialog of the page (path NULL: cancelled)
extern "C" EMSCRIPTEN_KEEPALIVE void
vue_web_dialog_done (void* res, const char* path) {
  const char* list[2]= { path, NULL };
  try { file_dialog_callback (res, list, 0); }
  catch (string msg) { handle_exceptions (); } // (see loop_iteration)
  gui_needs_update= true;
}

// the suffixes of the files which may be chosen, for the file input
static string
web_accept (string file_type) {
  if (file_type == "image") return "image/*,.pdf,.eps,.ps,.svg";
  if (file_type == "directory" || file_type == "generic") return "";
  tree sufs= as_tree (call ("format-get-suffixes*", file_type));
  string acc;
  if (is_tuple (sufs))
    for (int i= 0; i < N(sufs); i++) {
      if (N(acc) > 0) acc << ",";
      acc << "." << as_string (sufs[i]);
    }
  return acc;
}
#endif

void
vue_chooser_widget_rep::perform_dialog (vue_window win) {
#ifdef __EMSCRIPTEN__
  (void) win;
  vue_dialog_result* wres= tm_new<vue_dialog_result> ();
  wres->wid= abstract (this);
  wres->chosen= false;
  if (file_type == "directory") vue_web_dialog_done ((void*) wres, NULL);
  else if (prompt != "") {
    c_string cname (file);
    vue_web_save_dialog ((void*) wres, cname);
  }
  else {
    c_string cacc (web_accept (file_type));
    vue_web_open_dialog ((void*) wres, cacc);
  }
  return;
#endif
 
  c_string caption (win_title);
  c_string tmp1 (directory);
  c_string tmp2 (file);

  string filter;
  // Define file filters
  static const SDL_DialogFileFilter all_filters[] = {
      { "PNG Images",  "png" },
      { "JPEG Images", "jpg;jpeg" },
      { "PDF Images", "pdf" },
      { "All Files",   "*" }
  };

  // The filters of the dialog. SDL keeps the pointer until its callback
  // runs, so what we build lives in static storage; one dialog is open at
  // a time. The strings are held by c_strings rather than freed at once.
  static SDL_DialogFileFilter type_filters[2];
  static c_string filter_name, filter_pattern;
  void *sdl_filters= NULL;
  int sdl_n_filters= 0;
  SDL_FileDialogType sdl_type;
  
  if (prompt != "")
    sdl_type= SDL_FILEDIALOG_SAVEFILE;
  else if (file_type == "directory")
    sdl_type= SDL_FILEDIALOG_OPENFOLDER;
  else
    sdl_type= SDL_FILEDIALOG_OPENFILE;

  if (file_type == "image") {
    sdl_n_filters= 4;
    sdl_filters= (void*) all_filters;
  } else if (file_type == "directory" || file_type == "generic") {
    sdl_n_filters= 0;
  } else {
    // the name of the format and the suffixes it is known by, e.g.
    // "TeXmacs document" and "tm;ts;tp", plus a catch-all
    filter= as_string (call ("format-get-name", file_type));
    // (tuple "tm" "ts" "tp"), a list of Scheme: read as a tree, it gave no
    // suffix, and the filter took every file
    array<object> sufs= as_array_object (call ("format-get-suffixes*",
                                               file_type));
    string pat;
    for (int i= 1; i < N(sufs); i++) {
      if (N(pat) > 0) pat << ";";
      pat << as_string (sufs[i]);
    }
    if (N(pat) == 0) pat= "*";
    filter_name= c_string (filter);
    filter_pattern= c_string (pat);
    type_filters[0].name= filter_name;
    type_filters[0].pattern= filter_pattern;
    type_filters[1].name= "All Files";
    type_filters[1].pattern= "*";
    sdl_filters= (void*) type_filters;
    sdl_n_filters= 2;
#ifdef OS_MACOS
    // a catch-all filter makes SDL give the panel of macOS no types at all:
    // a name typed without a suffix then got none, and the panel asked
    // about replacing the file of that name rather than the one saved
    // (#400); the panel takes other suffixes anyway (SDL allows them)
    if (sdl_type == SDL_FILEDIALOG_SAVEFILE) sdl_n_filters= 1;
#endif
  }
 
  // Create and set dialog properties
  SDL_PropertiesID props = SDL_CreateProperties();
  if (sdl_n_filters > 0) {
    SDL_SetPointerProperty(props, SDL_PROP_FILE_DIALOG_FILTERS_POINTER, sdl_filters);
    SDL_SetNumberProperty(props, SDL_PROP_FILE_DIALOG_NFILTERS_NUMBER, sdl_n_filters);
  }
  if (win) {
    SDL_SetPointerProperty(props, SDL_PROP_FILE_DIALOG_WINDOW_POINTER, win->platform_window ());
  }
  SDL_SetBooleanProperty(props, SDL_PROP_FILE_DIALOG_MANY_BOOLEAN, false); // single file
  SDL_SetStringProperty(props, SDL_PROP_FILE_DIALOG_TITLE_STRING, caption);
#if defined(OS_MACOS) || defined(_WIN32) || defined(__EMSCRIPTEN__)
  SDL_SetStringProperty(props, SDL_PROP_FILE_DIALOG_ACCEPT_STRING, sdl_type == SDL_FILEDIALOG_SAVEFILE ? "Save" : "Open");
  SDL_SetStringProperty(props, SDL_PROP_FILE_DIALOG_CANCEL_STRING, "Cancel");
#else
  // No labels for the buttons on Linux: SDL passes them to zenity as
  // --ok-label and --cancel-label, which zenity 4 refuses for a file
  // selection ("--ok-label is not supported for this dialog", exit code
  // 255, #456), and no dialog came; the dialogs of the desktop portal and
  // of zenity have these buttons anyway, in the language of the desktop
#endif
  // the folder (or file, for the save dialogs) the dialog starts at;
  // SDL_GetPrefPath was used here by mistake: it creates a preferences
  // folder named after its arguments under Application Support
  // A save dialog takes the location for the file proposed: without a file,
  // the directory was taken for one, and the dialogs of Linux proposed its
  // name (the home: the name of the user, #400); a document of TeXmacs is
  // proposed as untitled.tm there
  string location= directory;
  string proposed= file;
  if (N(proposed) == 0 && N(directory) > 0 &&
      sdl_type == SDL_FILEDIALOG_SAVEFILE && file_type == "texmacs")
    proposed= "untitled.tm";
  if (N(proposed) > 0 && sdl_type == SDL_FILEDIALOG_SAVEFILE)
    location= as_string (url_system_literal (directory) *
                         url_system_literal (proposed)); // (#922)
  // A dialog given a folder starts inside it: SDL (zenity's --filename, the
  // current_folder and current_name of the desktop portal) cuts the location
  // at its last slash, so that /home/user opened /home with "user"
  // selected, or proposed "user" as the name of the file saved (#665, item
  // 3); only its folder dialogs add the final slash. (A save dialog given a
  // file keeps it.)
  bool folder_slash= false;
#if !defined(OS_MACOS) && !defined(_WIN32) && !defined(__EMSCRIPTEN__)
  folder_slash= true;
#endif
  bool is_folder= (sdl_type != SDL_FILEDIALOG_SAVEFILE || N(proposed) == 0);
  if (folder_slash && is_folder &&
      N(location) > 0 && location[N(location) - 1] != '/')
    location << "/";
  c_string tmp3 (location);
  if (N(location) > 0)
    SDL_SetStringProperty(props, SDL_PROP_FILE_DIALOG_LOCATION_STRING, tmp3);

  // Show the dialog (non-blocking); the result comes back through an event
  vue_dialog_result* res= tm_new<vue_dialog_result> ();
  res->wid= abstract (this);
  res->chosen= false;
  // TEXMACS_VUE_NO_FILE_DIALOG=1: the file chooser of TeXmacs, as where the
  // system has no dialog (also for tests, on systems which always have one)
  static bool no_dialog= (get_env ("TEXMACS_VUE_NO_FILE_DIALOG") == "1");
  if (no_dialog) {
    SDL_SetError ("TEXMACS_VUE_NO_FILE_DIALOG is set");
    file_dialog_callback ((void*) res, NULL, 0);
  }
  else
    SDL_ShowFileDialogWithProperties (sdl_type,
                                      file_dialog_callback,
                                      (void*) res,
                                      props);
  SDL_DestroyProperties(props);
}


//*****************************************************************************
//*****************************************************************************
// Boring auxiliary functions

/******************************************************************************
* Set up keyboard
******************************************************************************/

void
map (int key, string s) {
  lower_key (key)= s;
  upper_key (key)= "S-" * s;
}

void
Map (int key, string s) {
  lower_key (key)= s;
  upper_key (key)= s;
}

void
MMap (int key, string s1, string s2) {
  lower_key (key)= s1;
  upper_key (key)= s2;
}

void
initialize_keyboard () {
  static bool initialized= false;
  if (initialized) return;
  initialized= true;
  
  // Latin characters
  MMap (SDLK_A, "a", "A");
  MMap (SDLK_B, "b", "B");
  MMap (SDLK_C, "c", "C");
  MMap (SDLK_D, "d", "D");
  MMap (SDLK_E, "e", "E");
  MMap (SDLK_F, "f", "F");
  MMap (SDLK_G, "g", "G");
  MMap (SDLK_H, "h", "H");
  MMap (SDLK_I, "i", "I");
  MMap (SDLK_J, "j", "J");
  MMap (SDLK_K, "k", "K");
  MMap (SDLK_L, "l", "L");
  MMap (SDLK_M, "m", "M");
  MMap (SDLK_N, "n", "N");
  MMap (SDLK_O, "o", "O");
  MMap (SDLK_P, "p", "P");
  MMap (SDLK_Q, "q", "Q");
  MMap (SDLK_R, "r", "R");
  MMap (SDLK_S, "s", "S");
  MMap (SDLK_T, "t", "T");
  MMap (SDLK_U, "u", "U");
  MMap (SDLK_V, "v", "V");
  MMap (SDLK_W, "w", "W");
  MMap (SDLK_X, "x", "X");
  MMap (SDLK_Y, "y", "Y");
  MMap (SDLK_Z, "z", "Z");

  Map (SDLK_0, "0");
  Map (SDLK_1, "1");
  Map (SDLK_2, "2");
  Map (SDLK_3, "3");
  Map (SDLK_4, "4");
  Map (SDLK_5, "5");
  Map (SDLK_6, "6");
  Map (SDLK_7, "7");
  Map (SDLK_8, "8");
  Map (SDLK_9, "9");

  // Standard ASCII Symbols
  Map (SDLK_EXCLAIM, "!");
  Map (SDLK_DBLAPOSTROPHE, "\x22");
  Map (SDLK_HASH, "#");
  Map (SDLK_DOLLAR, "$");
  Map (SDLK_PERCENT, "%");
  Map (SDLK_AMPERSAND, "&");
  Map (SDLK_APOSTROPHE, "'");
  Map (SDLK_LEFTPAREN, "(");
  Map (SDLK_RIGHTPAREN, ")");
  Map (SDLK_ASTERISK, "*");
  Map (SDLK_PLUS, "+");
  Map (SDLK_COMMA, ",");
  Map (SDLK_MINUS, "-");
  Map (SDLK_PERIOD, ".");
  Map (SDLK_SLASH, "/");
  Map (SDLK_COLON, ":");
  Map (SDLK_SEMICOLON, ";");
  Map (SDLK_LESS, "<");
  Map (SDLK_EQUALS, "=");
  Map (SDLK_GREATER, ">");
  Map (SDLK_QUESTION, "?");
  Map (SDLK_AT, "@");
  Map (SDLK_LEFTBRACKET, "[");
  Map (SDLK_BACKSLASH, "\\");
  Map (SDLK_RIGHTBRACKET, "]");
  Map (SDLK_CARET, "^");
  Map (SDLK_UNDERSCORE, "_");
  Map (SDLK_GRAVE, "`");
  // "{", "|" and "}" are typed with a modifier and come as text events;
  // mapping them here overwrote the "[", "]" entries of the same scancodes
  //Map (SDLK_TILDA, "~");

  // dead keys
  Map (0xFE50, "grave");
  Map (0xFE51, "acute");
  Map (0xFE52, "hat");
  Map (0xFE53, "tilde");
  Map (0xFE54, "macron");
  Map (0xFE55, "breve");
  Map (0xFE56, "abovedot");
  Map (0XFE57, "umlaut");
  Map (0xFE58, "abovering");
  Map (0xFE59, "doubleacute");
  Map (0xFE5A, "check");
  Map (0xFE5B, "cedilla");
  Map (0xFE5C, "ogonek");
  Map (0xFE5D, "iota");
  Map (0xFE5E, "voicedsound");
  Map (0xFE5F, "semivoicedsound");
  Map (0xFE60, "belowdot");
  
  // Special control keys
  Map (SDLK_PAGEUP, "pageup");
  Map (SDLK_PAGEDOWN, "pagedown");
  Map (SDLK_UNDO, "undo");
//  Map (SDLK_REDO, "redo");
  Map (SDLK_CANCEL, "cancel");

  // Control keys
  map (SDLK_SPACE, "space");
  map (SDLK_RETURN, "return");
  map (SDLK_BACKSPACE, "backspace");
  map (SDLK_DELETE, "delete");
  map (SDLK_INSERT, "insert");
  map (SDLK_TAB, "tab");
  // shift+tab: SDL folds the shift into the key, which is S-tab as in Qt
  Map (SDLK_LEFT_TAB, "S-tab");
  map (SDLK_ESCAPE, "escape");
  map (SDLK_LEFT, "left");
  map (SDLK_RIGHT, "right");
  map (SDLK_UP, "up");
  map (SDLK_DOWN, "down");
  map (SDLK_PAGEUP, "pageup");
  map (SDLK_PAGEDOWN, "pagedown");
  map (SDLK_HOME, "home");
  map (SDLK_END, "end");
  map (SDLK_F1, "F1");
  map (SDLK_F2, "F2");
  map (SDLK_F3, "F3");
  map (SDLK_F4, "F4");
  map (SDLK_F5, "F5");
  map (SDLK_F6, "F6");
  map (SDLK_F7, "F7");
  map (SDLK_F8, "F8");
  map (SDLK_F9, "F9");
  map (SDLK_F10, "F10");
  map (SDLK_F11, "F11");
  map (SDLK_F12, "F12");
  map (SDLK_F13, "F13");
  map (SDLK_F14, "F14");
  map (SDLK_F15, "F15");
  map (SDLK_F16, "F16");
  map (SDLK_F17, "F17");
  map (SDLK_F18, "F18");
  map (SDLK_F19, "F19");
  map (SDLK_F20, "F20");
  // map (SDLK_Mode_switch, "modeswitch");

  // Keypad keys
  Map (SDLK_KP_SPACE, "K-space");
  Map (SDLK_KP_ENTER, "K-return");
//  Map (SDLK_KP_DELETE, "K-delete");
//  Map (SDLK_KP_INSERT, "K-insert");
  Map (SDLK_KP_TAB, "K-tab");
//  Map (SDLK_KP_LEFT, "K-left");
//  Map (SDLK_KP_Right, "K-right");
//  Map (SDLK_KP_Up, "K-up");
//  Map (SDLK_KP_Down, "K-down");
//  Map (SDLK_KP_Page_Up, "K-pageup");
//  Map (SDLK_KP_Page_Down, "K-pagedown");
//  Map (SDLK_KP_Home, "K-home");
//  Map (SDLK_KP_Begin, "K-begin");
//  Map (SDLK_KP_End, "K-end");
//  Map (SDLK_KP_F1, "K-F1");
//  Map (SDLK_KP_F2, "K-F2");
//  Map (SDLK_KP_F3, "K-F3");
//  Map (SDLK_KP_F4, "K-F4");
  Map (SDLK_KP_EQUALS, "K-=");
  Map (SDLK_KP_MULTIPLY, "K-*");
  Map (SDLK_KP_PLUS, "K-+");
  Map (SDLK_KP_MINUS, "K--");
  Map (SDLK_KP_PERIOD, "K-.");
  Map (SDLK_KP_COMMA, "K-,");
  Map (SDLK_KP_DIVIDE, "K-/");
  Map (SDLK_KP_0, "K-0");
  Map (SDLK_KP_1, "K-1");
  Map (SDLK_KP_2, "K-2");
  Map (SDLK_KP_3, "K-3");
  Map (SDLK_KP_4, "K-4");
  Map (SDLK_KP_5, "K-5");
  Map (SDLK_KP_6, "K-6");
  Map (SDLK_KP_7, "K-7");
  Map (SDLK_KP_8, "K-8");
  Map (SDLK_KP_9, "K-9");

  // Miscellaneous
  Map (0x20ac, "euro");
}

/******************************************************************************
* SDL3 event logger
******************************************************************************/


// The name of a key for TeXmacs, from the text it types (in the Cork
// encoding of utf8_to_cork), as the Qt port names it (QTMKeyboardEvent.cpp):
// a symbol without its brackets, which the editor puts back ("<alpha>"
// gives "alpha"), and "<" and ">" as themselves. A key "<less>" was
// inserted as "<<less>>": a broken string in the document, whose cursor
// then went past its end ("bad path", a crash, after a Backspace).
static string
cork_key (string r) {
  int n= N(r);
  if (n >= 3 && r[0] == '<' && r[1] != '#' && r[n-1] == '>' &&
      search_forwards ("<", 1, r) < 0)
    r= r (1, n-1);
  if (r == "less") return "<";
  if (r == "gtr") return ">";
  return r;
}

// The key of the US layout at the place of a key, for a shortcut typed on
// a layout which is not Latin (Russian, Greek...): control+С is C-c, as in
// the Qt port and the native applications. SDL gives it with its keycode
// options (latin_letters, the default); the letters and the digits are
// taken from their place otherwise. SDLK_UNKNOWN if there is none.
static SDL_Keycode
latin_key (SDL_Scancode scancode) {
  SDL_Keycode k= SDL_GetKeyFromScancode (scancode, SDL_KMOD_NONE, true);
  if (k >= 0x20 && k < 0x7f) return k;
  if (scancode >= SDL_SCANCODE_A && scancode <= SDL_SCANCODE_Z)
    return (SDL_Keycode) ('a' + (scancode - SDL_SCANCODE_A));
  if (scancode >= SDL_SCANCODE_1 && scancode <= SDL_SCANCODE_9)
    return (SDL_Keycode) ('1' + (scancode - SDL_SCANCODE_1));
  if (scancode == SDL_SCANCODE_0) return SDLK_0;
  return SDLK_UNKNOWN;
}

static string
lookup_key (SDL_Scancode scancode, SDL_Keymod mod, bool* produces_text,
            string* echo) {
  SDL_Keymod orig_mod= mod;
  SDL_Keycode key= postprocess_key_event (scancode, &mod, false);
  if (key == SDLK_UNKNOWN) return ""; // it is only a modifier, we ignore it
  bool command= (mod & (SDL_KMOD_CTRL | SDL_KMOD_ALT | SDL_KMOD_GUI)) != 0;
  // shift+space is a key of its own (S-space), as in the Qt port; the text
  // event would have made it a plain space
  bool shift_space= (key == SDLK_SPACE && (mod & SDL_KMOD_SHIFT) != 0);
  // a character key without a command modifier types text: the system
  // sends the text (composed with the dead keys and the input method) in a
  // text event, which is delivered instead of the key
  if (produces_text != NULL)
    *produces_text= (key >= 0x20 && key != 0x7f && (key & SDLK_SCANCODE_MASK) == 0 &&
                     !command && !shift_space);
  // a shortcut on a key which is not Latin: its Latin equivalent with all
  // the modifiers (the character was returned without them, so that
  // control+С inserted a С)
  if (command && key >= 0x80 && (key & SDLK_SCANCODE_MASK) == 0) {
    SDL_Keycode latin= latin_key (scancode);
    if (latin != SDLK_UNKNOWN) {
      mod= orig_mod;
      key= latin;
      if (key >= 'a' && key <= 'z' && (mod & SDL_KMOD_SHIFT) != 0) {
        key= key - 'a' + 'A'; // C-A, as control+shift+a on a Latin layout
        mod&= ~SDL_KMOD_SHIFT;
      }
    }
  }

  if (DEBUG_VUE_EVENTS)
    debug_events << "postprocessed key: " << SDL_GetKeyName (key) << " " << print_modifiers (mod) << LF;

  const char* str= SDL_GetKeyName (key);
  string r (str, (int)strlen (str));
  r= cork_key (utf8_to_cork (r));
  // a character with no modifier left (the text event types it)
  if (contains_unicode_char (r) && !command) return r;
  string s=r;
  if ((key >= 'A') && (key <= 'Z')) s= upper_key[key - 'A' + 'a'];
  else if ((key >= 'a') && (key <= 'z')) s= lower_key[key];
  else if (lower_key->contains(key))  s= lower_key [key];
  if ((N(s)>=2) && (s[0]=='K') && (s[1]=='-')) s= s (2, N(s));
  // the text which SDL also sends for a key delivered as a key without a
  // command modifier: the digits and operators of the keypad, the space
  if (echo != NULL && !command) {
    if (s == "space") *echo= " ";
    else if (N(s) == 1) *echo= s;
  }

  if (mod & SDL_KMOD_SHIFT) s= "S-" * s;
  if (mod & SDL_KMOD_CTRL)  s= "C-" * s;
  if (mod & SDL_KMOD_ALT)   s= "A-" * s;
  if (mod & SDL_KMOD_GUI)   s= "M-" * s;
  if (DEBUG_VUE_EVENTS) debug_events << "key press: " << s << LF;
  return s;
}

// Print modifier info
static string
print_modifiers (SDL_Keymod mod) {
  string s;
  s << " Modifers: [" << as_string (mod) << " ";
  
  // If there are none then say so and return.
  if( mod == SDL_KMOD_NONE ){
    s << "None ]\n";
    return s;
  }
  
  // Check for the presence of each SDLMod value
  if( mod & SDL_KMOD_NUM )    s << "NUMLOCK ";
  if( mod & SDL_KMOD_CAPS )   s << "CAPSLOCK ";
  if( mod & SDL_KMOD_LCTRL )  s << "LCTRL ";
  if( mod & SDL_KMOD_RCTRL )  s << "RCTRL ";
  if( mod & SDL_KMOD_RSHIFT ) s << "RSHIFT ";
  if( mod & SDL_KMOD_LSHIFT ) s << "LSHIFT ";
  if( mod & SDL_KMOD_RALT )   s << "RALT ";
  if( mod & SDL_KMOD_LALT )   s << "LALT ";
  if( mod & SDL_KMOD_RGUI )   s << "RGUI ";
  if( mod & SDL_KMOD_LGUI )   s << "LGUI ";
  if( mod & SDL_KMOD_CTRL )   s << "CTRL ";
  if( mod & SDL_KMOD_SHIFT )  s << "SHIFT ";
  if( mod & SDL_KMOD_ALT )    s << "ALT ";
  if( mod & SDL_KMOD_GUI )    s << "GUI ";
  s << "]";
  return s;
}

// Print all information about a key event
static string
print_key_info ( SDL_KeyboardEvent *key ) {
  string s;
  // Is it a release or a press?
  s <<  (key->type == SDL_EVENT_KEY_UP ? "Release:- " : "Press:- ");
  // Print the hardware scancode first
  s << "Scancode: " << as_hexadecimal (key->scancode);
  // Print the name of the key
  s << ", Name: " << SDL_GetKeyName (key->key);
  // Print modifier info
  s << print_modifiers (key->mod);
  return s;
}



#define SDL_EVENT_TYPE_LIST \
  X(SDL_EVENT_FIRST) \
  X(SDL_EVENT_QUIT) \
  X(SDL_EVENT_TERMINATING) \
  X(SDL_EVENT_LOW_MEMORY) \
  X(SDL_EVENT_WILL_ENTER_BACKGROUND) \
  X(SDL_EVENT_DID_ENTER_BACKGROUND) \
  X(SDL_EVENT_WILL_ENTER_FOREGROUND) \
  X(SDL_EVENT_DID_ENTER_FOREGROUND) \
  X(SDL_EVENT_LOCALE_CHANGED) \
  X(SDL_EVENT_SYSTEM_THEME_CHANGED) \
  X(SDL_EVENT_DISPLAY_ORIENTATION) \
  X(SDL_EVENT_DISPLAY_ADDED) \
  X(SDL_EVENT_DISPLAY_REMOVED) \
  X(SDL_EVENT_DISPLAY_MOVED) \
  X(SDL_EVENT_DISPLAY_DESKTOP_MODE_CHANGED) \
  X(SDL_EVENT_DISPLAY_CURRENT_MODE_CHANGED) \
  X(SDL_EVENT_DISPLAY_CONTENT_SCALE_CHANGED) \
  X(SDL_EVENT_WINDOW_SHOWN) \
  X(SDL_EVENT_WINDOW_HIDDEN) \
  X(SDL_EVENT_WINDOW_EXPOSED) \
  X(SDL_EVENT_WINDOW_MOVED) \
  X(SDL_EVENT_WINDOW_RESIZED) \
  X(SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED) \
  X(SDL_EVENT_WINDOW_METAL_VIEW_RESIZED) \
  X(SDL_EVENT_WINDOW_MINIMIZED) \
  X(SDL_EVENT_WINDOW_MAXIMIZED) \
  X(SDL_EVENT_WINDOW_RESTORED) \
  X(SDL_EVENT_WINDOW_MOUSE_ENTER) \
  X(SDL_EVENT_WINDOW_MOUSE_LEAVE) \
  X(SDL_EVENT_WINDOW_FOCUS_GAINED) \
  X(SDL_EVENT_WINDOW_FOCUS_LOST) \
  X(SDL_EVENT_WINDOW_CLOSE_REQUESTED) \
  X(SDL_EVENT_WINDOW_HIT_TEST) \
  X(SDL_EVENT_WINDOW_ICCPROF_CHANGED) \
  X(SDL_EVENT_WINDOW_DISPLAY_CHANGED) \
  X(SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED) \
  X(SDL_EVENT_WINDOW_SAFE_AREA_CHANGED) \
  X(SDL_EVENT_WINDOW_OCCLUDED) \
  X(SDL_EVENT_WINDOW_ENTER_FULLSCREEN) \
  X(SDL_EVENT_WINDOW_LEAVE_FULLSCREEN) \
  X(SDL_EVENT_WINDOW_DESTROYED) \
  X(SDL_EVENT_WINDOW_HDR_STATE_CHANGED) \
  X(SDL_EVENT_KEY_DOWN) \
  X(SDL_EVENT_KEY_UP) \
  X(SDL_EVENT_TEXT_EDITING) \
  X(SDL_EVENT_TEXT_INPUT) \
  X(SDL_EVENT_KEYMAP_CHANGED) \
  X(SDL_EVENT_KEYBOARD_ADDED) \
  X(SDL_EVENT_KEYBOARD_REMOVED) \
  X(SDL_EVENT_TEXT_EDITING_CANDIDATES) \
  X(SDL_EVENT_MOUSE_MOTION) \
  X(SDL_EVENT_MOUSE_BUTTON_DOWN) \
  X(SDL_EVENT_MOUSE_BUTTON_UP) \
  X(SDL_EVENT_MOUSE_WHEEL) \
  X(SDL_EVENT_MOUSE_ADDED) \
  X(SDL_EVENT_MOUSE_REMOVED) \
  X(SDL_EVENT_JOYSTICK_AXIS_MOTION) \
  X(SDL_EVENT_JOYSTICK_BALL_MOTION) \
  X(SDL_EVENT_JOYSTICK_HAT_MOTION) \
  X(SDL_EVENT_JOYSTICK_BUTTON_DOWN) \
  X(SDL_EVENT_JOYSTICK_BUTTON_UP) \
  X(SDL_EVENT_JOYSTICK_ADDED) \
  X(SDL_EVENT_JOYSTICK_REMOVED) \
  X(SDL_EVENT_JOYSTICK_BATTERY_UPDATED) \
  X(SDL_EVENT_JOYSTICK_UPDATE_COMPLETE) \
  X(SDL_EVENT_GAMEPAD_AXIS_MOTION) \
  X(SDL_EVENT_GAMEPAD_BUTTON_DOWN) \
  X(SDL_EVENT_GAMEPAD_BUTTON_UP) \
  X(SDL_EVENT_GAMEPAD_ADDED) \
  X(SDL_EVENT_GAMEPAD_REMOVED) \
  X(SDL_EVENT_GAMEPAD_REMAPPED) \
  X(SDL_EVENT_GAMEPAD_TOUCHPAD_DOWN) \
  X(SDL_EVENT_GAMEPAD_TOUCHPAD_MOTION) \
  X(SDL_EVENT_GAMEPAD_TOUCHPAD_UP) \
  X(SDL_EVENT_GAMEPAD_SENSOR_UPDATE) \
  X(SDL_EVENT_GAMEPAD_UPDATE_COMPLETE) \
  X(SDL_EVENT_GAMEPAD_STEAM_HANDLE_UPDATED) \
  X(SDL_EVENT_FINGER_DOWN) \
  X(SDL_EVENT_FINGER_UP) \
  X(SDL_EVENT_FINGER_MOTION) \
  X(SDL_EVENT_FINGER_CANCELED) \
  X(SDL_EVENT_CLIPBOARD_UPDATE) \
  X(SDL_EVENT_DROP_FILE) \
  X(SDL_EVENT_DROP_TEXT) \
  X(SDL_EVENT_DROP_BEGIN) \
  X(SDL_EVENT_DROP_COMPLETE) \
  X(SDL_EVENT_DROP_POSITION) \
  X(SDL_EVENT_AUDIO_DEVICE_ADDED) \
  X(SDL_EVENT_AUDIO_DEVICE_REMOVED) \
  X(SDL_EVENT_AUDIO_DEVICE_FORMAT_CHANGED) \
  X(SDL_EVENT_SENSOR_UPDATE) \
  X(SDL_EVENT_PEN_PROXIMITY_IN) \
  X(SDL_EVENT_PEN_PROXIMITY_OUT) \
  X(SDL_EVENT_PEN_DOWN) \
  X(SDL_EVENT_PEN_UP) \
  X(SDL_EVENT_PEN_BUTTON_DOWN) \
  X(SDL_EVENT_PEN_BUTTON_UP) \
  X(SDL_EVENT_PEN_MOTION) \
  X(SDL_EVENT_PEN_AXIS) \
  X(SDL_EVENT_CAMERA_DEVICE_ADDED) \
  X(SDL_EVENT_CAMERA_DEVICE_REMOVED) \
  X(SDL_EVENT_CAMERA_DEVICE_APPROVED) \
  X(SDL_EVENT_CAMERA_DEVICE_DENIED) \
  X(SDL_EVENT_RENDER_TARGETS_RESET) \
  X(SDL_EVENT_RENDER_DEVICE_RESET) \
  X(SDL_EVENT_RENDER_DEVICE_LOST) \
  X(SDL_EVENT_PRIVATE0) \
  X(SDL_EVENT_PRIVATE1) \
  X(SDL_EVENT_PRIVATE2) \
  X(SDL_EVENT_PRIVATE3) \
  X(SDL_EVENT_POLL_SENTINEL) \
  X(SDL_EVENT_USER) \
  X(SDL_EVENT_LAST) \
  X(SDL_EVENT_ENUM_PADDING)

const char*
SDL_EventTypeToString (Uint32 type) {
  switch (type) {
#define X(name) case name: return #name;
    SDL_EVENT_TYPE_LIST
#undef X
    default:
      return "SDL_EVENT_UNKNOWN";
  }
}

void
sdl_log_event (const SDL_Event *event) {
  if (!event) return;
  
  switch (event->type) {
      // Quit
    case SDL_EVENT_QUIT:
      SDL_Log ("Event: SDL_QUIT");
      break;
      
      // Keyboard
    case SDL_EVENT_KEY_DOWN:
    case SDL_EVENT_KEY_UP:
      SDL_Log ("Event: %s - Key: %s (Scancode: %d, Mod: 0x%x, Repeat: %d)",
               event->type == SDL_EVENT_KEY_DOWN ? "KEY_DOWN" : "KEY_UP",
               SDL_GetKeyName(event->key.key),
               event->key.scancode,
               event->key.mod,
               event->key.repeat);
      break;
      
      // Mouse motion
    case SDL_EVENT_MOUSE_MOTION:
      SDL_Log ("Event: MOUSE_MOTION - x: %f, y: %f, xrel: %f, yrel: %f",
               event->motion.x, event->motion.y,
               event->motion.xrel, event->motion.yrel);
      break;
      
      // Mouse buttons
    case SDL_EVENT_MOUSE_BUTTON_DOWN:
    case SDL_EVENT_MOUSE_BUTTON_UP:
      SDL_Log ("Event: %s - Button: %d, Clicks: %d, x: %f, y: %f",
               event->type == SDL_EVENT_MOUSE_BUTTON_DOWN ? "MOUSE_BUTTON_DOWN" : "MOUSE_BUTTON_UP",
               event->button.button, event->button.clicks,
               event->button.x, event->button.y);
      break;
      
      // Mouse wheel
    case SDL_EVENT_MOUSE_WHEEL:
      SDL_Log ("Event: MOUSE_WHEEL - x: %f, y: %f, direction: %d",
               event->wheel.x, event->wheel.y,
               event->wheel.direction);
      break;
      
      // Text input
    case SDL_EVENT_TEXT_INPUT:
      SDL_Log ("Event: TEXT_INPUT - Text: %s", event->text.text);
      break;
      
    case SDL_EVENT_TEXT_EDITING:
      SDL_Log ("Event: TEXT_EDITING - Text: %s, Start: %d, Length: %d",
               event->edit.text, event->edit.start, event->edit.length);
      break;
      
      // Window events
      
    case SDL_EVENT_WINDOW_SHOWN:
      SDL_Log ("Window %u shown", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_HIDDEN:
      SDL_Log ("Window %u hidden", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_EXPOSED:
      SDL_Log ("Window %u exposed", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_MOVED:
      SDL_Log ("Window %u moved to (%d, %d)",
               event->window.windowID,
               event->window.data1,
               event->window.data2);
      break;
      
    case SDL_EVENT_WINDOW_RESIZED:
      SDL_Log ("Window %u resized to %dx%d",
               event->window.windowID,
               event->window.data1,
               event->window.data2);
      break;
      
    case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED:
      SDL_Log ("Window %u pixel size changed to %dx%d",
               event->window.windowID,
               event->window.data1,
               event->window.data2);
      break;
      
    case SDL_EVENT_WINDOW_MINIMIZED:
      SDL_Log ("Window %u minimized", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_MAXIMIZED:
      SDL_Log ("Window %u maximized", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_RESTORED:
      SDL_Log ("Window %u restored", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_MOUSE_ENTER:
      SDL_Log ("Mouse entered window %u", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_MOUSE_LEAVE:
      SDL_Log ("Mouse left window %u", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_FOCUS_GAINED:
      SDL_Log ("Window %u gained keyboard focus", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_FOCUS_LOST:
      SDL_Log ("Window %u lost keyboard focus", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_CLOSE_REQUESTED:
      SDL_Log ("Window %u close requested", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_HIT_TEST:
      SDL_Log ("Window %u hit test event", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_ICCPROF_CHANGED:
      SDL_Log ("Window %u ICC profile changed", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_DISPLAY_CHANGED:
      SDL_Log ("Window %u moved to display %d", event->window.windowID, event->window.data1);
      break;
      
    case SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED:
      SDL_Log ("Window %u display scale changed to %d", event->window.windowID, event->window.data1);
      break;
      
    case SDL_EVENT_WINDOW_SAFE_AREA_CHANGED:
      SDL_Log ("Window %u safe area changed", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_OCCLUDED:
      SDL_Log ("Window %u occluded", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_ENTER_FULLSCREEN:
      SDL_Log ("Window %u entered fullscreen", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_LEAVE_FULLSCREEN:
      SDL_Log ("Window %u left fullscreen", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_DESTROYED:
      SDL_Log ("Window %u destroyed", event->window.windowID);
      break;
      
    case SDL_EVENT_WINDOW_HDR_STATE_CHANGED:
      SDL_Log ("Window %u HDR state changed", event->window.windowID);
      break;
      
      // Game controller (SDL_Gamepad)
    case SDL_EVENT_GAMEPAD_ADDED:
      SDL_Log ("Event: GAMEPAD_ADDED - Device Index: %d", event->gdevice.which);
      break;
      
    case SDL_EVENT_GAMEPAD_REMOVED:
      SDL_Log ("Event: GAMEPAD_REMOVED - Instance ID: %d", event->gdevice.which);
      break;
      
    case SDL_EVENT_GAMEPAD_BUTTON_DOWN:
    case SDL_EVENT_GAMEPAD_BUTTON_UP:
      SDL_Log ("Event: %s - Button: %d, Instance ID: %d",
               event->type == SDL_EVENT_GAMEPAD_BUTTON_DOWN ? "GAMEPAD_BUTTON_DOWN" : "GAMEPAD_BUTTON_UP",
               event->gbutton.button, event->gbutton.which);
      break;
      
    case SDL_EVENT_GAMEPAD_AXIS_MOTION:
      SDL_Log ("Event: GAMEPAD_AXIS_MOTION - Axis: %d, Value: %d, Instance ID: %d",
               event->gaxis.axis, event->gaxis.value, event->gaxis.which);
      break;
      
      // Touch input
    case SDL_EVENT_FINGER_DOWN:
    case SDL_EVENT_FINGER_UP:
    case SDL_EVENT_FINGER_MOTION:
      SDL_Log ("Event: %s - FingerID: %" SDL_PRIs64 ", x: %f, y: %f, dx: %f, dy: %f, pressure: %f",
               event->type == SDL_EVENT_FINGER_DOWN ? "FINGER_DOWN" :
               event->type == SDL_EVENT_FINGER_UP   ? "FINGER_UP"   : "FINGER_MOTION",
               event->tfinger.fingerID,
               event->tfinger.x, event->tfinger.y,
               event->tfinger.dx, event->tfinger.dy,
               event->tfinger.pressure);
      break;
      
    default:
      SDL_Log ("Event: %s", SDL_EventTypeToString (event->type));
      break;
  }
}

