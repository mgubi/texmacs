/******************************************************************************
* MODULE     : vue_gui.hpp
* DESCRIPTION: Vue GUI
* COPYRIGHT  : (C) 2025  Masssimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef VUE_GUI_H
#define VUE_GUI_H

#include "gui.hpp"
#include "renderer.hpp" // retina_factor, set_retina_factor
#include "font.hpp"
#include "vue_widget.hpp"
#include "clay.h"
#include "wheel_steps.hpp" // qt_wheel_axis

/******************************************************************************
* Themes
*
* Every colour of the interface is a field of vue_theme, and the globals of
* vue_widget.cpp (color_background and friends) are its fields, so that the
* widgets can go on naming them. A theme is chosen with the "gui theme"
* preference: "light", "dark", or "default", which follows the appearance
* of the system (SDL_GetSystemTheme and the SYSTEM_THEME_CHANGED event);
* TEXMACS_VUE_THEME overrides it. Adding a theme means adding a constant of
* this type in vue_widget.cpp and a case in set_vue_theme; a widget which
* needs a colour which is not here should be given a new field rather than
* a literal, or the theme will not cover it.
******************************************************************************/

struct vue_theme {
  Clay_Color shade[4];      // four greys, from the darkest to the lightest
  Clay_Color background;    // dialogs, menus, the surround of the bars
  Clay_Color highlight;     // the element under the pointer
  Clay_Color text;
  Clay_Color text_grey;     // inert and greyed labels
  Clay_Color border;
  Clay_Color field;         // lists, inputs, scrollable areas
  Clay_Color field_focused; // an input which has the keyboard focus
  Clay_Color selection;     // the selected item of a list
  Clay_Color selection_text;
  Clay_Color selection_soft; // ... of an inert list, and a text selection
  Clay_Color button, button_hover, button_down, pressed;
  Clay_Color scrollbar, scrollbar_hover;
  Clay_Color bar_line;      // the lines between the bars of the main window
  Clay_Color bar_mode, bar_focus; // the two lighter bars
  Clay_Color tab_inactive;  // a tab which is not the current one
  Clay_Color canvas;        // around the pages of a document
  Clay_Color balloon, balloon_border; // the help balloons (their text
                                      // is the ordinary text colour)
  Clay_Color pre_edit, pre_edit_line; // the composition of an input method
  Clay_Color cursor;        // the caret of the text inputs
  float radius;             // the corners of the fields, lists and menus
                            // (2x device pixels, see ui_px); 0: square
};

extern vue_theme the_theme;       // the one in use
color theme_color (Clay_Color c); // its TeXmacs equivalent
void  set_vue_theme (string name);
bool  vue_single_window (); // the windows drawn in one (the browser)


// drag state of a scroll bar
typedef struct {
  float clickOrigin;
  float positionOrigin;
  bool vertical; // which thumb the active element (button_logic) is
} ScrollbarData;

// Pending input events and interaction state of a window. The widgets read
// and update this state through the globals of vue_widget.cpp, which are
// loaded from (and stored back to) the window being laid out, see
// gui_init_context / gui_finalize_context.
struct vue_input_state {
  // keyboard events (window relative, consumed by the focused widget)
  string key_event;
  string last_key;
  time_t key_time;
  uint64_t key_stamp;      // SDL timestamp of the last key delivered as a key
                           // (a text event right after it is the same keystroke)
  // pointer events (coordinates are relative to the window)
  string mouse_action;
  time_t mouse_time;
  // signed: a drag may continue outside the window, where SDL reports
  // negative coordinates, and a pointer which left has none at all
  int    mouse_x, mouse_y;
  array<double> mouse_data;
  int    mouse_ticket; // for the "drop" action: the key of its payload
  int    mouse_clicks; // a press: 1, 2 for a double click, 3 for a triple one
  // kinetic scrolling (see wheel_step in vue_gui.cpp): the speed of the
  // wheel estimated from its events, the velocity of the glide after they
  // stop (device pixels per ms), the times of the last step and event
  double wheel_est_x, wheel_est_y;
  double wheel_vx, wheel_vy;
  time_t wheel_time;
  time_t wheel_event_time;
  uint64_t wheel_stamp;    // SDL timestamp of the last wheel event (ns, or ms
                           // of the X server, see wheel_stamp_ms): the
                           // events of a frame are handled together, so the
                           // clock does not tell them apart (see wheel_event)
  bool   wheel_stamp_ms;   // that timestamp is a time of the X server, in ms
                           // (see wheel_interval)
  double wheel_capture_x;  // the deltas of mouse_data as an editor which
  double wheel_capture_y;  // captures the wheel gets them (see push_wheel)
  bool   wheel_precise;    // the stream has fractional deltas (a trackpad)
  bool   wheel_touch;      // the stream is a finger dragged on a touch screen
  bool   wheel_ambiguous;  // the stream opened with whole deltas: a notch?
  // the distance a wheel notch has still to travel (device pixels), the
  // time of the last step of that travel, and the excess which an opening
  // notch would have scrolled if it turns out to come from a trackpad
  double wheel_pend_x, wheel_pend_y;
  double wheel_pend_g;     // the part of that distance which an editor which
                           // captures the wheel gets (see wheel_event)
  double wheel_over_x, wheel_over_y;
  time_t wheel_smooth_time;
  // the fractions of a single step carried to the next event, as by the
  // scroll bars of the Qt port (wheel_like_qt in vue_gui.cpp)
  qt_wheel_axis wheel_qt_x, wheel_qt_y;
  // the wheel for the Clay scroll containers, in units of Clay, applied
  // once before the next layout (see push_wheel)
  double clay_wheel_x, clay_wheel_y;
  // the wheel which pages a Clay container (command or shift, as a
  // QScrollArea, see wheel_event_qt), in notches: the page of the
  // container is known when it is applied (clay_wheel_flush)
  double clay_page_x, clay_page_y;
  bool   wheel_taken;  // a widget used the wheel of the last layout (an
                       // editor): the Clay containers do not get it
  // popups and balloons
  bool current_popup;      // is there an active popup?
  bool cancel_popup;       // should we cancel popups?
  // menus (see layout_pull_button): the item of an open menu under the
  // pointer, the menu it is in and since when; the open menus and their
  // buttons in the last pass; a press outside them closes them and goes no
  // further, nor do the moves and the release which follow it
  uint32_t hover_item, hover_menu;
  time_t hover_since;
  array<uint32_t> menu_zones;
  // the thumbs of the scroll bars in the last pass: a finger put down on
  // one drags it at once (touch_filter in vue_gui.cpp)
  array<uint32_t> bar_zones;
  bool swallow_mouse;
  uint32_t current_balloon;
  time_t balloon_time;
  // hot and active elements
  uint32_t hot_id;
  uint32_t active_id;
  int active_button;       // none, left, middle, right
  Clay_ElementId last_id;
  ScrollbarData scrollbar;

  vue_input_state ()
    : key_time (0), key_stamp (0), mouse_time (0), mouse_x (0), mouse_y (0),
      mouse_ticket (0), mouse_clicks (1),
      wheel_est_x (0), wheel_est_y (0), wheel_vx (0), wheel_vy (0),
      wheel_time (0), wheel_event_time (0), wheel_stamp (0), wheel_stamp_ms (false),
      wheel_capture_x (0), wheel_capture_y (0),
      wheel_precise (false), wheel_touch (false),
      wheel_ambiguous (false), wheel_pend_x (0), wheel_pend_y (0),
      wheel_pend_g (1.0),
      wheel_over_x (0), wheel_over_y (0), wheel_smooth_time (0),
      clay_wheel_x (0), clay_wheel_y (0), clay_page_x (0), clay_page_y (0),
      wheel_taken (false),
      current_popup (false), cancel_popup (false),
      hover_item (0), hover_menu (0), hover_since (0), swallow_mouse (false),
      current_balloon (0), balloon_time (0),
      hot_id (0), active_id (0), active_button (0), last_id {},
      scrollbar { 0, 0, true } {}
};

class vue_window_rep {
public:
  static int serial;
  int id;
  string name;
  
  string the_name;         // the name TeXmacs gave the window
  string mod_name;         // the title it shows (the name and the marker)
  bool   modified;         // has the document unsaved changes?
  string the_file;         // the file of the document (SLOT_FILE), or ""
  string orig_name;

  vue_widget content;
  vue_widget kbd_focus;
  vue_widget default_focus; // given the focus before the next interpose, see
                            // apply_default_focus in vue_gui.cpp
  // shown without the keyboard focus (gui_set_next_window_without_focus):
  // its focus widget is told it has the focus only once the window gets it
  bool passive= false;
  hashset<string> refresh_kinds; // refresh cycle
  hashset<string> next_refresh_kinds; // refresh cycle

  //picture backing_store;
  //renderer ren;
  Clay_Context *clay_ctx;
  Clay_Arena clay_arena;
  Clay_RenderCommandArray render_commands;
  
  bool clay_debug;
  bool popup; // undecorated popup/tooltip window
  // a tooltip (the balloons of TeXmacs, tooltip.scm): a popup which does not
  // grab the pointer, which goes to the window under it, nor goes away when
  // the pointer leaves it; TeXmacs closes it (#399). Outside the browser, a
  // tooltip window of SDL, child of the window with the keyboard, which
  // never takes the keyboard (see making_tooltip in vue_gui.cpp)
  bool tooltip= false;
  vue_input_state input; // pending events and interaction state
  float layout_w, layout_h; // size of the layout area (pixels)
  // Pixels of the layout per point of the display this window is on
  // (from SDL_GetWindowPixelDensity, refreshed when the window moves to
  // another display). The layout works in pixels while the pointer comes
  // in points, and the renderers draw at retina_factor pixels per point:
  // the factor of the window is made current by with_window.
  // The pixels of the layout are those of the device, unless the interface
  // scaling asks for a factor which is not an integer: the window is then
  // laid out and drawn at the nearest integer one and presented scaled, by
  // 'present' device pixels per pixel of the layout (see update_density).
  float density;
  int   retina;  // the factor the window is drawn at, at least 1
  float present; // device pixels per pixel of the layout (usually 1)
  int   laid_out_retina; // the factor of its last layout (0: none yet)
  virtual void update_density () {} // the platform window knows it
  // windows are shown only once their size matches their contents, to avoid
  // flickering while a new window is sized (see set_visibility/process_layout)
  bool visible_requested; // set_visibility (true) has been called
  bool shown;             // the platform window is currently shown
  bool ready_to_show;     // the contents fit the window (set by post_layout)
  int  layout_passes;     // passes since creation (bounds the waiting)
  time_t last_layout_time; // for the frame time of the Clay transitions
  bool transitions_active; // Clay reported running transitions (keep drawing)
  
  vue_window_rep (vue_widget w, string _name, bool _popup= false)
  : id (serial++), name (_name), modified (false), orig_name (_name), content (w),
    clay_debug (false), popup (_popup), layout_w (0), layout_h (0),
    density (1.0f), retina (1), present (1.0f), laid_out_retina (0),
    visible_requested (false), shown (false), ready_to_show (false),
    layout_passes (0), last_layout_time (0), transitions_active (false)
  { render_commands.length= 0; }
  virtual ~vue_window_rep () {};
  
  virtual void *platform_window () = 0;
  
  virtual void   destroy_event () = 0;
  virtual void   set_name (string name) = 0;
  virtual string get_name () = 0;
  virtual void   set_modified (bool flag) = 0;
  // the file of the document, for the title bar of macOS (proxy icon)
  virtual void   set_file (string file) { the_file= file; }
  // the document was saved: its file may exist now (Save as), see
  // vue_sdl_base_window_rep::file_pending
  virtual void   saved () {}
  virtual void   set_visibility (bool flag) = 0;
  virtual void   set_full_screen (bool flag) = 0;
  // above the other windows of TeXmacs (a tool window)
  virtual void   set_on_top (bool flag) { (void) flag; }
  virtual void   set_size (SI w, SI h) = 0;
  virtual void   set_size_limits (SI min_w, SI min_h, SI max_w, SI max_h) = 0;
  virtual void   get_size (SI& w, SI& h) = 0;
  virtual void   get_size_limits (SI& min_w, SI& min_h, SI& max_w, SI& max_h) = 0;
  virtual void   set_position (SI x, SI y) = 0;
  virtual void   get_position (SI& x, SI& y) = 0;
  
  virtual void layout_size (int& w, int& h) = 0; // of the layout, in its pixels
  virtual void process_layout () = 0;
  virtual void process_redraw () = 0;
  // the system asks for a new frame of the window (SDL_EVENT_WINDOW_EXPOSED),
  // even if it would draw what the last one drew (see vue_sdl_gpu_window_rep)
  virtual void exposed () {}
  virtual void draw_picture (void *data, picture pic) = 0;
  virtual void get_viewport_size (void *data, int& w, int& h) = 0;
};

typedef vue_window_rep* vue_window;

extern hashmap<int, pointer> id_to_window;
void draw_picture (void *data, picture pic);
void get_viewport_size (void *data, int& w, int& h);
// document: the window of an editor (vue_texmacs_widget_rep), which is a
// tab in single-window mode (see vue_gui.cpp), brought to the front when it
// is shown again (switch_to_window, to switch to its buffer); tooltip: a
// balloon, a popup which leaves the pointer and the keyboard to the window
// under it (see the field tooltip of vue_window_rep)
vue_window plain_window (vue_widget wwid, string name, bool popup= false,
                         bool document= false, bool tooltip= false);

typedef void (*render_fn) (renderer ren, void *data, rectangle rect);

// data passed to vue_widget_rep::render when drawing with a TeXmacs renderer
struct vue_render_ren_data {
  renderer ren;
  rectangle r;
};

struct styled_string_rep : public concrete_struct {
  string s;
  color c;
  font fn;
  string* ctx; // where it is, while a script runs (vue_test_context)
  styled_string_rep (string _s, font _fn, color _c)
  : s (_s), c (_c), fn (_fn), ctx (NULL) {};
  ~styled_string_rep () { if (ctx != NULL) tm_delete (ctx); }
};

// The scripted tests (gui_test.hpp): while a script runs, the layout notes
// where each text and icon is, the bar and the menus it hangs from, as a
// path "menubar > Format > Font", by which a script can name it
// (gui_test_texts, gt-activate)
extern bool   vue_testing;           // a script runs
extern string vue_test_context;      // the path of what is being laid out
extern string vue_test_label;        // the first text or icon laid out since
                                     // it was emptied (the label of a button)
void   vue_test_note_label (string s);
bool   vue_is_editor_window (vue_widget content); // window main
// the close button of a window: its quit command (see
// vue_plain_window_widget_rep::close_request)
void   vue_window_close_request (vue_widget content);
// a window deleted while it is laid out (from an event of its own
// widgets) is hidden now and deleted after its layout
bool   vue_window_in_layout (vue_window_rep* w);
void   vue_delete_window_later (vue_window_rep* w);
string vue_test_icon (void* ref);    // "<path>\ticon:<name>" of a picture
void   vue_test_forget_icons ();
struct with_test_context {
  string* saved; // the path outside, only while a script runs
  with_test_context (const char* name);
  with_test_context (const string& name);
  ~with_test_context ();
  void enter (const string& name);
};

class styled_string {
public:
  ABSTRACT_NULL(styled_string);

  inline bool operator == (styled_string w) { return rep == w.rep; }
  inline bool operator != (styled_string w) { return rep != w.rep; }
};
ABSTRACT_NULL_CODE(styled_string);


extern void* vue_render_widget;
extern void* vue_render_text;

void layout_text (string s, int style, color c);
void layout_keys (string s, int style, color c); // a keyboard shortcut

// the SDL window which shows win (its host for a virtual window), and where
// the top left corner of win is in it (points)
void* vue_shown_in (vue_window win, float& dx, float& dy);

extern vue_window current_window;
class with_window {
public:
  vue_window saved_win;
  // the renderers of TeXmacs read one global factor: while a window is
  // current, it is the factor of that window (so several displays of
  // different densities each draw at their own resolution)
  int saved_retina;
  with_window (vue_window _win)
  : saved_win (current_window), saved_retina (retina_factor) {
    if (_win) {
      Clay_SetCurrentContext (_win->clay_ctx);
      if (_win->retina != retina_factor) set_retina_factor (_win->retina);
    }
    current_window= _win; }
  // the context is restored unconditionally: leaving it on a window whose
  // arena is freed later left Clay pointing into freed memory
  ~with_window () {
    Clay_SetCurrentContext (saved_win ? saved_win->clay_ctx : NULL);
    if (retina_factor != saved_retina) set_retina_factor (saved_retina);
    current_window= saved_win; }
};

#endif


