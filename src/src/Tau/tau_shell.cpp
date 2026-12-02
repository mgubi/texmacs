
/******************************************************************************
* MODULE     : tau_shell.cpp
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
* switch TAU_SHELL), of which this program uses the kernel, the fonts, the
* renderer and the widgets, and neither the editor nor its Scheme: the
* interpreter is there for the values which the widgets pass to their
* commands, with a few definitions for what Vue asks of it.
*
* - A view of the core is a canvas of Vue (tau_view_rep) which draws the
*   pixels the core sends and sends it the keys and the pointer.
* - A menu or a bar is made from its description (JSON, as the page gets
*   it) with the widgets of TeXmacs (widget.hpp), which Vue implements: an
*   entry is a button whose command sends the number of its action, a
*   submenu a button whose contents are asked for when it opens.
******************************************************************************/

#ifdef TAU_SHELL

#include "hashset.hpp"
#include "hashmap.hpp"
#include "tree.hpp"
#include "Vue/vue_widget.hpp"
#include "Vue/vue_gui.hpp"
#include "boot.hpp"
#include "MuPDF/mupdf_picture.hpp"
#include "widget.hpp"
#include "message.hpp"
#include "gui.hpp"
#include "scheme.hpp"
#include "promise.hpp"
#include "command.hpp"
#include "converter.hpp"
#include "sys_utils.hpp"
#include "renderer.hpp"
#include "url.hpp"
#include "file.hpp"
#include "analyze.hpp"
#include "font.hpp"
#include "iterator.hpp"
#include "Vue/vue_gpu.hpp"
#include "pencil.hpp"
#include <SDL3/SDL.h>
#include <mupdf/fitz.h>
#include <unistd.h>
#include <signal.h>
#include <fcntl.h>
#include <sys/wait.h>
#include <sys/stat.h>
#include <atomic>
#include <map>
#include <algorithm>
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif
#include <string.h>
#include <string>
#include <vector>
#include <deque>
#include <mutex>
#include <condition_variable>
#include <thread>
#include <chrono>

/******************************************************************************
* What the rest of TeXmacs asks of the GUI of Tau and of its windows, which
* are not here
******************************************************************************/

class editor_rep;
void tau_chrome (int which, object menu) { (void) which; (void) menu; }
void tau_footer (string side, string text) { (void) side; (void) text; }
void tau_refresh (string kind) { (void) kind; }
void tau_fullscreen (bool on) { (void) on; }
void tau_view_shown (editor_rep* ed, int place, bool shown) {
  (void) ed; (void) place; (void) shown; }
bool tau_get_visible (string part) { (void) part; return true; }
void tau_set_visible (string part, bool flag) { (void) part; (void) flag; }
void tau_place_deleted (int place) { (void) place; }
widget make_menu_widget (object wid) { (void) wid; return empty_widget (); }
bool menu_caching= true;
void notify_window_move (string name, SI x, SI y) {
  (void) name; (void) x; (void) y; }
void notify_window_resize (string name, SI w, SI h) {
  (void) name; (void) w; (void) h; }
void notify_window_destroy (string name) { (void) name; }

/******************************************************************************
* The core: a process, what it is told and what it says
******************************************************************************/

struct core_frame {
  char tag[5];
  std::vector<unsigned char> body;
};

static int                     core_in= -1;     // what the core is told
static pid_t                   core_pid= 0;
static std::mutex              frames_lock;
static std::condition_variable frames_came;
static std::deque<core_frame>  frames;
static Uint32                  frame_event= 0;  // wakes the loop of Vue
static bool                    core_gone= false;
// (what waits to be handled, in bytes: past a limit the reader waits for
// the loop of Vue, and the core for the reader, rather than this program
// growing without end)
static size_t                  queued_bytes= 0;
static std::condition_variable frames_drained;
#define TAU_QUEUE_MAX ((size_t) 256 << 20)
static std::string             core_wrong;      // why the core is not heard
static char**                  shell_argv= NULL; // (to start again)

// the version of the messages which this program speaks (tau_native.cpp)
#define TAU_PROTOCOL 3

// The frames which may come, and how long one may be: anything else is a
// core which is wrong (another program, or a stream which lost its place),
// and nothing more of it is read
static bool
frame_known (const char* tag, uint32_t len) {
  static const char* tags[]= { "HELO", "VIEW", "JSON", "PANT", "PONG", "DLST" };
  bool known= false;
  for (const char* t : tags) known= known || !memcmp (tag, t, 4);
  return known && len <= ((uint32_t) 1 << 30);
}

// A whole picture of a view makes those which wait before it for the same
// view useless: they are dropped, and the frames do not pile up when the
// core draws faster than they are shown
// the numbers which begin a paint (tau_native.cpp): 16 integers
#define PANT_HEAD 64

static bool
whole_paint (const core_frame& f, int32_t& view) {
  if (strcmp (f.tag, "PANT") || f.body.size () < PANT_HEAD) return false;
  int32_t n[16];
  memcpy (n, f.body.data (), PANT_HEAD);
  view= n[0];
  return n[4] == 0 && n[5] == 0 && n[6] == n[2] && n[7] == n[3];
}

static bool
paint_of (const core_frame& f, int32_t view) {
  if (strcmp (f.tag, "PANT") || f.body.size () < PANT_HEAD) return false;
  int32_t v;
  memcpy (&v, f.body.data (), 4);
  return v == view;
}

static bool
read_all (int fd, void* data, size_t n) {
  char* p= (char*) data;
  while (n > 0) {
    ssize_t r= read (fd, p, n);
    if (r < 0 && errno == EINTR) continue;
    if (r <= 0) return false;
    p += r; n -= (size_t) r;
  }
  return true;
}

// One event wakes the loop of Vue for all the frames which came meanwhile
// (one for each frame filled the queue of SDL when the loop was slow)
static std::atomic<bool> frame_woken (false);

static void
wake_loop () {
  if (frame_woken.exchange (true)) return;
  SDL_Event e; SDL_zero (e); e.type= frame_event;
  SDL_PushEvent (&e);
}

static bool
core_is_gone () {
  std::lock_guard<std::mutex> g (frames_lock);
  return core_gone;
}

static void
core_reader (int fd) {
  while (true) {
    char head[8];
    if (!read_all (fd, head, 8)) break;
    uint32_t len;
    memcpy (&len, head + 4, 4);
    if (!frame_known (head, len)) {
      {
        std::lock_guard<std::mutex> g (frames_lock);
        core_wrong= "it said something which is not a frame of Tau";
      }
      // (what it says next is read and dropped: a core which waited to
      // write could not save its documents as it is asked to end)
      char sink[65536];
      while (true) {
        ssize_t r= read (fd, sink, sizeof (sink));
        if (r < 0 && errno == EINTR) continue;
        if (r <= 0) break;
      }
      break;
    }
    core_frame f;
    memcpy (f.tag, head, 4); f.tag[4]= 0;
    f.body.resize (len);
    if (len > 0 && !read_all (fd, f.body.data (), len)) break;
    {
      std::lock_guard<std::mutex> g (frames_lock);
      int32_t view;
      if (whole_paint (f, view))
        for (auto it= frames.begin (); it != frames.end (); )
          if (paint_of (*it, view)) {
            queued_bytes -= std::min (queued_bytes, it->body.size ());
            it= frames.erase (it);
          }
          else ++it;
      queued_bytes += f.body.size ();
      frames.push_back (std::move (f));
    }
    frames_came.notify_all ();
    wake_loop ();
    {
      std::unique_lock<std::mutex> g (frames_lock);
      frames_drained.wait (g, [] { return queued_bytes <= TAU_QUEUE_MAX; });
    }
  }
  {
    std::lock_guard<std::mutex> g (frames_lock);
    core_gone= true;
  }
  frames_came.notify_all ();
  wake_loop ();
}

// What the core is told goes through a thread of its own: the loop of
// Vue never waits for a core which is busy and does not read (a long paste
// filled the pipe and froze the window), and a line is always written
// whole (one which was cut short was glued to the next one)
static std::mutex              said_lock;
static std::condition_variable said_came;
static std::deque<std::string> said;
static Uint64                  said_at= 0;      // when the last thing was told

static void
core_writer (int fd) {
  while (true) {
    std::string line;
    {
      std::unique_lock<std::mutex> g (said_lock);
      said_came.wait (g, [] { return !said.empty (); });
      line= std::move (said.front ());
      said.pop_front ();
    }
    const char* p= line.data (); size_t n= line.size ();
    while (n > 0) {
      ssize_t r= write (fd, p, n);
      if (r < 0 && (errno == EINTR || errno == EAGAIN)) continue;
      if (r <= 0) return; // (the core is gone: the reader sees it too)
      p += r; n -= (size_t) r;
    }
  }
}

// a line for the core (see tau_native.cpp)
static void
core_say (std::string line) {
  if (core_in < 0) return;
  // (a line is one message: what would cut it is not sent)
  for (char& c : line) if (c == '\n' || c == '\r') c= ' ';
  static bool debug= (getenv ("TAU_SHELL_DEBUG") != NULL);
  static bool moves= debug && !strcmp (getenv ("TAU_SHELL_DEBUG"), "2");
  if (debug && line != "ping busy" && (moves || line.find (" move ") == std::string::npos))
    fprintf (stderr, "tau_shell] > %s\n", line.c_str ());
  if (line != "ping busy") said_at= SDL_GetTicks ();
  line.push_back ('\n');
  {
    std::lock_guard<std::mutex> g (said_lock);
    said.push_back (std::move (line));
  }
  said_came.notify_one ();
}

static std::string
std_of (string s) {
  c_string c (s);
  return std::string ((char*) c);
}

static std::string
escaped (std::string s) {
  std::string r;
  for (char c : s)
    if (c == '\n') r += "\\n";
    else if (c == '\r') r += "\\r";
    else if (c == '\\') r += "\\\\";
    else r.push_back (c);
  return r;
}

// The end of this program: at once, without the destructors of what is
// static, which the thread of the reader may be using (the frames, their
// lock) and which refer to each other (the widgets, the tables)
static void
shell_exit (int code) {
  fflush (stdout); fflush (stderr);
  _exit (code);
}

static bool
core_start (url exe, int argc, char** argv) {
  int in_pipe[2], out_pipe[2];
  if (pipe (in_pipe) != 0) return false;
  if (pipe (out_pipe) != 0) { close (in_pipe[0]); close (in_pipe[1]); return false; }
  signal (SIGPIPE, SIG_IGN);
  // (the ends which stay here are not for the programs which are started
  // later, the one which shows a PDF: with them it kept the core alive
  // after this program had gone)
  fcntl (in_pipe[1], F_SETFD, FD_CLOEXEC);
  fcntl (out_pipe[0], F_SETFD, FD_CLOEXEC);
  // The arguments and the environment of the core, made before fork: the
  // child of a program with threads (SDL's) may only do what is safe in a
  // signal handler until it runs the core (no allocation, no setenv)
  std::string prog= std_of (as_string (exe));
  std::vector<std::string> env;
  env.push_back ("TAU_FD=" + std::to_string (out_pipe[1]));
  env.push_back ("TAU_DESKTOP=1");
  // the machine, for the shortcuts of the core (default_look_and_feel in
  // basic.cpp); elsewhere the core looks at the desktop itself
#if defined(__APPLE__)
  if (getenv ("TEXMACS_WEB_PLATFORM") == NULL) env.push_back ("TEXMACS_WEB_PLATFORM=macos");
#elif defined(_WIN32)
  if (getenv ("TEXMACS_WEB_PLATFORM") == NULL) env.push_back ("TEXMACS_WEB_PLATFORM=windows");
#endif
  extern char** environ;
  for (char** e= environ; *e != NULL; e++)
    if (strncmp (*e, "TAU_FD=", 7) && strncmp (*e, "TAU_DESKTOP=", 12))
      env.push_back (*e);
  std::vector<char*> envp, args;
  for (std::string& e : env) envp.push_back ((char*) e.c_str ());
  envp.push_back (NULL);
  args.push_back ((char*) prog.c_str ());
  for (int i= 1; i < argc; i++) args.push_back (argv[i]);
  args.push_back (NULL);
  core_pid= fork ();
  if (core_pid < 0) {
    close (in_pipe[0]); close (in_pipe[1]);
    close (out_pipe[0]); close (out_pipe[1]);
    return false;
  }
  if (core_pid == 0) {
    // (a group of its own: Control-C in the terminal is for this program,
    // which asks the core to quit; the core is not killed with it)
    setpgid (0, 0);
    dup2 (in_pipe[0], 0);
    if (in_pipe[0] != 0) close (in_pipe[0]);
    close (in_pipe[1]); close (out_pipe[0]);
    execve (prog.c_str (), args.data (), envp.data ());
    _exit (127);
  }
  close (in_pipe[0]); close (out_pipe[1]);
  core_in= in_pipe[1];
  frame_event= SDL_RegisterEvents (1);
  std::thread (core_reader, out_pipe[0]).detach ();
  std::thread (core_writer, core_in).detach ();
  return true;
}

/******************************************************************************
* The descriptions of the core: JSON
******************************************************************************/

struct json {
  enum kind_t { NUL, BOOL, NUM, STR, ARR, OBJ } kind= NUL;
  bool        b= false;
  double      n= 0;
  std::string s;
  std::vector<json> a;
  std::vector<std::pair<std::string,json> > o;

  const json& operator [] (const char* key) const {
    static json none;
    for (auto& p : o) if (p.first == key) return p.second;
    return none;
  }
  bool has (const char* key) const {
    for (auto& p : o) if (p.first == key) return true;
    return false;
  }
  // The text of a string, in the encoding of TeXmacs. What is not ASCII
  // is written by its number, <#2318>: utf8_to_cork gives the names of
  // the universal encoding where it has one ("<place of interest sign>"
  // for the command key of a Mac), which the fonts of the interface show
  // letter by letter
  string text () const {
    if (kind != STR) return string ("");
    string r;
    const unsigned char* p= (const unsigned char*) s.c_str ();
    while (*p) {
      unsigned c= *p;
      int extra= c < 0x80? 0: c < 0xE0? 1: c < 0xF0? 2: 3;
      if (extra == 0) {
        if (c == '<') r << "<less>";
        else if (c == '>') r << "<gtr>";
        else r << (char) c;
        p++;
        continue;
      }
      c &= (0x3F >> extra);
      p++;
      for (int i= 0; i < extra && (*p & 0xC0) == 0x80; i++, p++)
        c= (c << 6) | (*p & 0x3F);
      r << "<#" << upcase_all (as_hexadecimal ((int) c)) << ">";
    }
    return r;
  }
  std::string str () const { return kind == STR? s: std::string (); }
  // (a number which is not one, or is too large, is 0 or the largest)
  int num () const {
    if (kind != NUM || n != n) return 0;
    return n > 1e9? 1000000000: n < -1e9? -1000000000: (int) n; }
  // a size in pixels, for the widgets
  int size () const { int v= num (); return v < 0? 0: v > 16384? 16384: v; }
  bool truth () const { return kind == BOOL? b: (kind != NUL); }
};

static void
json_space (const char*& p, const char* end) {
  while (p < end && (*p == ' ' || *p == '\n' || *p == '\t' || *p == '\r')) p++;
}

static void
json_utf8 (std::string& r, unsigned c) {
  if (c < 0x80) r.push_back ((char) c);
  else if (c < 0x800) {
    r.push_back ((char) (0xC0 | (c >> 6)));
    r.push_back ((char) (0x80 | (c & 0x3F))); }
  else {
    r.push_back ((char) (0xE0 | (c >> 12)));
    r.push_back ((char) (0x80 | ((c >> 6) & 0x3F)));
    r.push_back ((char) (0x80 | (c & 0x3F))); }
}

static std::string
json_string (const char*& p, const char* end) {
  std::string r;
  p++; // the quote
  while (p < end && *p != '"') {
    if (*p == '\\' && p + 1 < end) {
      p++;
      switch (*p) {
      case 'n': r.push_back ('\n'); break;
      case 't': r.push_back ('\t'); break;
      case 'r': r.push_back ('\r'); break;
      case 'b': r.push_back ('\b'); break;
      case 'f': r.push_back ('\f'); break;
      case 'u':
        if (p + 4 < end) {
          json_utf8 (r, (unsigned) strtoul (std::string (p + 1, 4).c_str (), NULL, 16));
          p += 4;
        }
        break;
      default: r.push_back (*p);
      }
      p++;
    }
    else r.push_back (*p++);
  }
  if (p < end) p++;
  return r;
}

// (what is parsed ends with a zero, see json_parse: a description which
// stops short is read to that zero and no further; and it is not nested
// without end)
static int json_depth= 0;
struct json_deeper {
  json_deeper () { json_depth++; }
  ~json_deeper () { json_depth--; }
};

static json
json_value (const char*& p, const char* end) {
  json v;
  json_deeper deeper;
  if (json_depth > 256) { p= end; return v; }
  json_space (p, end);
  if (p >= end) return v;
  if (*p == '{') {
    v.kind= json::OBJ; p++;
    json_space (p, end);
    while (p < end && *p != '}') {
      json_space (p, end);
      if (*p != '"') break;
      std::string key= json_string (p, end);
      json_space (p, end);
      if (p < end && *p == ':') p++;
      v.o.push_back (std::make_pair (key, json_value (p, end)));
      json_space (p, end);
      if (p < end && *p == ',') p++;
      json_space (p, end);
    }
    if (p < end) p++;
  }
  else if (*p == '[') {
    v.kind= json::ARR; p++;
    json_space (p, end);
    while (p < end && *p != ']') {
      v.a.push_back (json_value (p, end));
      json_space (p, end);
      if (p < end && *p == ',') p++;
      json_space (p, end);
    }
    if (p < end) p++;
  }
  else if (*p == '"') { v.kind= json::STR; v.s= json_string (p, end); }
  else if (!strncmp (p, "true", 4)) { v.kind= json::BOOL; v.b= true; p += 4; }
  else if (!strncmp (p, "false", 5)) { v.kind= json::BOOL; v.b= false; p += 5; }
  else if (!strncmp (p, "null", 4)) p += 4;
  else {
    char* q= NULL;
    v.kind= json::NUM; v.n= strtod (p, &q);
    if (q == p) { v.kind= json::NUL; p++; } else p= q;
  }
  return v;
}

static json
json_parse (const char* data, size_t n) {
  // (a copy which ends with a zero: the frame it comes from does not)
  std::string copy (data == NULL? "": data, data == NULL? 0: n);
  const char* p= copy.c_str ();
  return json_value (p, copy.c_str () + copy.size ());
}

/******************************************************************************
* A view of the core: a canvas which shows its pixels
******************************************************************************/

class tau_view_rep;
// The canvases of the views of the core, by their numbers. A view may have
// more than one for a while (a dialog shown again makes its canvas anew
// before the old one goes): the last one made is the one the core draws
// for (it has one size for a view), and when it goes the one before it
// takes the view again.
static std::map<int, std::vector<tau_view_rep*> > views;
static tau_view_rep* view_canvas (int view);
static void view_add (int view, tau_view_rep* v);
static void view_remove (int view, tau_view_rep* v);
static std::string clipboard_text ();
class tau_view_rep;
static void view_has_keyboard (tau_view_rep* v);
widget box_widget (scheme_tree p, string s, color col, bool trans, bool ink); // tm_button.cpp
static bool close_context_menu ();
static void pointer_pressed ();
static void focus_current_pane ();

class tau_view_rep: public vue_simple_widget_rep {
public:
  int     view;        // the number of the view in the core, or 0
  int     place;       // the number of its last place
  int     pw, ph;      // the size of the place, in pixels
  picture frame;       // the pixels which the core sent for this place
  fz_pixmap* pix;      // (the pixels themselves: see paint)
  // the view drawn here on the GPU from the commands of the core (see
  // commands); the glyphs and the pictures which they name are those of
  // all the views (the core names them once, whichever view draws them)
  picture gframe;
  static std::map<int, std::pair<int,int> > glyph_size;
  static std::map<int, std::string> glyph_cov;
  static std::map<int, picture> pictures;
  int     fw, fh;
  int     doc_w;       // the width of the document, in pixels
  bool    centred;     // the frame has the same margin at both sides
  color   side_color, below_color; // what the frame has at its edges
  bool    embedded;    // in a dialog, with a size of its own
  bool    input;       // it takes the keyboard
  SI      hint_w, hint_h;
  // Where the view is in its document. The core scrolls it and says where
  // it is with each paint (ax, ay: the top left corner of the frame, in
  // the coordinates of this canvas, whose extents are those of the
  // document); the canvas of Vue then shows its scroll bars. When they are
  // dragged, Vue moves the canvas and the core is asked to follow.
  SI      ax, ay;
  bool    asked;       // the core was asked to scroll, and has not yet
  bool    wanted;      // a place which a scroll bar asked for waits
  SI      want_x, want_y;
  // The wheel and the moves of the pointer come faster than the core
  // answers (a step of the wheel is a whole view to draw and to send): one
  // of each is with the core at a time, which says when it is done with it
  // (a ping after it comes back); what comes meanwhile is added up (the
  // wheel) or replaces what waited (the pointer). Without this the steps
  // waited in the pipe and were done long after the fingers had stopped.
  double  wheel_x, wheel_y;  // what the wheel asked and was not sent yet
  int     wheel_px, wheel_py;
  bool    wheel_sent;        // a step is with the core
  std::string move_held;     // the last move, which waits
  bool    move_sent;
  bool    place_sent, place_held; // a place is with the core; another waits

  tau_view_rep (int v= 0, bool emb= false, bool inp= true, SI hw= 0, SI hh= 0):
    view (0), place (0), pw (0), ph (0), pix (NULL), fw (0), fh (0), doc_w (0),
    centred (false), side_color (white), below_color (white),
    embedded (emb), input (inp), hint_w (hw), hint_h (hh),
    ax (0), ay (0), asked (false), wanted (false), want_x (0), want_y (0),
    wheel_x (0), wheel_y (0), wheel_px (0), wheel_py (0), wheel_sent (false),
    move_sent (false), place_sent (false), place_held (false) { set_view (v); }
  ~tau_view_rep () {
    if (view) view_remove (view, this);
    if (pix != NULL) fz_drop_pixmap (mupdf_context (), pix); }
  bool is_editor_widget () { return true; }
  bool is_embedded_widget () { return embedded; }
  void handle_get_size_hint (SI& w, SI& h) { w= hint_w; h= hint_h; }

  double density () { return win != NULL && win->density > 0? win->density: 1.0; }
  void say_place () {
    if (!view || pw <= 0 || ph <= 0) return;
    core_say ("place " + std::to_string (view) + " " + std::to_string (pw) + " " +
              std::to_string (ph) + " " + std::to_string (density ()) + " " +
              std::to_string (++place));
  }
  void set_view (int v) {
    if (v == view) return;
    if (view) view_remove (view, this);
    view= v;
    if (view) view_add (view, this);
    // (what was asked of the view before is answered to no one)
    wheel_sent= move_sent= asked= place_sent= place_held= false;
    move_held= "";
    say_place ();
  }

  // The size of the canvas changes at each step when the line between
  // two panes is dragged, and each size is a new place for which the core
  // draws all of the view: one at a time, as for the wheel. (Each place
  // which is told is then answered, and its frame is shown: told at every
  // step, none was ever the last one, and the view flickered between an
  // old frame and nothing.)
  void handle_notify_resize (SI w, SI h) {
    if (ren == NULL) return;
    int nw= (int) (w / ren->pixel), nh= (int) (h / ren->pixel);
    if (nw == pw && nh == ph) return;
    pw= nw; ph= nh;
    if (place_sent) { place_held= true; return; }
    send_place ();
  }
  void send_place () {
    if (!view) return;
    place_sent= true; place_held= false;
    say_place ();
    core_say ("ping place " + std::to_string (view));
  }
  void handle_keypress (string key, time_t t) {
    (void) t;
    if (!view || !input) return;
    // (Escape with the menu of the view open closes the menu)
    if (key == "escape" && close_context_menu ()) return;
    // (the key which pastes, as in the page: Command-V on a Mac, Control-V
    // elsewhere, and Shift-Insert)
#ifdef __APPLE__
    bool paste= (key == "M-v" || key == "S-insert");
#else
    bool paste= (key == "C-v" || key == "S-insert");
#endif
    if (paste) {
      // what the system has to paste, if it has a text: the core has its
      // own clipboard only
      std::string text= clipboard_text ();
      if (text != "") {
        core_say ("paste " + std::to_string (view) + " " + escaped (text));
        return;
      }
    }
    core_say ("key " + std::to_string (view) + " " + escaped (std_of (cork_to_utf8 (key))));
  }
  void handle_keyboard_focus (bool has_focus, time_t t) {
    (void) t;
    if (view) core_say ("focus " + std::to_string (view) + (has_focus? " 1": " 0"));
    if (has_focus && !embedded) view_has_keyboard (this);
  }
  void handle_mouse (string kind, SI x, SI y, int mods, time_t t,
                     array<double> data) {
    (void) t;
    if (!view || ren == NULL) return;
    int px= (int) ((x - backing_pos.x1) / ren->pixel);
    int py= (int) ((backing_pos.x2 - y) / ren->pixel);
    if (kind == "drop") {
      // What was dropped on the view (the items which Vue made of it,
      // under a ticket): the images are inserted where they fell, the
      // other files are opened, a text is pasted
      extern hashmap<int,tree> payloads;
      tree doc= payloads [mods];
      payloads->reset (mods);
      std::string images, text;
      for (int i= 0; i < N(doc); i++)
        if (is_func (doc[i], IMAGE) && is_atomic (doc[i][0]))
          images += (images == ""? "": "\n") + std_of (cork_to_utf8 (doc[i][0]->label));
        else if (is_atomic (doc[i])) {
          // (the path of the system, in UTF-8 as the core takes it)
          url u= url_system (cork_to_utf8 (doc[i]->label));
          if (is_rooted (u) && exists (u))
            core_say ("chosen 0 " + escaped (std_of (cork_to_utf8 (doc[i]->label))));
          else text += std_of (cork_to_utf8 (doc[i]->label));
        }
      if (images != "")
        core_say ("drop " + std::to_string (view) + " " + std::to_string (px) + " " +
                  std::to_string (py) + " " + escaped (images));
      if (text != "") core_say ("paste " + std::to_string (view) + " " + escaped (text));
      return;
    }
    if (kind == "wheel") {
      // (the displacement in points, y up: for the core pixels, y down)
      if (N(data) != 2) return;
      double d= density ();
      wheel_x -= data[0] * d; wheel_y -= data[1] * d;
      wheel_px= px; wheel_py= py;
      if (!wheel_sent) send_wheel ();
      return;
    }
    std::string line= "mouse " + std::to_string (view) + " " + std_of (kind) + " " +
      std::to_string (px) + " " + std::to_string (py) + " " + std::to_string (mods) + " 0";
    if (kind == "move") {
      if (move_sent) { move_held= line; return; }
      move_sent= true;
      core_say (line);
      core_say ("ping move " + std::to_string (view));
      return;
    }
    // (a press or a release: after the move which waits, not before it)
    if (move_held != "") { core_say (move_held); move_held= ""; }
    if (kind == "press-right" || kind == "press-left") pointer_pressed ();
    core_say (line);
  }
  void send_wheel () {
    int dx= (int) wheel_x, dy= (int) wheel_y;
    if (dx == 0 && dy == 0) return;
    wheel_x -= dx; wheel_y -= dy;
    wheel_sent= true;
    core_say ("scroll " + std::to_string (view) + " " + std::to_string (dx) + " " +
              std::to_string (dy) + " " + std::to_string (wheel_px) + " " +
              std::to_string (wheel_py));
    core_say ("ping wheel " + std::to_string (view));
  }
  // the core is done with a step of the wheel, or with a move
  void done (std::string what) {
    if (what == "wheel") { wheel_sent= false; send_wheel (); }
    else if (what == "bar") { asked= false; send_bar (); }
    else if (what == "place") { place_sent= false; if (place_held) send_place (); }
    else if (what == "move") {
      move_sent= false;
      if (move_held != "") {
        move_sent= true;
        core_say (move_held);
        move_held= "";
        core_say ("ping move " + std::to_string (view));
      }
    }
  }
  void handle_repaint (renderer win, SI x1, SI y1, SI x2, SI y2) {
    if (getenv ("TAU_SHELL_DEBUG") != NULL && !strcmp (getenv ("TAU_SHELL_DEBUG"), "2"))
      fprintf (stderr, "tau_shell] repaint view %d\n", view);
    if (is_nil (frame)) {
      win->set_background (white);
      win->clear (x1, y1, x2, y2);
      return;
    }
    // While the canvas has not the size of the frame (the line between two
    // panes is dragged, and the frame of the new size is on its way), what
    // the frame does not cover is filled with what it has at its edges
    // (the grey around a page, or the white of a page which is cut), and
    // a page which is in the middle of its view stays in the middle: the
    // core will draw it there. Filled with one color and drawn from the
    // left, the edges flashed and the page jumped at each step.
    SI px= win->pixel;
    SI shift= (centred && pw > 0 && pw != fw)? ((SI) (pw - fw) / 2) * px: 0;
    SI bottom= ay - fh * px;
    win->set_background (side_color);
    win->clear (x1, y1, x2, y2);
    if (y1 < bottom) {
      win->set_background (below_color);
      win->clear (x1, y1, x2, min (y2, bottom));
    }
    win->draw_picture (frame, ax + shift, bottom);
  }
  // A scroll bar of Vue is dragged: Vue asks the canvas to go elsewhere.
  // The canvas stays where the frame is (it has no other pixels to show:
  // moved at once, it showed white where the document had not come yet),
  // and the core is asked to scroll there; the canvas follows with the
  // paint which answers. One request at a time, as for the wheel.
  void do_layout () {
    vue_simple_widget_rep::do_layout ();
    if (embedded || !view || ren == NULL) return;
    if (scroll_pending && !absolute_scroll &&
        (scroll_pos.x1 != ax || scroll_pos.x2 != ay)) {
      want_x= scroll_pos.x1; want_y= scroll_pos.x2;
      wanted= true;
      scroll_pos= coord2 (ax, ay);
      send_bar ();
    }
  }
  void send_bar () {
    if (asked || !wanted) return;
    wanted= false;
    // (where the bar was dragged to, in pixels of the document: not a
    // displacement from the last paint, which a step of the wheel on its
    // way made wrong; and never a wheel for the editor, as "scroll" is
    // when the graphics take the wheel)
    int x= (int) (want_x / ren->pixel), y= (int) (-want_y / ren->pixel);
    if (want_x == ax && want_y == ay) return;
    asked= true;
    core_say ("bar " + std::to_string (view) + " " + std::to_string (x) + " " +
              std::to_string (y));
    core_say ("ping bar " + std::to_string (view));
  }

  // a paint of the core: the rectangle which changed
  // (bytes: how many pixels came with the numbers. The numbers are checked
  // against them and against the picture which could be made: a picture
  // which could not is one pixel, whatever was asked)
  void paint (const int32_t* n, const unsigned char* px, size_t bytes) {
    if (n[0] != view || n[1] != place) return; // for another place
    int w= n[2], h= n[3], x= n[4], y= n[5], dw= n[6], dh= n[7];
    if (w < 1 || h < 1 || w > 16384 || h > 16384 || dw < 1 || dh < 1 ||
        dw > w || dh > h || bytes < (size_t) 4 * dw * dh) return;
    fz_context* ctx= mupdf_context ();
    if (pix == NULL || w != fw || h != fh) {
      if (pix != NULL) fz_drop_pixmap (ctx, pix);
      pix= mupdf_new_pixmap (w, h);
      fz_clear_pixmap_with_value (ctx, pix, 0xff);
      fw= fz_pixmap_width (ctx, pix); fh= fz_pixmap_height (ctx, pix);
    }
    // (in 64 bits: x + dw could wrap in an int and pass)
    if (pix == NULL || x < 0 || y < 0 ||
        (int64_t) x + dw > fw || (int64_t) y + dh > fh) return;
    unsigned char* dst= fz_pixmap_samples (ctx, pix);
    ptrdiff_t stride= fz_pixmap_stride (ctx, pix);
    // a scroll: the pixels which were there are moved first, and the
    // paint has only what came into the view (tau_widget.cpp)
    int sx= n[14], sy= n[15];
    if ((sx != 0 || sy != 0) && 2 * abs (sx) < fw && 2 * abs (sy) < fh) {
      int mw= fw - abs (sx), from= std::max (0, -sx), to= std::max (0, sx);
      if (sy > 0)
        for (int row= fh - 1; row >= sy; row--)
          memmove (dst + (ptrdiff_t) row * stride + 4 * to,
                   dst + (ptrdiff_t) (row - sy) * stride + 4 * from, (size_t) 4 * mw);
      else
        for (int row= 0; row < fh + sy; row++)
          memmove (dst + (ptrdiff_t) row * stride + 4 * to,
                   dst + (ptrdiff_t) (row - sy) * stride + 4 * from, (size_t) 4 * mw);
    }
    for (int row= 0; row < dh; row++)
      memcpy (dst + (ptrdiff_t) (y + row) * stride + (ptrdiff_t) 4 * x,
              px + (size_t) 4 * row * dw, (size_t) 4 * dw);
    // A new picture on the same pixels at each paint: the renderers know a
    // picture by its number (the GPU one keeps a texture of it, and Vue
    // does not present a frame which draws what the last one drew), so a
    // picture whose pixels changed under it went on being shown as it
    // was: a selection which was dragged showed when the button came up
    frame= mupdf_picture (pix, 0, 0);
    ((mupdf_picture_rep*) frame->get_handle ())->opaque= true;
    if (dw == fw && dh == fh && fw > 8 && fh > 8) {
      // (a whole frame: what it has at its edges, for handle_repaint; the
      // margins in the row of the middle are as wide at both sides when
      // the page is in the middle of the view)
      const unsigned char* row= dst + (ptrdiff_t) (fh / 2) * stride;
      const unsigned char* last= row + 4 * (fw - 1);
      int lead= 0, trail= 0;
      while (lead < fw && !memcmp (row + 4 * lead, row, 3)) lead++;
      while (trail < fw && !memcmp (last - 4 * trail, last, 3)) trail++;
      centred= !memcmp (row, last, 3) && lead < fw && lead > 2 &&
               lead - trail <= 2 && trail - lead <= 2;
      side_color= rgb_color (last[0], last[1], last[2]);
      const unsigned char* low= dst + (ptrdiff_t) (fh - 1) * stride + 4 * (fw / 2);
      below_color= rgb_color (low[0], low[1], low[2]);
    }
    placed (n, w, h);
  }

  // after a paint: where the view is in the document, and the cursor
  void placed (const int32_t* n, int w, int h) {
    if (!embedded && ren != NULL) {
      // the extents of the document and where the view is in it
      // (the numbers of the core within what SI holds: some 2^20 pixels)
      auto fit= [] (int32_t v) { return v < -(1 << 20)? -(1 << 20): v > (1 << 20)? (1 << 20): v; };
      SI px= ren->pixel;
      SI nx= (SI) fit (n[10]) * px, ny= -(SI) fit (n[11]) * px;
      extents= rectangle (0, -(SI) max (fit (n[9]), h) * px, (SI) max (fit (n[8]), w) * px, 0);
      doc_w= fit (n[8]);
      ax= nx; ay= ny;
      // where the cursor is, for the input methods of the system, which
      // put their candidates there (update_text_input_area)
      cursor_pos= coord2 (ax + (SI) fit (n[12]) * px, ay - (SI) fit (n[13]) * px);
      cursor_moved= true;
      if (backing_pos.x1 != ax || backing_pos.x2 != ay) {
        // the core scrolled: the canvas goes where the frame is
        scroll_pos= coord2 (ax, ay);
        absolute_scroll= false;
        scroll_pending= true;
      }
    }
    invalidate_all ();
    needs_update ();
  }

  // The commands which draw a rectangle of the view (DLST, after "gpu 1":
  // see tau_host_dlist in tau_native.cpp and mupdf_record in mupdf_renderer.cpp), drawn on
  // the GPU into a texture of the view (vue_gpu.cpp), instead of pixels:
  // nothing is drawn by the core, and little goes through the pipe
  void commands (const int32_t* n, const unsigned char* body, size_t bytes) {
    if (n[0] != view || n[1] != place) return; // for another place
    int w= n[2], h= n[3], x= n[4], y= n[5], dw= n[6], dh= n[7];
    int nops= n[16], ngl= n[17], nim= n[18];
    if (w < 1 || h < 1 || w > 16384 || h > 16384 || dw < 0 || dh < 0 ||
        nops < 0 || ngl < 0 || nim < 0 ||
        (size_t) 4 * nops + ngl + nim != bytes) return;
    if (is_nil (gframe) || w != fw || h != fh) {
      gframe= gpu_backing_picture (w, h);
      fw= w; fh= h;
    }
    if (is_nil (gframe)) return;
    int sx= n[14], sy= n[15];
    if (sx != 0 || sy != 0) gpu_translate_picture (gframe, sx, sy);
    const int32_t* o= (const int32_t*) body;
    // the commands, in the pixels of the view (y down)
    renderer r= gpu_picture_renderer (gframe, std_shrinkf);
    if (r == NULL) return;
    SI P= r->pixel;
    auto col= [] (int v) { unsigned u= (unsigned) v;
      return rgb_color ((int) (u >> 24), (int) ((u >> 16) & 255), (int) ((u >> 8) & 255), (int) (u & 255)); };
    // (the clip of the region, and within it the clip which the commands
    // say: where the core's renderer was clipped, absolutely)
    int rx1= x, ry1= y, rx2= x + dw, ry2= y + dh;
    auto clip= [&] (int x1, int y1, int x2, int y2) {
      x1= std::max (x1, rx1); y1= std::max (y1, ry1);
      x2= std::max (x1, std::min (x2, rx2)); y2= std::max (y1, std::min (y2, ry2));
      r->set_clipping (x1 * P, -y2 * P, x2 * P, -y1 * P); };
    clip (rx1, ry1, rx2, ry2);
    // (the glyphs first, all in the atlas before the frame is drawn: see
    // gpu_place_coverage)
    for (int i= 0, k; i < nops; i += k) {
      int op= o[i];
      k= op == 3 ? 4 + 2 * o[i+1] : op == 4 ? 3 + 2 * o[i+1] :
         op == 1 ? 6 : op == 2 || op == 6 || op == 7 || op == 8 ? 5 :
         op == 5 ? 10 : op == 9 ? 7 : op == 10 ? 1 : 0;
      if (k <= 0 || i + k > nops) break;
      if (op == 2) {
        auto gs= glyph_size.find (o[i+1]);
        if (gs != glyph_size.end () && gs->second.first > 0)
          gpu_place_coverage (o[i+1], gs->second.first, gs->second.second,
                              (const unsigned char*) glyph_cov[o[i+1]].data ());
      }
    }
    for (int i= 0; i < nops;) {
      int op= o[i];
      if (op == 1 && i + 6 <= nops) {
        r->set_pencil (pencil (col (o[i+5])));
        r->fill (o[i+1] * P, -o[i+4] * P, o[i+3] * P, -o[i+2] * P);
        i += 6;
      }
      else if (op == 2 && i + 5 <= nops) {
        auto gs= glyph_size.find (o[i+1]);
        if (gs != glyph_size.end () && gs->second.first > 0)
          gpu_draw_coverage (r, o[i+1], gs->second.first, gs->second.second,
                             (const unsigned char*) glyph_cov[o[i+1]].data (),
                             o[i+2], o[i+3], col (o[i+4]));
        i += 5;
      }
      else if ((op == 3 || op == 4) && i + 3 <= nops) {
        bool line= (op == 3);
        int k= o[i+1], at= i + (line? 4: 3);
        if (k < 0 || at + 2 * k > nops) break;
        array<SI> xs (k), ys (k);
        for (int j= 0; j < k; j++) { xs[j]= o[at + 2*j] * P; ys[j]= -o[at + 2*j + 1] * P; }
        if (line) {
          r->set_pencil (pencil (col (o[i+3]), (o[i+2] * P) / 16));
          if (k == 2) r->line (xs[0], ys[0], xs[1], ys[1]);
          else r->lines (xs, ys);
        }
        else {
          r->set_pencil (pencil (col (o[i+2])));
          r->set_brush (brush (col (o[i+2])));
          r->polygon (xs, ys);
        }
        i= at + 2 * k;
      }
      else if (op == 5 && i + 10 <= nops) {
        r->set_pencil (pencil (col (o[i+8]), (o[i+7] * P) / 16));
        r->set_brush (brush (col (o[i+8])));
        SI ax1= o[i+1] * P, ay1= -o[i+4] * P, ax2= o[i+3] * P, ay2= -o[i+2] * P;
        if (o[i+9]) r->fill_arc (ax1, ay1, ax2, ay2, o[i+5], o[i+6]);
        else r->arc (ax1, ay1, ax2, ay2, o[i+5], o[i+6]);
        i += 10;
      }
      else if (op == 6 && i + 5 <= nops) {
        clip (o[i+1], o[i+2], o[i+3], o[i+4]);
        i += 5;
      }
      else if (op == 7 && i + 5 <= nops) {
        r->set_pencil (pencil (rgb_color (216, 216, 216)));
        r->fill (o[i+1] * P, -o[i+4] * P, o[i+3] * P, -o[i+2] * P);
        i += 5;
      }
      else if (op == 9 && i + 7 <= nops) {
        double m[6];
        for (int k= 0; k < 6; k++) { float v; memcpy (&v, &o[i+1+k], 4); m[k]= v; }
        gpu_push_matrix (r, m);
        i += 7;
      }
      else if (op == 10) {
        gpu_pop_matrix (r);
        i += 1;
      }
      else if (op == 8 && i + 5 <= nops) {
        auto pc= pictures.find (o[i+1]);
        if (pc != pictures.end ())
          r->draw_picture (pc->second, o[i+2] * P,
                           -(o[i+3] + pc->second->get_height ()) * P, o[i+4]);
        i += 5;
      }
      else break;
    }
    delete_renderer (r);
    frame= gframe;
    placed (n, w, h);
  }
};

// TAU_SHELL_EVAL: a command of Scheme for the core, once it draws (for
// the tests: a dialog to open); its pixels or its commands
static void
first_drawn () {
  static bool evaluated= false;
  if (evaluated) return;
  evaluated= true;
  if (getenv ("TAU_SHELL_EVAL") != NULL)
    core_say ("scheme " + escaped (getenv ("TAU_SHELL_EVAL")));
}

std::map<int, std::pair<int,int> > tau_view_rep::glyph_size;
std::map<int, std::string> tau_view_rep::glyph_cov;
std::map<int, picture> tau_view_rep::pictures;

// The glyphs and the pictures which a frame of commands names for the first
// time: kept whichever view it is for, even one which is not shown or a
// place which went (the core sends each once)
static void
learn_definitions (const int32_t* n, const unsigned char* body, size_t bytes) {
  int nops= n[16], ngl= n[17], nim= n[18];
  if (nops < 0 || ngl < 0 || nim < 0 || (size_t) 4 * nops + ngl + nim != bytes) return;
  std::map<int, std::pair<int,int> >& glyph_size= tau_view_rep::glyph_size;
  std::map<int, std::string>& glyph_cov= tau_view_rep::glyph_cov;
  std::map<int, picture>& pictures= tau_view_rep::pictures;
  const unsigned char* gl= body + (size_t) 4 * nops;
  const unsigned char* im= gl + ngl;
  auto get= [] (const unsigned char* p) { int32_t v; memcpy (&v, p, 4); return (int) v; };
  // the glyphs and the pictures which come for the first time
  for (size_t p= 0; p + 12 <= (size_t) ngl;) {
    int id= get (gl + p), gw= get (gl + p + 4), gh= get (gl + p + 8);
    p += 12;
    if (gw < 0 || gh < 0 || p + (size_t) gw * gh > (size_t) ngl) break;
    glyph_size[id]= std::make_pair (gw, gh);
    glyph_cov[id]= std::string ((const char*) gl + p, (size_t) gw * gh);
    p += (size_t) gw * gh;
  }
  fz_context* ctx= mupdf_context ();
  for (size_t p= 0; p + 12 <= (size_t) nim;) {
    int id= get (im + p), pw2= get (im + p + 4), ph2= get (im + p + 8);
    p += 12;
    if (pw2 <= 0 || ph2 <= 0 || p + (size_t) 4 * pw2 * ph2 > (size_t) nim) break;
    fz_pixmap* pm= mupdf_new_pixmap (pw2, ph2);
    if (pm != NULL) {
      unsigned char* d= fz_pixmap_samples (ctx, pm);
      ptrdiff_t st= fz_pixmap_stride (ctx, pm);
      const unsigned char* src= im + p;
      for (int j= 0; j < ph2; j++)
        for (int i= 0; i < pw2; i++) {
          const unsigned char* q= src + 4 * ((size_t) j * pw2 + i);
          unsigned char* t= d + (ptrdiff_t) j * st + 4 * i;
          int a= q[3]; // (premultiplied, as MuPDF keeps them)
          t[0]= (unsigned char) (q[0] * a / 255); t[1]= (unsigned char) (q[1] * a / 255);
          t[2]= (unsigned char) (q[2] * a / 255); t[3]= (unsigned char) a;
        }
      pictures[id]= mupdf_picture (pm, 0, 0);
      fz_drop_pixmap (ctx, pm);
    }
    p += (size_t) 4 * pw2 * ph2;
  }
}

static tau_view_rep*
view_canvas (int view) {
  auto it= views.find (view);
  return it == views.end () || it->second.empty ()? NULL: it->second.back ();
}

static void
view_add (int view, tau_view_rep* v) {
  views[view].push_back (v);
}

static void
view_remove (int view, tau_view_rep* v) {
  auto it= views.find (view);
  if (it == views.end ()) return;
  std::vector<tau_view_rep*>& l= it->second;
  bool last= !l.empty () && l.back () == v;
  l.erase (std::remove (l.begin (), l.end (), v), l.end ());
  if (l.empty ()) { views.erase (it); return; }
  // (the canvas before it has the view again: the core is told its size)
  if (last) l.back ()->say_place ();
}

/******************************************************************************
* The interface, from its descriptions
******************************************************************************/

static widget        the_window;       // the window of the shell
static widget        the_frame;        // the widget of TeXmacs inside it
static tau_view_rep* the_view= NULL;

widget tau_shell_window () { return the_window; }

// the frames which came while something else was waited for
static std::deque<core_frame> put_aside;

// The contents of a submenu, asked from the core and waited for: Vue asks
// for the widget of a menu when it opens it, and wants it then
static bool core_busy ();

// The requests for the contents of a submenu which were not answered yet:
// the core answers each, in order, and only the last answer is the one to
// show (an earlier one which came late has numbers which the core forgot
// when it answered the next)
static hashmap<int,int> expand_asked (0);

static bool
expand_answer (int number) {
  int left= expand_asked [number] - 1;
  if (left <= 0) expand_asked->reset (number);
  else expand_asked (number)= left;
  return left <= 0;
}

// The contents of a submenu, asked and waited for a little: Vue asks for
// them in its layout, when the submenu opens, and the window does not wait
// longer for the core (a busy one froze it, 3 s for each menu). What is
// not there by then comes later (contents_came): a json which is no
// object meanwhile.
static json
expand (int number, int wait_ms) {
  expand_asked (number)= expand_asked [number] + 1;
  core_say ("expand " + std::to_string (number));
  std::string part= std::to_string (number);
  auto until= std::chrono::steady_clock::now () +
              std::chrono::milliseconds (wait_ms);
  while (true) {
    std::unique_lock<std::mutex> g (frames_lock);
    while (!frames.empty ()) {
      core_frame f= std::move (frames.front ());
      frames.pop_front ();
      queued_bytes -= std::min (queued_bytes, f.body.size ());
      frames_drained.notify_all ();
      // (a frame with its two zeros, as in handle_frame)
      const char* z1= f.body.empty ()? NULL:
        (const char*) memchr (f.body.data (), 0, f.body.size ());
      const char* z2= z1 == NULL? NULL:
        (const char*) memchr (z1 + 1, 0, f.body.size () - (size_t) (z1 + 1 - (const char*) f.body.data ()));
      if (!strcmp (f.tag, "JSON") && z2 != NULL) {
        const char* kind= (const char*) f.body.data ();
        const char* fpart= z1 + 1;
        if (!strcmp (kind, "contents") && part == fpart &&
            expand_answer (number)) {
          const char* js= z2 + 1;
          if (getenv ("TAU_SHELL_DEBUG") != NULL)
            fprintf (stderr, "tau_shell] contents %s %.*s\n", fpart,
                     (int) std::min ((size_t) 1800, f.body.size () - (size_t) (js - kind)), js);
          return json_parse (js, f.body.size () - (size_t) (js - kind));
        }
        // (an earlier answer for the same submenu: dropped)
        if (!strcmp (kind, "contents") && part == fpart) continue;
      }
      put_aside.push_back (std::move (f));
    }
    if (core_gone ||
        frames_came.wait_until (g, until) == std::cv_status::timeout)
      return json ();
  }
}

void vue_commit_inputs (); // vue_widget.cpp

class invoke_command_rep: public command_rep {
  int number;
public:
  invoke_command_rep (int n): number (n) {}
  void apply () {
    // (what was typed in a field and not given yet goes first: "Ok")
    vue_commit_inputs ();
    core_say ("invoke " + std::to_string (number)); }
  void apply (object args) { (void) args; apply (); }
  tm_ostream& print (tm_ostream& out) { return out << "invoke " << number; }
};

// a value which a widget gives its command, as data which the core reads
static std::string
scheme_of (object x) {
  if (is_string (x)) return std_of (scm_quote (cork_to_utf8 (as_string (x))));
  if (is_bool (x)) return as_bool (x)? "#t": "#f";
  if (is_int (x)) return std::to_string (as_int (x));
  if (is_double (x)) {
    // (all of its digits, and a point whatever the locale says)
    char buf[64];
    snprintf (buf, sizeof (buf), "%.17g", as_double (x));
    for (char* q= buf; *q; q++) if (*q == ',') *q= '.';
    return buf;
  }
  // (a list as data: the core reads the values, it does not evaluate them)
  if (is_null (x)) return "()";
  if (is_list (x)) {
    std::string r;
    for (; !is_null (x); x= cdr (x)) r += (r == ""? "": " ") + scheme_of (car (x));
    return "(" + r + ")";
  }
  return "#f";
}

extern bool vue_committing_inputs; // vue_widget.cpp

// the command of an input: its value is the answer under a number. In a
// dialog which a return validates (one which asks for values), the value
// given by return then presses its last button ("Ok"), as in the page
class answer_command_rep: public command_rep {
  int number;
  int submit;
public:
  answer_command_rep (int n, int s= 0): number (n), submit (s) {}
  void apply () {}
  void apply (object args) {
    // (the arguments of the command; an input which is given up says #f)
    std::string r;
    if (is_list (args) && !is_null (args) && is_bool (car (args)) &&
        !as_bool (car (args)) && is_null (cdr (args))) return;
    if (is_list (args))
      for (; !is_null (args); args= cdr (args)) r += " " + scheme_of (car (args));
    else r= " " + scheme_of (args);
    core_say ("answer " + std::to_string (number) + escaped (r));
    if (submit != 0 && !vue_committing_inputs) {
      vue_commit_inputs (); // (the other fields of the dialog)
      core_say ("invoke " + std::to_string (submit));
    }
  }
  tm_ostream& print (tm_ostream& out) { return out << "answer " << number; }
};

// a toggle answers what it becomes
class toggle_command_rep: public command_rep {
  int number; bool on;
public:
  toggle_command_rep (int n, bool o): number (n), on (o) {}
  void apply () {
    on= !on;
    core_say ("answer " + std::to_string (number) + (on? " #t": " #f")); }
  void apply (object args) {
    if (is_list (args) && !is_null (args) && is_bool (car (args))) {
      on= as_bool (car (args));
      core_say ("answer " + std::to_string (number) + (on? " #t": " #f"));
    }
    else apply ();
  }
  tm_ostream& print (tm_ostream& out) { return out << "toggle " << number; }
};

// A part which the core sends again ("refresh"): a place for widgets
// which are replaced, in the layout of Vue, which is made anew at each pass
// (a slot goes with the widgets around it, when a menu closes or a part
// which holds it is itself sent again: the core may still refresh it)
class tau_slot_rep;
// (a refreshable may be in more than one place at a time, a bar and a
// menu which is open: each slot is refreshed)
struct slot_info { tau_slot_rep* slot; bool dialog; bool row; bool sized; };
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

static bool
slot_kept (int number, tau_slot_rep* slot) {
  auto it= slots.find (number);
  if (it == slots.end ()) return false;
  for (const slot_info& i : it->second) if (i.slot == slot) return true;
  return false;
}

class tau_slot_rep: public vue_widget_rep {
public:
  widget content;
  int number;
  tau_slot_rep (int number2): vue_widget_rep ("tau-slot"), number (number2) {}
  ~tau_slot_rep () {
    slot_forget (number, this);
  }
  void do_layout () { if (!is_nil (content)) concrete (content)->do_layout (); }
  bool post_layout () {
    return !is_nil (content) && concrete (content)->post_layout (); }
};

// where a node is: in a menu or a bar, or in a dialog (or a tool), where
// it is laid out; in a row or in a column
struct context { bool dialog; bool row; bool sized= false; };

// the first input of what is being made: it takes the keyboard
static widget first_input;

// the button which a return in a field of the dialog being made presses
static int dialog_submit= 0;

// the action of the last button among the nodes items (in their order)
static int
last_button (const json& items) {
  int r= 0;
  for (const json& node : items.a) {
    if (node["kind"].str () == "entry" && node["button"].truth ())
      r= node["action"].num ();
    if (node.has ("items")) { int b= last_button (node["items"]); if (b) r= b; }
  }
  return r;
}

static widget build (const json& node, int style, context c);
static array<widget> build_items (const json& items, int style, context c);

static widget
pack (array<widget> a, context c) {
  if (N(a) == 1) return a[0];
  if (c.dialog) return c.row? horizontal_list (a): vertical_list (a);
  return c.row? horizontal_menu (a): vertical_menu (a);
}

// a command of Scheme for the core
class scheme_command_rep: public command_rep {
  std::string code;
public:
  scheme_command_rep (std::string code2): code (code2) {}
  void apply () { core_say ("scheme " + escaped (code)); }
  tm_ostream& print (tm_ostream& out) { return out << "scheme command"; }
};

// The submenus which opened before their contents came: a slot each,
// which the contents fill when they come (the menu is laid out again)
static hashmap<int,widget> contents_waited;

class contents_promise_rep: public promise_rep<widget> {
  int number;
public:
  contents_promise_rep (int n): number (n) {}
  tm_ostream& print (tm_ostream& out) { return out << "contents " << number; }
  widget eval () {
    json c= expand (number, core_busy ()? 0: 80);
    if (c.kind == json::OBJ)
      return vertical_menu (build_items (c["items"], 0, { false, false }));
    tau_slot_rep* slot= tm_new<tau_slot_rep> (0);
    array<widget> wait;
    wait << text_widget ("<#2026>", WIDGET_STYLE_GREY, black, false);
    slot->content= vertical_menu (wait);
    widget w (slot);
    contents_waited (number)= w;
    return w;
  }
};

// the contents of a submenu which came after it opened
static void
contents_came (int number, const json& c) {
  if (!contents_waited->contains (number)) return;
  widget w= contents_waited [number];
  contents_waited->reset (number);
  tau_slot_rep* slot= (tau_slot_rep*) w.rep;
  slot->content= vertical_menu (build_items (c["items"], 0, { false, false }));
  gui_needs_relayout= true;
  needs_update ();
  if (getenv ("TAU_SHELL_DEBUG") != NULL)
    fprintf (stderr, "tau_shell] the menu %d is filled\n", number);
}

// what an entry or a submenu shows: its icon or its label
static widget
build_label (const json& node, int style) {
  if (node.has ("icon") && node["icon"].str () != "")
    // By its name, as the menus of TeXmacs name it: Vue finds the file
    // in the icon set and the theme, and gives it the size of an icon
    // (the file which the core found is drawn at its own size: a flag
    // filled the window)
    return xpm_widget (url (node["icon"].text ()));
  if (node.has ("color")) {
    // a color of a palette: a patch of it ("rgba(r,g,b,a)" for the page)
    int r= 0, g= 0, b= 0;
    sscanf (node["color"].str ().c_str (), "rgba(%d,%d,%d", &r, &g, &b);
    char hex[8];
    snprintf (hex, sizeof (hex), "#%02x%02x%02x", r & 255, g & 255, b & 255);
    int w= node.has ("width")? node["width"].size (): 24;
    int h= node.has ("height")? node["height"].size (): 18;
    return glue_widget (tree (hex), false, false, w * PIXEL, h * PIXEL);
  }
  if (node["symbol"].truth ())
    // a symbol of a palette of mathematics: typeset as in a document
    // (the font of the interface has no such glyphs), as the menus of
    // TeXmacs do
  {
    // (a symbol which Unicode has not comes under its name of TeXmacs,
    // "<big-int-2>": not to be read as the three characters it is made of)
    // The core also says the symbol as TeXmacs names it ("<jmath>"),
    // which is what is typeset: back from Unicode it would be a character
    // by its number, which the fonts of mathematics may not have.
    std::string l= node["label"].str ();
    string sym= (l.size () > 2 && l[0] == '<' && l[l.size () - 1] == '>')
                ? string (l.c_str ()): node["label"].text ();
    if (node.has ("tm") && node["tm"].str () != "")
      sym= string (node["tm"].str ().c_str ());
    // (not transparent: on the grey of the menus, a canvas of Vue which
    // paints nothing behind it stays white)
    return box_widget (tree (TUPLE), sym, black, false, false);
  }
  return text_widget (node["label"].text (), style, black, false);
}

static array<string>
strings_of (const json& a) {
  array<string> r;
  for (const json& v : a.a) r << v.text ();
  return r;
}

// an input with its label before it
static widget
labelled (const json& node, widget w) {
  if (node["label"].str () == "") return w;
  array<widget> a;
  a << text_widget (node["label"].text (), 0, black, false)
    << glue_widget (false, false, 6 * PIXEL, 0) << w;
  return horizontal_list (a);
}

static widget
build (const json& node, int style, context c) {
  std::string kind= node["kind"].str ();
  bool enabled= !node.has ("enabled") || node["enabled"].truth ();
  int st= style | (enabled? 0: WIDGET_STYLE_INERT | WIDGET_STYLE_GREY);
  context row= { c.dialog, true, c.sized }, column= { c.dialog, false, c.sized };
  string width= node["width"].text ();
  widget w;
  if (kind == "horizontal" || kind == "hlist" || kind == "class")
    w= c.dialog? horizontal_list (build_items (node["items"], style, row))
               : horizontal_menu (build_items (node["items"], style, row));
  else if (kind == "vertical" || kind == "vlist" || kind == "division")
    w= c.dialog? vertical_list (build_items (node["items"], style, column))
               : vertical_menu (build_items (node["items"], style, column));
  else if (kind == "minibar")
    w= minibar_menu (build_items (node["items"], style, row));
  else if (kind == "tile")
    w= tile_menu (build_items (node["items"], style, row),
                  // (at least one: with none the layout went round for ever)
                  node.has ("columns")? max (1, node["columns"].num ()): 8);
  else if (kind == "separator")
    w= menu_separator (c.dialog? node["vertical"].truth (): c.row);
  else if (kind == "group")
    w= menu_group (node["label"].text (), style);
  else if (kind == "glue")
    w= glue_widget (node["hext"].truth (), node["vext"].truth (),
                    node["width"].size () * PIXEL, node["height"].size () * PIXEL);
  else if (kind == "text")
    w= text_widget (node["label"].text (), style, black, false);
  else if (kind == "color") {
    // a patch of a color by itself (the color of the text, in the footer)
    if (!node.has ("color")) return widget ();
    w= build_label (node, style);
  }
  else if (kind == "entry") {
    command cmd= tm_new<invoke_command_rep> (node["action"].num ());
    if (node["button"].truth () && c.dialog) st |= WIDGET_STYLE_BUTTON;
    if (c.dialog && node["check"].str () != "") st |= WIDGET_STYLE_PRESSED;
    // (a symbol or a color of a palette: the patch alone)
    bool patch= node["symbol"].truth () || node.has ("color");
    w= menu_button (build_label (node, st), cmd, node["check"].text (),
                    patch? string (""): node["shortcut"].text (), st);
  }
  else if (kind == "submenu") {
    promise<widget> pw= tm_new<contents_promise_rep> (node["contents"].num ());
    if (node["pull"].str () == "right") w= pullright_button (build_label (node, st), pw);
    else w= pulldown_button (build_label (node, st), pw);
  }
  else if (kind == "refreshable") {
    int number= node["number"].num ();
    tau_slot_rep* slot= tm_new<tau_slot_rep> (number);
    slot->content= pack (build_items (node["items"], style, c), c);
    slots[number].push_back (slot_info { slot, c.dialog, c.row, c.sized });
    w= widget (slot);
  }
  else if (kind == "hsplit" || kind == "vsplit") {
    array<widget> a= build_items (node["items"], style, column);
    if (N(a) >= 2) w= (kind == "hsplit"? hsplit_widget (a[0], a[1]): vsplit_widget (a[0], a[1]));
    else w= pack (a, column);
  }
  else if (kind == "scrollable") {
    // A list of choices scrolls by itself in Vue when it has less room
    // than it needs (in a resize): around it a canvas would be a second
    // thing which scrolls, at the same place, and the wheel went to the
    // one which had nothing to scroll
    const json& in= node["items"];
    if (in.a.size () == 1 && in.a[0]["kind"].str () == "choice")
      w= pack (build_items (in, style, column), column);
    else
      w= user_canvas_widget (pack (build_items (in, style, column), column), 0);
  }
  else if (kind == "resize") {
    context inside= column;
    inside.sized= true;
    widget inner= pack (build_items (node["items"], style, inside), inside);
    string h= node["height"].text ();
    w= resize_widget (inner, 0, width, h, width, h, width, h, "", "");
  }
  else if (kind == "box") {
    array<widget> a;
    if (node["label"].str () != "") a << menu_group (node["label"].text (), style);
    a << build_items (node["items"], style, column);
    w= vertical_list (a);
  }
  else if (kind == "aligned") {
    array<widget> lhs, rhs;
    for (const json& r : node["rows"].a) {
      lhs << pack (build_items (r["left"], style, row), row);
      rhs << pack (build_items (r["right"], style, row), row);
    }
    w= aligned_widget (lhs, rhs, 0, 0, 0, 0);
  }
  else if (kind == "tabs") {
    // (with icons for the tabs, by their names as for the buttons: the
    // preferences)
    array<widget> tabs, bodies;
    array<url> icons;
    for (const json& t : node["tabs"].a) {
      tabs << pack (build_items (t["label"], style, row), row);
      bodies << pack (build_items (t["items"], style, column), column);
      if (t.has ("icon") && t["icon"].str () != "") icons << url (t["icon"].text ());
    }
    if (N(icons) == N(tabs) && N(tabs) > 0) w= icon_tabs_widget (icons, tabs, bodies);
    else w= tabs_widget (tabs, bodies);
  }
  else if (kind == "view") {
    w= widget (tm_new<tau_view_rep> (node["view"].num (), true,
                                     !node.has ("input") || node["input"].truth (),
                                     node["width"].size () * PIXEL,
                                     node["height"].size () * PIXEL));
    // A view fills the room it is given, and where nothing gives it any
    // (a page of tabs in a window which takes the size of its contents:
    // the consoles) it had none. It gets the size which the core says,
    // unless something around it already sets one (a resize).
    if (!c.sized && node["width"].size () > 0 && node["height"].size () > 0) {
      string vw= as_string (node["width"].size ()) * "px";
      string vh= as_string (node["height"].size ()) * "px";
      w= resize_widget (w, 0, vw, vh, vw, vh, vw, vh, "", "");
    }
  }
  else if (kind == "input") {
    command cmd= tm_new<answer_command_rep> (node["answer"].num (),
                                             dialog_submit);
    array<string> def;
    def << node["value"].text ();
    for (const json& v : node["proposals"].a)
      if (v.str () != node["value"].str ()) def << v.text ();
    w= input_text_widget (cmd, node["type"].text (), def, st, width);
    if (is_nil (first_input) && enabled) {
      first_input= w;
    }
  }
  else if (kind == "enum") {
    command cmd= tm_new<answer_command_rep> (node["answer"].num ());
    array<string> vals= strings_of (node["values"]);
    if (node["editable"].truth ()) vals << string ("");
    w= labelled (node, enum_widget (cmd, vals, node["value"].text (), st, width));
  }
  else if (kind == "choice") {
    command cmd= tm_new<answer_command_rep> (node["answer"].num ());
    array<string> vals= strings_of (node["values"]), chosen= strings_of (node["chosen"]);
    if (node.has ("filter"))
      w= choice_widget (cmd, vals, N(chosen) > 0? chosen[0]: string (""),
                        node["filter"].text ());
    else if (node["multiple"].truth ()) w= choice_widget (cmd, vals, chosen, st);
    else w= choice_widget (cmd, vals, N(chosen) > 0? chosen[0]: string (""), st);
  }
  else if (kind == "toggle") {
    bool on= node["on"].truth ();
    command cmd= tm_new<toggle_command_rep> (node["answer"].num (), on);
    w= labelled (node, toggle_widget (cmd, on, st));
  }
  else {
    static hashmap<string,bool> told (false);
    string k (kind.c_str ());
    if (!told[k]) {
      told (k)= true;
      cout << "tau_shell] no widget yet for " << k << LF;
    }
    if (!c.dialog) return widget ();
    return text_widget ("[" * k * "]", WIDGET_STYLE_GREY, black, false);
  }
  if (node.has ("help") && node["help"].str () != "" && !is_nil (w) &&
      (kind == "entry" || kind == "submenu"))
    w= balloon_widget (w, text_widget (node["help"].text (), 0, black, false));
  return w;
}

static array<widget>
build_items (const json& items, int style, context c) {
  array<widget> a;
  for (const json& item : items.a) {
    widget w= build (item, style, c);
    if (!is_nil (w)) a << w;
  }
  return a;
}

void vue_focus_input (widget frame, widget input); // vue_widget.cpp

// a part of the window: the menu bar, an icon bar, the tools at a side
void vue_set_footer_menus (widget tm, bool on, widget env, widget path); // vue_widget.cpp
float vue_footer_room (widget tm);
static bool footer_menus_on= false;

static void
set_part (std::string part, const json& desc) {
  if (part == "footer-env" || part == "footer-path") {
    // the interactive status bar: its two menus, which Vue lays out in
    // the place of the texts of the footer
    context c= { false, true };
    widget w= horizontal_menu (build_items (desc["items"], 0, c));
    if (part == "footer-env") vue_set_footer_menus (the_frame, footer_menus_on, w, widget ());
    else vue_set_footer_menus (the_frame, footer_menus_on, widget (), w);
    return;
  }
  bool tool= part.compare (0, 5, "side-") == 0 || part.compare (0, 7, "bottom-") == 0;
  context c= { tool, !tool };
  first_input= widget ();
  widget pending_focus;
  widget w= pack (build_items (desc["items"], 0, c), c);
  if (tool) {
    // a tool with a field (the search) takes the keyboard when it comes,
    // and the view has it back when the tool goes
    static hashmap<string,bool> had_input (false);
    string key (part.c_str ());
    if (!is_nil (first_input)) {
      // (by its name, as TeXmacs does: the field is not laid out yet)
      if (!had_input [key]) pending_focus= first_input;
      had_input (key)= true;
    }
    else if (had_input [key]) {
      had_input (key)= false;
      focus_current_pane ();
    }
  }
  first_input= widget ();
  if (part == "menu") {
    // the logo of Tau at the left of the menus: a button for the page
    // about Tau and what changed (as "About Tau" in the Help menu)
    static url logo= resolve (url ("$TEXMACS_PATH/misc/pixmaps/tau-logo.svg"));
    if (!is_none (logo)) {
      command about= tm_new<scheme_command_rep> (
        "(load-help-article \"about/tau/tau\")");
      array<widget> a;
      a << menu_button (xpm_widget (logo), about, "", "", 0) << w;
      w= horizontal_menu (a);
    }
    set_main_menu (the_frame, w);
  }
  else if (part == "icons-0") set_main_icons (the_frame, w);
  else if (part == "icons-1") set_mode_icons (the_frame, w);
  else if (part == "icons-2") set_focus_icons (the_frame, w);
  else if (part == "side-0") set_side_tools (the_frame, w);
  else if (part == "side-1") set_left_tools (the_frame, w);
  else if (part == "bottom-0") set_bottom_tools (the_frame, w);
  else if (part == "bottom-1") set_extra_tools (the_frame, w);
  // (the field itself, not the first with its type: the search of another
  // tool, laid out before it, took the keyboard)
  if (!is_nil (pending_focus)) vue_focus_input (the_frame, pending_focus);
}

static void
set_visible (std::string part, bool flag) {
  if (part == "menu") set_header_visibility (the_frame, flag);
  else if (part == "icons-0") set_main_icons_visibility (the_frame, flag);
  else if (part == "icons-1") set_mode_icons_visibility (the_frame, flag);
  else if (part == "icons-2") set_focus_icons_visibility (the_frame, flag);
  else if (part == "footer") set_footer_visibility (the_frame, flag);
  else if (part == "side-0") set_side_tools_visibility (the_frame, flag);
  else if (part == "side-1") set_left_tools_visibility (the_frame, flag);
  else if (part == "bottom-0") set_bottom_tools_visibility (the_frame, flag);
  else if (part == "bottom-1") set_extra_tools_visibility (the_frame, flag);
}

/******************************************************************************
* The dialogs, the menu of a view, the clipboard, the files
******************************************************************************/

static hashmap<int,widget> dialogs; // number of a dialog -> its window

class close_dialog_command_rep: public command_rep {
  int id;
public:
  close_dialog_command_rep (int i): id (i) {}
  void apply () { core_say ("close " + std::to_string (id)); }
  void apply (object args) { (void) args; apply (); }
  tm_ostream& print (tm_ostream& out) { return out << "close " << id; }
};

static void
remove_dialog (int id) {
  if (!dialogs->contains (id)) return;
  widget win= dialogs [id];
  dialogs->reset (id);
  set_visibility (win, false);
  destroy_window_widget (win);
}

static void
show_dialog (const json& m) {
  int id= m["id"].num ();
  remove_dialog (id); // (shown again: with its new contents)
  context c= { true, false };
  first_input= widget ();
  dialog_submit= m["submit"].truth ()? last_button (m["items"]): 0;
  widget body= pack (build_items (m["items"], 0, c), c);
  dialog_submit= 0;
  command quit= tm_new<close_dialog_command_rep> (id);
  widget win= plain_window_widget (body, m["title"].text (), quit);
  dialogs (id)= win;
  set_visibility (win, true);
  first_input= widget ();
}

static void
refresh_part (const json& m) {
  int number= m["number"].num ();
  auto it= slots.find (number);
  if (it == slots.end ()) return;
  // Each slot of the number gets contents of its own (a widget is in one
  // place). The content of a slot may have a slot of the same number: it
  // is given to the slot which is refreshed, never to the new one (which
  // held itself, and its layout had no end); a slot which went while
  // another was refreshed is left.
  std::vector<slot_info> l= it->second;
  for (const slot_info& info : l) {
    if (!slot_kept (number, info.slot)) continue;
    widget keep (info.slot);
    context c= { info.dialog, info.row, info.sized };
    info.slot->content= pack (build_items (m["items"], 0, c), c);
  }
  gui_needs_relayout= true;
}

// The menu of a view, where the pointer was pressed for it (a busy core
// answers late: the menu then opened wherever the pointer had gone)
static widget context_menu;
static float  pressed_x= 0, pressed_y= 0;
static Uint64 pressed_at= 0;

static void
pointer_pressed () {
  SDL_GetGlobalMouseState (&pressed_x, &pressed_y);
  pressed_at= SDL_GetTicks ();
}

static bool
close_context_menu () {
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
show_context_menu (const json& m) {
  close_context_menu ();
  widget menu= vertical_menu (build_items (m["items"], 0, { false, false }));
  context_menu= popup_window_widget (popup_widget (menu), "Popup menu");
  float x= 0, y= 0;
  // (a menu which the core opens by itself, without a click: at the pointer)
  if (pressed_at != 0 && SDL_GetTicks () - pressed_at < 10000) {
    x= pressed_x; y= pressed_y; pressed_at= 0; }
  else SDL_GetGlobalMouseState (&x, &y);
  set_position (context_menu, (SI) (x * PIXEL), (SI) (-y * PIXEL));
  set_visibility (context_menu, true);
}

// the view of the pane which has the keyboard: the current view of the core
static tau_view_rep* current_view ();

// A tooltip of the core: a view in a small window over the current view
static hashmap<string,widget> tooltips;
static void
show_tooltip (const json& m) {
  string id= m["id"].text ();
  if (tooltips->contains (id)) {
    widget old= tooltips [id];
    tooltips->reset (id);
    set_visibility (old, false);
    destroy_window_widget (old);
  }
  tau_view_rep* over= current_view ();
  if (m["view"].num () == 0 || over == NULL) return;
  int tw= m["width"].size (), th= m["height"].size ();
  widget v (tm_new<tau_view_rep> (m["view"].num (), true, false,
                                  tw * PIXEL, th * PIXEL));
  widget win= tooltip_window_widget (v, "Tooltip");
  SI wx= 0, wy= 0, cx= 0, cy= 0;
  get_position (the_window, wx, wy);
  get_position (widget (over), cx, cy);
  // (inside the window, as the page keeps it inside its own)
  SI ww= 0, wh= 0;
  get_size (the_window, ww, wh);
  SI tx= cx + (SI) m["x"].size () * PIXEL, ty= -cy + (SI) m["y"].size () * PIXEL;
  tx= max ((SI) 0, min (tx, ww - (SI) tw * PIXEL));
  ty= max ((SI) 0, min (ty, wh - (SI) th * PIXEL));
  set_position (win, wx + tx, wy - ty);
  set_visibility (win, true);
  tooltips (id)= win;
}

static std::string
clipboard_text () {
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
    core_say ("chosen " + std::to_string (ticket) + " " + escaped (std_of (path)));
    chooser= widget (); // (the two refer to each other)
  }
  void apply (object args) { (void) args; apply (); }
  tm_ostream& print (tm_ostream& out) { return out << "file " << ticket; }
};

static void
choose_file (const json& m) {
  std::string mode= m["mode"].str ();
  if (mode == "browse") return; // (the files are those of the computer)
  file_chosen_command_rep* rep= tm_new<file_chosen_command_rep> (m["ticket"].num ());
  command cmd (rep);
  // (not "image": the chooser of Vue then asks the editor for sizes)
  widget ch= file_chooser_widget (cmd, "generic", mode == "save"? string ("Save"): string (""));
  rep->chooser= ch;
  // (the folder and the name as the system has them, in UTF-8: the
  // chooser gives them to the dialog of the system as they are)
  send<string> (ch, SLOT_DIRECTORY, string (m["dir"].str ().c_str ()));
  if (mode == "save") send<string> (ch, SLOT_FILE, string (m["name"].str ().c_str ()));
  widget win= plain_window_widget (ch, m["title"].text ());
  set_visibility (win, true);
}

/******************************************************************************
* What the core says, at each turn of the loop of Vue
******************************************************************************/

// When the core is busy (a document is loaded, a long one typeset) it
// answers nothing, and this program stays alive: it says so. As the page
// does, it asks the core a few times a second whether it is there (a
// ping); an answer which is late is the core at work. The right footer
// then says "Working", with the seconds once they count, and has its text
// back with the answer. A timer turns the loop of Vue meanwhile.
static string right_footer;    // what the core said last
static bool   busy_asked= false;
static Uint64 busy_asked_at= 0, busy_last= 0;
static int    busy_shown= -1;   // the seconds which the footer shows, or -1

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

static bool
core_busy () {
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
    if (now - said_at > 5000) return;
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
  SDL_Event e; SDL_zero (e); e.type= frame_event;
  SDL_PushEvent (&e);
  return interval;
}

// The other windows of the core (View -> New window) are panes of the
// one window, side by side with a line between them which is dragged, as
// in the page: each has a view, and the bars are those of the view which
// has the keyboard, as the core says them. The main place is the first.
struct pane { widget w; tau_view_rep* view; };
static hashmap<int,pointer> panes (NULL); // number of a place -> its pane
static array<int> pane_order;             // the places, from left to right
static int main_place= 0;
static int current_place= 0;              // the one which has the keyboard

// The keyboard for the view of the pane which has it, once it is laid out
// (given to the frame, it went to the line between the panes, and the
// keys went nowhere until a pane was clicked)
static bool focus_pending= false;

static void
focus_current_pane () {
  focus_pending= true;
}

static void
show_panes () {
  widget w;
  for (int i= 0; i < N(pane_order); i++) {
    pane* p= (pane*) panes [pane_order[i]];
    if (p == NULL) continue;
    w= is_nil (w)? p->w: hsplit_widget (w, p->w);
  }
  if (!is_nil (w)) set_scrollable (the_frame, w);
  focus_current_pane ();
}

// A right click on a tag of the interactive footer (vue_widget.cpp): the
// tag is selected by its command, which went first, and the core is asked
// for the context menu of the view which has the keyboard
static tau_view_rep*
current_view () {
  pane* p= (pane*) panes [current_place];
  return p != NULL? p->view: the_view;
}

void
tau_shell_footer_popup () {
  tau_view_rep* v= current_view ();
  pointer_pressed ();
  if (v != NULL && v->view)
    core_say ("popup " + std::to_string (v->view));
}

struct json;
static json last_buffers;
static void set_tabs (const json& desc);

static tau_view_rep*
view_of_place (int place) {
  if (place <= 0) return NULL; // (not a place: a frame which is wrong)
  pane* p= (pane*) panes [place];
  if (p == NULL) {
    p= new pane ();
    bool shown= true;
    if (main_place == 0 && the_view != NULL) {
      // (the view which the window was made with, which it shows)
      main_place= current_place= place;
      p->view= the_view;
    }
    else {
      p->view= tm_new<tau_view_rep> ();
      shown= false;
      if (main_place == 0) {
        // (all the panes went: this one is the first again)
        main_place= current_place= place;
        the_view= p->view;
      }
    }
    p->w= widget (p->view);
    panes (place)= (pointer) p;
    pane_order << place;
    // (a new pane takes the keyboard, as in the page: the core made its
    // window the current one)
    if (!shown) current_place= place;
    if (N(pane_order) > 1 || !shown) show_panes ();
    if (!shown && last_buffers.kind == json::OBJ) set_tabs (last_buffers);
  }
  return p->view;
}

// the places which the core has no more
static void
drop_panes (const json& desc) {
  array<int> kept;
  bool changed= false;
  for (int i= 0; i < N(pane_order); i++) {
    int place= pane_order[i];
    bool found= false;
    for (const json& w : desc["windows"].a) found= found || w["window"].num () == place;
    if (found) { kept << place; continue; }
    pane* p= (pane*) panes [place];
    panes->reset (place);
    if (p != NULL && p->view == the_view) the_view= NULL;
    delete p;
    changed= true;
  }
  if (!changed) return;
  pane_order= kept;
  if (N(kept) == 0) {
    // (the places which come next start again; the window keeps showing
    // what it showed until then)
    main_place= current_place= 0;
    return;
  }
  if (N(kept) > 0) {
    pane* first= (pane*) panes [kept[0]];
    if (the_view == NULL && first != NULL) { the_view= first->view; main_place= kept[0]; }
    bool has= false;
    for (int i= 0; i < N(kept); i++) has= has || kept[i] == current_place;
    if (!has) current_place= kept[0];
  }
  show_panes ();
}

// The documents, as tabs over the view: the one which is shown is
// pressed, a click shows another one, the cross closes one (the core asks
// first when it is not saved). One document: no tabs. They are in the
// place of the fourth icon bar (the icons of the user), just above the
// view, which the core seldom uses: what it says of that bar is dropped.

class buffer_command_rep: public command_rep {
  std::string what, name; int place;
public:
  buffer_command_rep (std::string w, int p, std::string n):
    what (w), name (n), place (p) {}
  void apply () {
    core_say ("buffer " + what + " " + std::to_string (place) + " " + escaped (name)); }
  void apply (object args) { (void) args; apply (); }
  tm_ostream& print (tm_ostream& out) { return out << "buffer"; }
};

// (last_buffers: the documents and the places, as last told)

static void
set_tabs (const json& desc) {
  if (desc["windows"].a.empty ()) return;
  const json* found= &desc["windows"].a.front ();
  for (const json& w : desc["windows"].a)
    if (w["window"].num () == current_place) found= &w;
  const json& win= *found;
  int place= win["window"].num ();
  array<widget> a;
  if (desc["buffers"].a.size () > 1)
    for (const json& b : desc["buffers"].a) {
      bool current= b["name"].str () == win["buffer"].str ();
      string title= b["title"].text () * (b["modified"].truth ()? string (" *"): string (""));
      int st= WIDGET_STYLE_BUTTON | (current? WIDGET_STYLE_PRESSED: 0);
      // (the one which the current pane shows: in bold and in blue, the
      // others in grey; the whole name of its file when the pointer rests)
      widget label= text_widget (title, current? WIDGET_STYLE_BOLD: 0,
                                 current? rgb_color (0, 64, 160): rgb_color (96, 96, 96), false);
      widget tab= menu_button (label, tm_new<buffer_command_rep> ("switch", place, b["name"].str ()),
                               "", "", st);
      a << balloon_widget (tab, text_widget (b["name"].text (), 0, black, false))
        << menu_button (text_widget ("<times>", WIDGET_STYLE_GREY, black, false),
                        tm_new<buffer_command_rep> ("close", place, b["name"].str ()),
                        "", "", 0)
        << glue_widget (false, false, 6 * PIXEL, 0);
    }
  if (desc["windows"].a.size () > 1) {
    // more than one pane: each can be closed
    a << glue_widget (true, false, 0, 0);
    int nr= 0;
    for (int i= 0; i < N(pane_order); i++) {
      nr++;
      bool cur= pane_order[i] == current_place;
      a << text_widget ("Pane " * as_string (nr), cur? WIDGET_STYLE_BOLD: WIDGET_STYLE_GREY, black, false)
        << menu_button (text_widget ("<times>", WIDGET_STYLE_GREY, black, false),
                        tm_new<buffer_command_rep> (std::string ("close-window"), pane_order[i], std::string ("-")),
                        "", "", 0)
        << glue_widget (false, false, 8 * PIXEL, 0);
    }
  }
  if (N(a) > 0) {
    if (desc["windows"].a.size () <= 1) a << glue_widget (true, false, 0, 0);
    set_user_icons (the_frame, horizontal_menu (a));
  }
  set_user_icons_visibility (the_frame, N(a) > 0);
}

// a view got the keyboard: its place is the current one, whose documents
// the tabs show
static void
view_has_keyboard (tau_view_rep* v) {
  for (int i= 0; i < N(pane_order); i++) {
    pane* p= (pane*) panes [pane_order[i]];
    if (p == NULL || p->view != v || pane_order[i] == current_place) continue;
    current_place= pane_order[i];
    if (last_buffers.kind == json::OBJ) set_tabs (last_buffers);
  }
}

static void
handle_message (std::string kind, std::string part, const json& desc) {
  if (kind == "batch") {
    // what Scheme said in a turn: each with its kind and its part
    for (const json& m : desc["msgs"].a)
      handle_message (m["t"].str (), m["part"].str (), m);
  }
  else if (kind == "chrome") set_part (part, desc);
  else if (kind == "visible") set_visible (part, desc["visible"].truth ());
  else if (kind == "footer-menus") {
    footer_menus_on= desc["on"].truth ();
    vue_set_footer_menus (the_frame, footer_menus_on, widget (), widget ());
  }
  else if (kind == "footer") {
    if (part == "left") set_left_footer (the_frame, desc["text"].text ());
    else {
      right_footer= desc["text"].text ();
      if (busy_shown < 0) set_right_footer (the_frame, right_footer);
    }
  }
  else if (kind == "buffers") {
    // the title of the window: the document which is shown
    if (desc["windows"].a.empty ()) return;
    drop_panes (desc);
    last_buffers= desc;
    set_tabs (desc);
    // the title of the window: the document of the pane with the keyboard
    for (const json& w : desc["windows"].a)
      if (w["window"].num () == current_place)
        for (const json& b : desc["buffers"].a)
          if (b["name"].str () == w["buffer"].str ())
            set_name (the_window, b["title"].text () *
                      (b["modified"].truth ()? string (" * - Tau"): string (" - Tau")));
  }
  else if (kind == "dialog") show_dialog (desc);
  else if (kind == "close") remove_dialog (desc["id"].num ());
  else if (kind == "refresh") refresh_part (desc);
  else if (kind == "popup") show_context_menu (desc);
  else if (kind == "tooltip") show_tooltip (desc);
  else if (kind == "preference") {
    // a preference which Vue reads (the place of the icon bars, the
    // theme, the icons): they are the core's, which says them
    // (as TeXmacs keeps them, not texts for the screen: no encoding)
    string name (desc["name"].str ().c_str ());
    string value (desc["value"].str ().c_str ());
    if (get_user_preference (name, "") != value) {
      set_user_preference (name, value);
      if (name == "gui theme") set_vue_theme (value);
      gui_needs_relayout= true;
      needs_update ();
    }
  }
  else if (kind == "clipboard") SDL_SetClipboardText (desc["text"].str ().c_str ());
  else if (kind == "paste-request") {
    tau_view_rep* v= current_view ();
    if (v != NULL && v->view)
      core_say ("paste " + std::to_string (v->view) + " " + escaped (clipboard_text ()));
  }
  else if (kind == "files") choose_file (desc);
  else if (kind == "fullscreen") set_full_screen (the_window, desc["on"].truth ());
  else if (kind == "open-pdf") {
    // Print and Preview write a PDF: the program of the system shows it
    // (started by a child which ends at once and is waited for: the
    // program belongs to nobody here, and leaves nothing behind)
    std::string path= desc["path"].str ();
    pid_t pid= fork ();
    if (pid == 0) {
      if (fork () == 0) {
#ifdef __APPLE__
        execlp ("open", "open", path.c_str (), (char*) NULL);
#else
        execlp ("xdg-open", "xdg-open", path.c_str (), (char*) NULL);
#endif
        _exit (127);
      }
      _exit (0);
    }
    if (pid > 0) { int status= 0; waitpid (pid, &status, 0); }
  }
  // ("contents" which come here came after expand had stopped waiting)
  else if (kind == "contents") {
    int number= atoi (part.c_str ());
    if (expand_answer (number)) contents_came (number, desc);
  }
}

static bool hello_seen= false;

static void
handle_frame (core_frame& f) {
  if (!strcmp (f.tag, "HELO")) {
    // what the core is: the messages of the same version, or nothing
    hello_seen= true;
    int version= atoi (std::string (f.body.begin (), f.body.end ()).c_str ());
    if (version != TAU_PROTOCOL) {
      std::lock_guard<std::mutex> g (frames_lock);
      core_wrong= "it speaks version " + std::to_string (version) +
                  " of the messages, this program version " +
                  std::to_string (TAU_PROTOCOL);
    }
    // the views as commands, which the GPU draws (TAU_GPU=1, with the GPU
    // renderer of Vue: misc/tau/shell/Makefile, THORVG)
    else if (vue_gpu_windows () && getenv ("TAU_GPU") != NULL &&
             strcmp (getenv ("TAU_GPU"), "0") != 0)
      core_say ("gpu 1");
    return;
  }
  if (!hello_seen) {
    // (a core from before the versions)
    std::lock_guard<std::mutex> g (frames_lock);
    if (core_wrong == "") core_wrong= "it did not say which messages it speaks";
    return;
  }
  if (!strcmp (f.tag, "VIEW")) {
    int view= 0, window= 0;
    char what[16]= "shown";
    sscanf (std::string (f.body.begin (), f.body.end ()).c_str (), "%d %d %15s",
            &view, &window, what);
    if (!strcmp (what, "hidden")) {
      // (no more keys for it; the view which the place shows now follows,
      // or came already)
      tau_view_rep* v= view_canvas (view);
      if (v != NULL && v->view == view) v->set_view (0);
      return;
    }
    tau_view_rep* v= view_of_place (window);
    if (v != NULL) v->set_view (view);
  }
  else if (!strcmp (f.tag, "PANT") && f.body.size () >= PANT_HEAD) {
    int32_t n[16];
    memcpy (n, f.body.data (), PANT_HEAD);
    tau_view_rep* v= view_canvas (n[0]);
    static bool debug= (getenv ("TAU_SHELL_DEBUG") != NULL);
    if (debug)
      fprintf (stderr, "tau_shell] PANT view %d place %d size %dx%d rect %d,%d %dx%d scroll %d,%d of %dx%d%s\n",
               n[0], n[1], n[2], n[3], n[4], n[5], n[6], n[7], n[10], n[11], n[8], n[9],
               v == NULL? " (no canvas)": (n[1] != v->place? " (another place)": ""));
    if (v != NULL) v->paint (n, f.body.data () + PANT_HEAD, f.body.size () - PANT_HEAD);
    first_drawn ();
  }
  else if (!strcmp (f.tag, "DLST") && f.body.size () >= 76) {
    int32_t n[19];
    memcpy (n, f.body.data (), 76);
    learn_definitions (n, (const unsigned char*) f.body.data () + 76, f.body.size () - 76);
    tau_view_rep* v= view_canvas (n[0]);
    static bool debug= (getenv ("TAU_SHELL_DEBUG") != NULL);
    if (debug)
      fprintf (stderr, "tau_shell] DLST view %d place %d size %dx%d rect %d,%d %dx%d scroll %d,%d of %dx%d, %d commands\n",
               n[0], n[1], n[2], n[3], n[4], n[5], n[6], n[7], n[10], n[11], n[8], n[9], n[16]);
    if (v != NULL) v->commands (n, (const unsigned char*) f.body.data () + 76, f.body.size () - 76);
    first_drawn ();
  }
  else if (!strcmp (f.tag, "PONG")) {
    if (f.body.size () == 4 && !memcmp (f.body.data (), "busy", 4)) {
      busy_answered ();
      return;
    }
    // ("wheel <view>" or "move <view>": see tau_view_rep)
    char what[16]; int view= 0;
    if (sscanf (std::string (f.body.begin (), f.body.end ()).c_str (), "%15s %d", what, &view) == 2) {
      tau_view_rep* v= view_canvas (view);
      if (v != NULL) v->done (what);
    }
  }
  else if (!strcmp (f.tag, "JSON")) {
    // (the kind, the part and the description, each ended by a zero: a
    // frame without the two zeros is none)
    const char* kind= (const char*) f.body.data ();
    const char* stop= kind + f.body.size ();
    const char* z1= (const char*) memchr (kind, 0, f.body.size ());
    if (z1 == NULL) return;
    const char* part= z1 + 1;
    const char* z2= (const char*) memchr (part, 0, (size_t) (stop - part));
    if (z2 == NULL) return;
    const char* js= z2 + 1;
    json desc= json_parse (js, f.body.size () - (size_t) (js - kind));
    // TAU_SHELL_DEBUG: what the core says, as it comes
    static bool debug= (getenv ("TAU_SHELL_DEBUG") != NULL);
    if (debug)
      fprintf (stderr, "tau_shell] %s %s %.*s\n", kind, part,
               (int) std::min ((size_t) 1500, f.body.size () - (size_t) (js - kind)), js);
    handle_message (kind, part, desc);
  }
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

// The core ended. Quitting (with the menu, or when the window was closed)
// it ends well, and so does this program; otherwise the user is told, and
// may start Tau again. A core which is wrong (another version) is not used.
static std::string shell_path; // (this program, to start it again)

static void
core_ended (int status, bool known) {
  std::string why;
  {
    std::lock_guard<std::mutex> g (frames_lock);
    why= core_wrong;
  }
  if (why != "") {
    if (core_pid > 0 && hello_seen) {
      // A core which spoke as it should and then went wrong may have
      // documents which are not saved: it is asked to end (it saves them
      // aside first) and only killed if it does not
      kill (core_pid, SIGTERM);
      for (int i= 0; i < 1000 && waitpid (core_pid, NULL, WNOHANG) == 0; i++)
        usleep (10000);
    }
    if (core_pid > 0 && waitpid (core_pid, NULL, WNOHANG) == 0) {
      kill (core_pid, SIGKILL); waitpid (core_pid, NULL, 0); }
    std::string text= "The core of Tau (" + std::string (getenv ("TAU_CORE") == NULL?
      "tau_core": getenv ("TAU_CORE")) + ") cannot be used: " + why + ".";
    cerr << "tau_shell] " << text.c_str () << LF;
    SDL_ShowSimpleMessageBox (SDL_MESSAGEBOX_ERROR, "Tau", text.c_str (), NULL);
    shell_exit (1);
  }
  if (known && WIFEXITED (status) && WEXITSTATUS (status) == 0) {
    cout << "tau_shell] the core stopped" << LF;
    shell_exit (0);
  }
  // (3: asked to end by a signal, it saved the documents aside first)
  bool asked= known && WIFEXITED (status) && WEXITSTATUS (status) == 3;
  std::string how= !known? std::string ("for a reason which is not known"):
    asked? std::string ("it was asked to end"):
    WIFSIGNALED (status)? "on the signal " + std::to_string (WTERMSIG (status)):
    "with the status " + std::to_string (WEXITSTATUS (status));
  std::string text= asked?
    "The core of Tau was asked to end.\n\n"
    "The documents which were not saved were saved aside: those with a "
    "name are proposed when they are opened again, those without one are "
    "opened again at the next start.":
    "The core of Tau stopped unexpectedly (" + how + ").\n\n"
    "The documents which were auto-saved are proposed when they are opened "
    "again; what was changed since may be lost.";
  cerr << "tau_shell] the core stopped " << how.c_str () << LF;
  const SDL_MessageBoxButtonData buttons[]= {
    { SDL_MESSAGEBOX_BUTTON_ESCAPEKEY_DEFAULT, 0, "Quit" },
    { SDL_MESSAGEBOX_BUTTON_RETURNKEY_DEFAULT, 1, "Start again" } };
  SDL_MessageBoxData box;
  SDL_zero (box);
  box.flags= SDL_MESSAGEBOX_ERROR;
  box.title= "Tau";
  box.message= text.c_str ();
  box.numbuttons= 2;
  box.buttons= buttons;
  int chosen= 0;
  if (SDL_ShowMessageBox (&box, &chosen) && chosen == 1 &&
      shell_path != "" && shell_argv != NULL) {
    // (the descriptors of this program are closed in the new one: its
    // ends of the pipes are, the windows go with the program)
    // (and so are the others: the new program has its own)
    for (int fd= 3; fd < 1024; fd++) fcntl (fd, F_SETFD, FD_CLOEXEC);
    execv (shell_path.c_str (), shell_argv);
    cerr << "tau_shell] cannot start again" << LF;
  }
  shell_exit (1);
}

// the core is still running, or it ended: with how
static bool
core_alive (int& status, bool& known) {
  known= false;
  if (core_pid <= 0) return false;
  pid_t r= waitpid (core_pid, &status, WNOHANG);
  if (r == core_pid) { known= true; core_pid= 0; return false; }
  return r == 0;
}

static void
shell_turn () {
  // the delayed commands of the Scheme of the shell (the scripts of the
  // tests, gui_test_start), which the server runs in TeXmacs
  exec_pending_commands ();
  busy_check ();
  footer_budget ();
  if (focus_pending) {
    tau_view_rep* v= current_view ();
    if (v == NULL) focus_pending= false;
    else if (v->win != NULL) {
      focus_pending= false;
      send_keyboard_focus (widget (v), true);
    }
  }
  std::deque<core_frame> got;
  bool gone;
  frame_woken= false;
  {
    std::lock_guard<std::mutex> g (frames_lock);
    got.swap (put_aside);
    for (core_frame& f : frames) got.push_back (std::move (f));
    frames.clear ();
    queued_bytes= 0;
    frames_drained.notify_all ();
    gone= core_gone;
  }
  for (core_frame& f : got) handle_frame (f);
  if (!got.empty ()) needs_update ();
  bool wrong;
  {
    std::lock_guard<std::mutex> g (frames_lock);
    wrong= (core_wrong != "");
  }
  if (is_nil (the_window)) return;
  int status= 0; bool known= false;
  // (the process is looked at too: a program which the core started may
  // keep its pipe open after it, with an older core)
  bool alive= core_alive (status, known);
  if (wrong) core_ended (status, known);
  else if (gone || !alive) {
    if (alive) {
      // the pipe is closed: the process ends, or is about to
      for (int i= 0; i < 100 && core_alive (status, known); i++) usleep (10000);
    }
    core_ended (status, known);
  }
}

// The window is closed: the core is asked to quit, which it does after a
// question when documents are not saved; this program ends with it
// A core which does not answer is asked whether to wait for it: quitting
// then ends it as it is.
class quit_command_rep: public command_rep {
public:
  void apply () {
    if (core_is_gone () || core_in < 0) shell_exit (0);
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
        if (core_pid > 0) { kill (core_pid, SIGKILL); waitpid (core_pid, NULL, 0); }
        shell_exit (0);
      }
      return;
    }
    // (with a ping after it: a core which got stuck by itself, while
    // nothing was told, is seen when the window is closed again)
    core_say ("scheme (safely-quit-TeXmacs)");
  }
  void apply (object args) { (void) args; apply (); }
  tm_ostream& print (tm_ostream& out) { return out << "quit"; }
};

/******************************************************************************
* The program
******************************************************************************/

// Where things are when nothing says so: the files of TeXmacs and the
// core next to the place of this program (as the builds of misc/tau leave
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
  // what the scripts of the tests are run by (check gui-script, started by
  // gui_test_start), and where the interface of the shell is to be written
  exec_file ("$TEXMACS_PATH/progs/init-s7-kernel.scm");
  // what Vue asks of Scheme, which is in the core here
  eval ("(begin"
        " (define (lazy-initialize-force) #t)"
        " (define (menu-expand x) x)"
        " (define (kbd-system-rewrite k) k)"
        " (define (footer-environment?) #f)"
        " (define (footer-set-budget n) #t)"
        " (define (get-window-zoom-factor) 1.0)"
        " (define (wheel-capture?) #t)"
        " (define (set-message . l) #t)"
        " (define (format-get-name x) x)"
        " (define (format-get-suffixes* x) (list))"
        " (define (safely-quit-TeXmacs) (quit))"
        " (define (open-window) #t))");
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

  // The core, next to this program unless TAU_CORE says where. Both
  // programs have the same home directory: this one has made what it
  // writes there when it starts (TeXmacs set up, the fonts found) before
  // the core is started, and writes nothing there afterwards (it ends with
  // _exit, without saving its caches); the preferences are the core's.
  // (Two instances of Tau share it as two of TeXmacs do.)
  string core= get_env ("TAU_CORE");
  if (core == "") {
    string self (argv[0]);
    int i= N(self) - 1;
    while (i >= 0 && self[i] != '/') i--;
    core= (i < 0? string ("."): self (0, i)) * "/tau_core";
  }

  command quit= tm_new<quit_command_rep> ();
  the_frame= texmacs_widget (0, quit);
  dialogs= hashmap<int,widget> ();
  contents_waited= hashmap<int,widget> ();
  tooltips= hashmap<string,widget> ();
  the_view= tm_new<tau_view_rep> ();
  widget view_widget (the_view);
  the_window= plain_window_widget (the_frame, "Tau", quit);
  set_size (the_window, 1000 * PIXEL, 700 * PIXEL);
  set_scrollable (the_frame, view_widget);
  set_visibility (the_window, true);

  if (!core_start (url_system (core), argc, argv)) {
    cerr << "tau_shell] cannot start " << core << LF;
    shell_exit (1);
  }
  shell_argv= argv;
  {
    // (this program as the system knows it: argv[0] may be a name which
    // was looked up in PATH)
    char self[4096];
    self[0]= 0;
#ifdef __APPLE__
    uint32_t size= sizeof (self);
    if (_NSGetExecutablePath (self, &size) != 0) self[0]= 0;
#else
    ssize_t n= readlink ("/proc/self/exe", self, sizeof (self) - 1);
    self[n > 0? n: 0]= 0;
#endif
    char* real= realpath (self[0] != 0? self: argv[0], NULL);
    if (real != NULL) { shell_path= real; free (real); }
  }
  // the preferences which Vue reads are the core's (tau-files.scm): asked
  // at once, so that the window does not first show those of this program
  core_say ("scheme (tau-say-preferences)");
  SDL_AddTimer (150, busy_timer, NULL);
  gui_interpose (shell_turn);
  gui_start_loop ();
  if (core_in >= 0) close (core_in);
  shell_exit (0);
}

#endif // TAU_SHELL
