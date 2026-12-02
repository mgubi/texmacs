
/******************************************************************************
* MODULE     : tau_native.cpp
* DESCRIPTION: The core of Tau as a native program: its messages over pipes
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* A trial (docs/tau-design.md, "On the desktop"). In the page the core is in
* a worker and its messages are those of the worker. Built for the machine
* (misc/tau/native/Makefile) it is a process of its own, started by the
* program which has the windows (src/Tau/tau_shell_main.cpp, built by
* misc/tau/shell/Makefile), and the same messages go over two pipes:
*
* - what the other side says comes on the standard input, a line for each
*   message: its name and its arguments, the last of which may hold spaces
*   ("key 3 C-x", "mouse 3 press-left 120 80 1 0", "place 3 800 600 2 1",
*   "answer 12 \"a value\" #t", "chosen 4 /home/me/a.tm", "bar 3 0 1200":
*   where a scroll bar was dragged to). A last
*   argument which is a key, a text, a path or a name has its new lines
*   written \n, its returns \r and its backslashes twice: a line is one message, whatever
*   a file is called. A message whose numbers are not numbers, or which has
*   no name the core knows, is said on the standard error and dropped;
* - what the core says goes to the descriptor which the variable TAU_FD
*   names (the standard output is for what TeXmacs prints), in frames: four
*   letters, the length of what follows in four bytes (in the order of the
*   machine: both programs are on it), and that. "HELO" comes first, with
*   the version of these messages (TAU_PROTOCOL); "VIEW" and "JSON" are
*   text, "PANT" the numbers of a paint (16 integers: the last two how far the
*   pixels before it are moved first, for a scroll) and then its pixels,
*   "PONG" the answer to "ping", "DLST" the commands which draw what a
*   paint would have (after "gpu 1": see tau_host_dlist).
*
* A ping is answered once the messages before it were handled, and the
* views they changed drawn and sent (each handler ends with a turn). What
* a handler only puts among the delayed commands (an action of a menu, an
* answer, a command of Scheme) may not be done yet.
*
* When the other side goes (its end of a pipe is closed) the documents
* which are not saved are saved aside, as TeXmacs does at intervals (the
* files "~" which it proposes at the next start), and the core ends. So it
* does when a signal asks it to end (SIGTERM, SIGINT, SIGHUP), with the
* status 3, which is not that of quitting (0).
* Without TAU_FD nothing is said, and the core only runs what it is given.
*
* This is the host of the core (tau_host.hpp) when it is built for the
* machine; in a worker it is tau_host_web.cpp.
******************************************************************************/

#ifndef __EMSCRIPTEN__

#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#include <string>
#include <unistd.h>
#include <poll.h>
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include "Tau/tau_core.hpp"
#include "typesetter.hpp" // edit_profile_now

// the version of the messages: the shell says nothing to a core which has
// another one (tau_link.cpp)
#define TAU_PROTOCOL 3

// the messages of the other side, as the worker of the page calls them
// (tau_input.cpp, tau_call.cpp)
extern "C" {
  void tau_place (int view, int w, int h, double density, int counter);
  void tau_scroll_by (int view, int dx, int dy, int x, int y);
  void tau_bar (int view, int x, int y);
  void tau_focus (int view, int has_focus);
  void tau_key (int view, const char* key);
  void tau_text (int view, const char* text);
  void tau_mouse (int view, const char* kind, int x, int y, int mods, int age);
  void tau_expand (int n);
  void tau_scheme (const char* code);
  void tau_call (const char* name, const char* args);
  void tau_paste (int view, const char* text, const char* html);
  void tau_drop (int view, int x, int y, const char* paths);
  void tau_record (int on);
}


static int  out_fd= -2;
static bool peer_gone= false; // the other side no longer reads
static int  in_fd= 0;         // what the other side says (see the loop)

// Asked to end by a signal (see the loop)
static volatile sig_atomic_t stop_asked= 0;

// The largest frame: the other side takes none larger (tau_link.cpp)
#define TAU_FRAME_MAX ((size_t) 1 << 30)

static int
out () {
  if (out_fd == -2) {
    const char* s= getenv ("TAU_FD");
    out_fd= (s == NULL? -1: atoi (s));
    // (not for the programs which the core starts, the sessions of the
    // plugins: with it they kept the pipe open, and the other side did
    // not see the core go when it went before them)
    if (out_fd >= 0) fcntl (out_fd, F_SETFD, FD_CLOEXEC);
    unsetenv ("TAU_FD");
  }
  return peer_gone? -1: out_fd;
}

static void
write_all (const void* data, size_t n) {
  const char* p= (const char*) data;
  while (n > 0) {
    if (stop_asked) { peer_gone= true; return; }
    ssize_t r= write (out_fd, p, n);
    if (r < 0) {
      // (a signal which asks the core to end, while the other side does
      // not read: the documents are saved aside, and the core ends)
      if (errno == EINTR && !stop_asked) continue;
      // (the other side is gone: nothing more is said, and the loop ends
      // the core once the documents are saved aside)
      peer_gone= true;
      return;
    }
    p += r; n -= (size_t) r;
  }
}

static void frame (const char* tag, const void* a, size_t na,
                   const void* b= NULL, size_t nb= 0);

// what the core is, before all it says (the parts of the interface are
// said while TeXmacs starts, before the loop): the other side checks it
static void
hello () {
  static bool said= false;
  if (said) return;
  said= true;
  char text[32];
  int n= snprintf (text, sizeof (text), "%d", TAU_PROTOCOL);
  frame ("HELO", text, (size_t) n);
}

static void
frame (const char* tag, const void* a, size_t na, const void* b,
       size_t nb) {
  if (out () < 0) return;
  hello ();
  if (na + nb > TAU_FRAME_MAX) {
    fprintf (stderr, "tau_core] a frame %.4s of %zu bytes: not sent\n",
             tag, na + nb);
    return;
  }
  uint32_t len= (uint32_t) (na + nb);
  char head[8];
  memcpy (head, tag, 4);
  memcpy (head + 4, &len, 4);
  write_all (head, 8);
  if (na > 0 && !peer_gone) write_all (a, na);
  if (nb > 0 && !peer_gone) write_all (b, nb);
}

void
tau_host_view (int view, int window, const char* what) {
  char buf[256];
  int n= snprintf (buf, sizeof (buf), "%d %d %s", view, window, what);
  frame ("VIEW", buf, (size_t) n);
}

void
tau_host_json (const char* kind, const char* part, const char* json) {
  // the kind, the part and the description, each ended by a zero
  std::string s (kind);
  s.push_back ('\0'); s += part; s.push_back ('\0'); s += json;
  frame ("JSON", s.data (), s.size ());
}

void
tau_host_paint (int view, int counter, int w, int h,
                  const unsigned char* pixels,
                  int x1, int y1, int x2, int y2,
                  int ew, int eh, int sx, int sy, int cx, int cy,
                  int dx, int dy) {
  if (out () < 0 || pixels == NULL) return;
  // the rectangle which changed, its rows one after the other
  int dw= x2 - x1, dh= y2 - y1;
  if (dw <= 0 || dh <= 0) return;
  // (and how far the pixels before were moved: a scroll, protocol 3)
  int32_t nums[16]= { view, counter, w, h, x1, y1, dw, dh,
                      ew, eh, sx, sy, cx, cy, dx, dy };
  size_t bytes= (size_t) 4 * dw * dh;
  if (dw == w) {
    frame ("PANT", nums, sizeof (nums), pixels + (size_t) 4 * w * y1, bytes);
    return;
  }
  unsigned char* data= (unsigned char*) malloc (bytes);
  for (int row= 0; row < dh; row++)
    memcpy (data + (size_t) 4 * row * dw,
            pixels + (size_t) 4 * ((size_t) (y1 + row) * w + x1),
            (size_t) 4 * dw);
  frame ("PANT", nums, sizeof (nums), data, bytes);
  free (data);
}

// The commands which draw a rectangle of a view, instead of its pixels
// (the shell draws them on the GPU: "gpu 1", mupdf_record in
// mupdf_renderer.cpp): the 16 numbers of a paint, then how many commands
// (integers), bytes of glyphs and bytes of pictures follow, and these
void
tau_host_dlist (int view, int counter, int w, int h,
                  const int* ops, int nops,
                  const unsigned char* gl, int ngl,
                  const unsigned char* im, int nim,
                  int x1, int y1, int x2, int y2,
                  int ew, int eh, int sx, int sy, int cx, int cy,
                  int dx, int dy) {
  if (out () < 0) return;
  int32_t nums[19]= { view, counter, w, h, x1, y1, x2 - x1, y2 - y1,
                      ew, eh, sx, sy, cx, cy, dx, dy, nops, ngl, nim };
  std::string body ((const char*) nums, sizeof (nums));
  body.append ((const char*) ops, (size_t) 4 * nops);
  body.append ((const char*) gl, (size_t) ngl);
  body.append ((const char*) im, (size_t) nim);
  frame ("DLST", body.data (), body.size ());
}

// (what the commands draw is the shell's: all views are said as commands
// once it asks for them, "gpu 1")
bool
tau_host_records (int view) {
  (void) view;
  return true;
}

void
tau_host_turn_done () {
}

void
tau_host_forget (int view) {
  (void) view;
}

// (the core does not stop its turns: the files under it are its own)
void
tau_host_freeze () {
}

double
tau_host_now () {
  return edit_profile_now ();
}

/******************************************************************************
* What the other side says
******************************************************************************/

// the next word of a line (the rest of the line when last is true: after
// the one space which separates it, since a text may begin with spaces)
static std::string
word (const std::string& line, size_t& pos, bool last= false) {
  if (last) { if (pos < line.size () && line[pos] == ' ') pos++; }
  else while (pos < line.size () && line[pos] == ' ') pos++;
  size_t start= pos;
  if (last) pos= line.size ();
  else while (pos < line.size () && line[pos] != ' ') pos++;
  return line.substr (start, pos - start);
}

// a number; one which is not makes the message wrong (bad)
static int
num (const std::string& line, size_t& pos, bool& bad) {
  std::string w= word (line, pos);
  char* end= NULL;
  long v= strtol (w.c_str (), &end, 10);
  if (w.empty () || *end != 0 || v < -2147483647L || v > 2147483647L) bad= true;
  return (int) v;
}

static double
real (const std::string& line, size_t& pos, bool& bad) {
  std::string w= word (line, pos);
  char* end= NULL;
  double v= strtod (w.c_str (), &end);
  if (w.empty () || *end != 0 || v != v) bad= true;
  return v;
}

// (a new line in what is typed or run is written \n, a return \r, a
// backslash twice)
static std::string
unescape (const std::string& s) {
  std::string r;
  for (size_t i= 0; i < s.size (); i++)
    if (s[i] == '\\' && i + 1 < s.size ()) {
      i++;
      r.push_back (s[i] == 'n'? '\n': s[i] == 'r'? '\r': s[i]);
    }
    else r.push_back (s[i]);
  return r;
}

static void
told (const char* what, const std::string& line) {
  fprintf (stderr, "tau_core] %s: %.200s\n", what, line.c_str ());
}

static void dispatch_now (const std::string& line, void (*turn) (void));

// A message which fails is said and the next one is handled: what the
// handlers call (Scheme, the editor) may throw, and nothing caught it here,
// so the core ended at once, without saving the documents aside
static void
dispatch (const std::string& line, void (*turn) (void)) {
  try {
    dispatch_now (line, turn);
  }
  catch (...) {
    told ("a message which failed", line);
  }
}

static void
dispatch_now (const std::string& line, void (*turn) (void)) {
  size_t pos= 0;
  bool bad= false;
  std::string name= word (line, pos);
#define NUM num (line, pos, bad)
#define LAST unescape (word (line, pos, true))
#define CHECKED(call) do { if (bad) told ("a wrong message", line); else call; } while (0)
  if (name == "place") {
    int view= NUM, w= NUM, h= NUM;
    double density= real (line, pos, bad);
    int counter= NUM;
    CHECKED (tau_place (view, w, h, density, counter));
  }
  else if (name == "mouse") {
    int view= NUM;
    std::string kind= word (line, pos);
    int x= NUM, y= NUM, mods= NUM, age= NUM;
    CHECKED (tau_mouse (view, kind.c_str (), x, y, mods, age));
  }
  else if (name == "scroll") {
    int view= NUM, dx= NUM, dy= NUM, x= NUM, y= NUM;
    CHECKED (tau_scroll_by (view, dx, dy, x, y));
  }
  else if (name == "bar") {
    // (where a scroll bar was dragged to, in pixels of the document)
    int view= NUM, x= NUM, y= NUM;
    CHECKED (tau_bar (view, x, y));
  }
  else if (name == "key") {
    int view= NUM;
    std::string key= LAST;
    CHECKED (tau_key (view, key.c_str ()));
  }
  else if (name == "text") {
    int view= NUM;
    std::string text= LAST;
    CHECKED (tau_text (view, text.c_str ()));
  }
  else if (name == "focus") {
    int view= NUM, has= NUM;
    CHECKED (tau_focus (view, has));
  }
  else if (name == "expand") { int n= NUM; CHECKED (tau_expand (n)); }
  // (what is not input goes to Scheme: tau-call in kernel/gui/tau-turn.scm)
  else if (name == "invoke" || name == "close") {
    int n= NUM;
    CHECKED (tau_call_with (name.c_str (), list_object (object (n))));
  }
  // (the context menu of a view, asked from outside it: a tag of the footer)
  else if (name == "popup") {
    int n= NUM;
    CHECKED (tau_call_with ("context", list_object (object (n))));
  }
  else if (name == "scheme") tau_scheme (LAST.c_str ());
  else if (name == "answer") {
    // (the arguments as Scheme writes data: read, never evaluated)
    std::string args= LAST;
    CHECKED (tau_call ("answer", args.c_str ()));
  }
  else if (name == "chosen") {
    // (a path may hold anything, a new line too: escaped as a text is)
    int ticket= NUM;
    std::string path= LAST;
    CHECKED (tau_call_with ("chosen", list_object (object (ticket),
                                                   object (string (path.c_str ())))));
  }
  else if (name == "paste") {
    int view= NUM;
    std::string text= LAST;
    CHECKED (tau_paste (view, text.c_str (), ""));
  }
  else if (name == "drop") {
    // (images which were dropped: their paths, a line for each)
    int view= NUM, x= NUM, y= NUM;
    std::string paths= LAST;
    CHECKED (tau_drop (view, x, y, paths.c_str ()));
  }
  else if (name == "buffer") {
    std::string what= word (line, pos);
    int place= NUM;
    std::string bname= LAST;
    CHECKED (tau_call_with ("buffer",
                            list_object (object (string (what.c_str ())),
                                         object (place),
                                         object (string (bname.c_str ())))));
  }
  else if (name == "ping") {
    // (answered once all that came before it is done, as in the page)
    std::string id= word (line, pos, true);
    frame ("PONG", id.data (), id.size ());
  }
  else if (name == "gpu") {
    // (the views said as commands, which the shell draws: "DLST")
    int on= NUM;
    CHECKED (tau_record (on));
  }
  else if (name == "turn") turn ();
  else if (name != "") told ("a message the core does not know", line);
#undef NUM
#undef LAST
#undef CHECKED
}

// A line longer than this is no message (the other side is wrong): what
// came of it is dropped, until its end
#define TAU_LINE_MAX ((size_t) 256 << 20)

// the end, when the other side is gone
static void
leave (int code= 0) {
  tau_native_rescue ();
  _exit (code);
}

// Asked to end by a signal (the session which ends, kill): the documents
// are saved aside first, by the loop, once what the core does is done; a
// second signal ends it at once. It ends with 3, which the shell tells
// from quitting (0). A write to the other side which waits is broken by
// the signal (no SA_RESTART): the core does not wait for a reader which
// is no longer there.

static void
stop_on_signal (int sig) {
  (void) sig;
  if (stop_asked) _exit (3);
  stop_asked= 1;
}

void
tau_host_loop (void (*turn) (void)) {
  // A turn is made for each message (the functions above end with one)
  // and, when nothing comes, at regular intervals for the delayed commands
  // (and the animations, the pipes of the plugins...)
  std::string pending;
  bool skipping= false; // (the rest of a line which was too long)
  char buf[65536];
  // What the other side says comes on a descriptor of the core alone: the
  // standard input is then nothing (/dev/null). The programs which the core
  // starts (a plugin, TeX) had it, and what one of them read of it (a
  // question of TeX) was taken from the messages
  in_fd= fcntl (0, F_DUPFD_CLOEXEC, 3);
  if (in_fd < 0) in_fd= 0;
  else {
    int null_fd= open ("/dev/null", O_RDONLY);
    if (null_fd >= 0) { dup2 (null_fd, 0); if (null_fd != 0) close (null_fd); }
  }
  struct pollfd pfd;
  pfd.fd= in_fd; pfd.events= POLLIN;
  if (out () >= 0) hello ();
  struct sigaction sa;
  memset (&sa, 0, sizeof (sa));
  sa.sa_handler= stop_on_signal;
  sigemptyset (&sa.sa_mask);
  sa.sa_flags= 0;
  sigaction (SIGTERM, &sa, NULL);
  sigaction (SIGINT, &sa, NULL);
  sigaction (SIGHUP, &sa, NULL);
  while (true) {
    if (stop_asked) leave (3);
    if (peer_gone) leave ();
    int r= poll (&pfd, 1, 20);
    if (r < 0 && errno != EINTR) break;
    if (r <= 0) { turn (); continue; }
    ssize_t n= read (in_fd, buf, sizeof (buf));
    if (n < 0) { if (errno == EINTR) continue; break; }
    if (n == 0) {
      // the other side closed: it is gone (a last message without its new
      // line is still one)
      if (!skipping && !pending.empty ()) dispatch (pending, turn);
      break;
    }
    pending.append (buf, (size_t) n);
    size_t start= 0, nl;
    while ((nl= pending.find ('\n', start)) != std::string::npos) {
      if (!skipping) dispatch (pending.substr (start, nl - start), turn);
      skipping= false;
      start= nl + 1;
      if (stop_asked) leave (3);
      if (peer_gone) leave ();
    }
    pending.erase (0, start);
    if (pending.size () > TAU_LINE_MAX) {
      fprintf (stderr, "tau_core] a line of more than %zu bytes: dropped\n",
               TAU_LINE_MAX);
      pending.clear ();
      skipping= true;
    }
  }
  leave ();
}

#endif // !__EMSCRIPTEN__
