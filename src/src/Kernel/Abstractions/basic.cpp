
/******************************************************************************
* MODULE     : basic.cpp
* DESCRIPTION: fast global new and delete
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "basic.hpp"
#include "string.hpp"
#include "analyze.hpp"
#include "scheme.hpp"
#include "Freetype/tt_file.hpp"
#include "dictionary.hpp"
#include "sys_utils.hpp"
#include "convert.hpp"
#include <time.h>

/******************************************************************************
* debugging
******************************************************************************/

static long int debug_status= 0;

bool
debug (int which, bool write_flag) {
  if (write_flag) {
    debug_status= debug_status | (((long int) 1) << which);
    return 0;
  }
  else return (debug_status & (((long int) 1) << which)) > 0;
}

int
debug_off () {
  int status= debug_status;
  debug_status= 0;
  return status;
}

void
debug_on (int status) {
  debug_status= status;
}

static void
debug_set (int which, bool on) {
  if (on) debug_status= debug_status | (((long int) 1) << which);
  else debug_status= debug_status & (~(((long int) 1) << which));
}

void
debug_set (string s, bool on) {
  if (s == "auto") debug_set (DEBUG_FLAG_AUTO, on);
  else if (s == "verbose") debug_set (DEBUG_FLAG_VERBOSE, on);
  else if (s == "events") debug_set (DEBUG_FLAG_EVENTS, on);
  else if (s == "std") debug_set (DEBUG_FLAG_STD, on);
  else if (s == "io") debug_set (DEBUG_FLAG_IO, on);
  else if (s == "sockets") debug_set (DEBUG_FLAG_SOCKETS, on);
  else if (s == "gnutls") debug_set (DEBUG_FLAG_GNUTLS, on);
  else if (s == "bench") debug_set (DEBUG_FLAG_BENCH, on);
  else if (s == "history") debug_set (DEBUG_FLAG_HISTORY, on);
  else if (s == "qt") debug_set (DEBUG_FLAG_QT, on);
  else if (s == "qt-widgets") debug_set (DEBUG_FLAG_QT_WIDGETS, on);
  else if (s == "keyboard") debug_set (DEBUG_FLAG_KEYBOARD, on);
  else if (s == "packrat") debug_set (DEBUG_FLAG_PACKRAT, on);
  else if (s == "flatten") debug_set (DEBUG_FLAG_FLATTEN, on);
  else if (s == "parser") debug_set (DEBUG_FLAG_PARSER, on);
  else if (s == "correct") debug_set (DEBUG_FLAG_CORRECT, on);
  else if (s == "convert") debug_set (DEBUG_FLAG_CONVERT, on);
  else if (s == "remote") debug_set (DEBUG_FLAG_REMOTE, on);
  else if (s == "live") debug_set (DEBUG_FLAG_LIVE, on);
  else if (s == "fonts") debug_set (DEBUG_FLAG_FONTS, on);
}

static bool
debug_get (int which) {
  return (debug_status & (((long int) 1) << which)) != 0;
}

bool
debug_get (string s) {
  if (s == "auto") return debug_get (DEBUG_FLAG_AUTO);
  else if (s == "verbose") return debug_get (DEBUG_FLAG_VERBOSE);
  else if (s == "events") return debug_get (DEBUG_FLAG_EVENTS);
  else if (s == "std") return debug_get (DEBUG_FLAG_STD);
  else if (s == "io") return debug_get (DEBUG_FLAG_IO);
  else if (s == "sockets") return debug_get (DEBUG_FLAG_SOCKETS);
  else if (s == "gnutls") return debug_get (DEBUG_FLAG_GNUTLS);
  else if (s == "bench") return debug_get (DEBUG_FLAG_BENCH);
  else if (s == "history") return debug_get (DEBUG_FLAG_HISTORY);
  else if (s == "qt") return debug_get (DEBUG_FLAG_QT);
  else if (s == "qt-widgets") return debug_get (DEBUG_FLAG_QT_WIDGETS);
  else if (s == "keyboard") return debug_get (DEBUG_FLAG_KEYBOARD);
  else if (s == "packrat") return debug_get (DEBUG_FLAG_PACKRAT);
  else if (s == "flatten") return debug_get (DEBUG_FLAG_FLATTEN);
  else if (s == "correct") return debug_get (DEBUG_FLAG_CORRECT);
  else if (s == "convert") return debug_get (DEBUG_FLAG_CONVERT);
  else if (s == "remote") return debug_get (DEBUG_FLAG_REMOTE);
  else if (s == "live") return debug_get (DEBUG_FLAG_LIVE);
  else if (s == "fonts") return debug_get (DEBUG_FLAG_FONTS);
  else return false;
}

/******************************************************************************
* debugging messages
******************************************************************************/

tree debug_messages (TUPLE);
bool debug_lf_flag= false;
extern bool texmacs_started;

void
debug_message_sub (string channel, string msg) {
  if (occurs ("\n", msg)) {
    int pos= search_forwards ("\n", 0, msg);
    debug_message_sub (channel, msg (0, pos));
    debug_lf_flag= true;
    cout << "\n";
    if (pos+1 < N(msg))
      debug_message_sub (channel, msg (pos+1, N(msg)));
  }
  else {
    int n= N(debug_messages);
    if (!debug_lf_flag && n>0 && is_tuple (debug_messages[n-1], channel)) {
      tree *t= &(debug_messages[n-1][1]);
      *t= (*t)->label * msg;
      cout << msg;
    }
    else {
      debug_messages << tuple (channel, msg, "");
      debug_lf_flag= false;
      if (channel != "debug-boot") {
        cout << "TeXmacs] ";
        if (channel != "debug-automatic" &&
            channel != "boot-error")
          cout << channel << ", ";
      }
      cout << msg;
    }
  }
  cout.flush ();
}

void
debug_message (string channel, string msg) {
  debug_message_sub (channel, msg);
  if (texmacs_started && channel != "debug-widgets")
    call ("notify-debug-message", object (channel));
}

void
debug_formatted (string channel, tree msg) {
  int n= N(debug_messages);
  if (n>0 && is_tuple (debug_messages[n-1], channel)) {
    debug_messages[n-1][2]= msg;
    if (texmacs_started && channel != "debug-widgets")
      call ("notify-debug-message", object (channel));
  }
}

tree
get_debug_messages (string kind, int max_number) {
  tree m (TUPLE);
  for (int i=N(debug_messages)-1; i>=0; i--) {
    tree t= debug_messages[i];
    if (!is_func (t, TUPLE, 3) || !is_atomic (t[0])) continue;
    string s= t[0]->label;
    if (kind == "Debugging console" ||
        ends (s, "-error") ||
        ends (s, "-warning"))
      m << t;
    if (N(m) >= max_number) break;
  }
  tree r (TUPLE);
  for (int i=N(m)-1; i>=0; i--) r << m[i];
  return r;
}

void
clear_debug_messages (string channel) {
  tree r= tree (TUPLE);
  for (int i=0; i<N(debug_messages); i++)
    if (is_func (debug_messages[i], TUPLE, 3) &&
        debug_messages[i][0] != channel)
      r << debug_messages[i];
  debug_messages= r;
  debug_lf_flag = false;
}

void
clear_debug_messages () {
  debug_messages= tree (TUPLE);
  debug_lf_flag = false;
}

#ifdef USE_EXCEPTIONS
string the_exception;
string the_report;
string get_crash_report (const char* msg);

static string
crash_report_key (string msg, string report, int& frames) {
  // the message and the frames of the backtrace of a report of
  // get_crash_report (the functions and the offsets in them), without the
  // date, the system information and the status of the editor: the same
  // error at the same place. An empty stack has no frame. frames is the
  // number of frames found: 0 where the backtrace has another form or is
  // not supported (Windows, the browser), and then the key is the message
  // alone, which does not tell the places apart (#853).
  // A frame without a name (a static function on Linux, "()") or which the
  // stack trace could not parse is kept whole: its address or offset in the
  // module tells it apart, and is the same for the whole session.
  // NOTE: a copy: the strings of TeXmacs share their representation, and
  // << appends in place; with key= msg, the frames went into the message
  // too, and so into the_exception when it is the same string (the error
  // of a menu in the Cocoa port): each frame became a line of its own in
  // the console (#792)
  string key= copy (msg);
  frames= 0;
  int i= search_forwards ("Backtrace of C++ stack:", report);
  if (i < 0) return key;
  int n= N(report);
  i= search_forwards ("\n", i, report);
  while (i >= 0 && i < n && frames < 24) {
    int j= search_forwards ("\n", i + 1, report);
    if (j < 0) j= n;
    string line= report (i + 1, j);
    int a= search_forwards (" : ", line);
    if (a >= 0) {
      // the function and the offset in it: two throws in one function
      // are two places (the offset is the same for the whole session)
      string name= line (a + 3, N(line));
      if (N(name) == 0 || name == "()" || starts (name, "() ")) name= line;
      key << "\n" << name;
      frames++;
    }
    else if (occurs ("<empty, possibly corrupt>", line)) break;
    else if (N(line) > 2 && starts (line, "  ")) {
      key << "\n" << line;
      frames++;
    }
    i= j;
  }
  return key;
}

string
crash_report_key (string msg, string report) {
  int frames;
  return crash_report_key (msg, report, frames);
}

// An error which comes again (at each update of the screen, for instance)
// within throw_repeat_window seconds of its last time (at the resolution
// of time ()) prints its report on the terminal the first time only, and
// then one line at the 10th, 100th... time (#660); the_report keeps the
// full report each time, for the console. Only an error whose backtrace
// gives its place (crash_report_key): without it, two errors with the same
// message at different places would look the same, and every report is
// printed. At most throw_repeat_keys errors are remembered.
static const time_t throw_repeat_window= 10; // seconds
static const int    throw_repeat_keys  = 200;

static int
throw_count (string key) {
  // the number of the times the error came in a row (1 the first time)
  static hashmap<string,int>    seen (0);
  static hashmap<string,time_t> last (0);
  if (!seen->contains (key) && N(seen) >= throw_repeat_keys) {
    seen= hashmap<string,int> (0);
    last= hashmap<string,time_t> (0);
  }
  time_t now= time (NULL);
  int nr= seen[key] + 1;
  if (nr > 1 && now - last[key] >= throw_repeat_window) nr= 1;
  seen (key)= nr;
  last (key)= now;
  return nr;
}

int tm_throw_quiet= 0;
const int quiet_throws_max= 6;
const int quiet_errput_max= 8192;
// (the throws kept by the open quiet scopes, one after the other, with the
// text written to the error port before each of them; for each scope,
// where its throws begin, how many of them were not kept, the text written
// since its last throw, and the length of the text it kept)
static array<string> quiet_msgs, quiet_reports, quiet_lines;
static array<int> quiet_starts, quiet_dropped, quiet_chars;
static array<string> quiet_tails;

void
quiet_throws_begin () {
  quiet_starts << N (quiet_msgs);
  quiet_dropped << 0;
  quiet_tails << string ("");
  quiet_chars << 0;
  tm_throw_quiet++;
}

void
quiet_throws_end (array<string>& msgs, array<string>& reports,
                  array<string>& lines, int& dropped) {
  msgs= array<string> (); reports= array<string> ();
  lines= array<string> (); dropped= 0;
  int k= N (quiet_starts) - 1;
  if (k < 0) return;
  int start= quiet_starts[k];
  msgs   = range (quiet_msgs, start, N (quiet_msgs));
  reports= range (quiet_reports, start, N (quiet_reports));
  lines  = range (quiet_lines, start, N (quiet_lines));
  lines << quiet_tails[k];
  dropped= quiet_dropped[k];
  quiet_msgs   = range (quiet_msgs, 0, start);
  quiet_reports= range (quiet_reports, 0, start);
  quiet_lines  = range (quiet_lines, 0, start);
  quiet_starts = range (quiet_starts, 0, k);
  quiet_dropped= range (quiet_dropped, 0, k);
  quiet_tails  = range (quiet_tails, 0, k);
  quiet_chars  = range (quiet_chars, 0, k);
  tm_throw_quiet--;
}

static void
quiet_throws_keep (string msg, string report) {
  // the first quiet_throws_max - 1 throws of the scope, and the last one
  int k= N (quiet_starts) - 1;
  if (N (quiet_msgs) - quiet_starts[k] < quiet_throws_max) {
    quiet_msgs << msg;
    quiet_reports << report;
    quiet_lines << quiet_tails[k];
  }
  else {
    // (the last one kept so far is replaced: it was not the last; the text
    // written before it and after it is kept, before the new one)
    quiet_dropped[k]++;
    quiet_msgs[N (quiet_msgs) - 1]= msg;
    quiet_reports[N (quiet_reports) - 1]= report;
    quiet_lines[N (quiet_lines) - 1]=
      quiet_lines[N (quiet_lines) - 1] * quiet_tails[k];
  }
  quiet_tails[k]= string ("");
}

void
quiet_errput (string s) {
  // the text which Scheme writes to the error port (tm-errput, e.g. the
  // "Guile error: ..." of wrap-catch, and the "Error: ..." of an error
  // caught at a call from C++ to s7): in a quiet scope, it goes with the
  // reports of the throws, in order, else to the terminal at once (#792)
  if (tm_throw_quiet > 0 && N (quiet_starts) > 0) {
    int k= N (quiet_starts) - 1;
    if (quiet_chars[k] > quiet_errput_max) return;
    if (quiet_chars[k] + N (s) > quiet_errput_max) {
      // (the beginning of the text which crosses the bound is kept, then
      // a line says that the rest was not)
      // (not in the middle of a UTF-8 character; the line on a line of
      // its own, also after a text which reached the bound exactly)
      int n= quiet_errput_max - quiet_chars[k];
      while (n > 0 && n < N(s) && (((unsigned char) s[n]) & 0xC0) == 0x80) n--;
      // (an empty tail follows a report, which ends with a newline)
      string kept= quiet_tails[k] * s (0, n);
      bool lf= N (kept) == 0 || kept[N(kept) - 1] == '\n';
      s= s (0, n) * (lf? "": "\n") *
         "TeXmacs] (more error output, not kept)\n";
      quiet_chars[k]= quiet_errput_max + 1;
    }
    else quiet_chars[k] += N (s);
    // (a new string: << would append in place to a shared one)
    quiet_tails[k]= quiet_tails[k] * s;
  }
  else {
    cout.flush ();
    cerr << s;
    cerr.flush ();
  }
}

void
print_throw_report (string msg, string report) {
  int frames;
  string key= crash_report_key (msg, report, frames);
  int nr= (frames == 0? 1: throw_count (key));
  if (nr == 1) {
    cout << "Throwing " << msg << LF;
    cout << "-------------------------------------------------\n";
    cout << report << LF;
    cout << "-------------------------------------------------\n";
  }
  else {
    int p= 10;
    while (p < nr && p < 1000000000) p *= 10;
    if (nr == p)
      cout << "Throwing " << msg << " again (" << nr
           << " times, see the report above)" << LF;
  }
}

static void
print_errput (string s) {
  if (N (s) == 0) return;
  cout.flush ();
  cerr << s;
  cerr.flush ();
}

void
print_throw_reports (array<string> msgs, array<string> reports,
                     array<string> lines, int dropped) {
  // the reports kept by a quiet scope, in the order of the throws, each
  // after the text written to the error port before it (lines)
  for (int i= 0; i < N (msgs); i++) {
    if (i < N (lines)) print_errput (lines[i]);
    if (dropped > 0 && i == N (msgs) - 1 && N (msgs) > 1)
      cout << "(" << dropped << " more errors thrown before the next one, "
           << "their reports were not kept)" << LF;
    print_throw_report (msgs[i], reports[i]);
  }
  for (int i= N (msgs); i < N (lines); i++) print_errput (lines[i]);
  cout.flush ();
}

void
tm_throw (const char* msg) {
  the_exception= msg;
  the_report   = get_crash_report (msg);
  // (in a quiet scope, the report is only kept: the scope prints it with
  // print_throw_reports if it is shown, #792)
  if (tm_throw_quiet > 0 && N (quiet_starts) > 0)
    quiet_throws_keep (string (msg), the_report);
  else print_throw_report (string (msg), the_report);
  throw string (msg);
}

void
handle_exceptions () {
  if (N (the_exception) != 0) {
    formatted arg (verbatim_to_tree (the_report, false, "utf-8"));
    failed_error << "Exception, " << the_exception << arg << LF;
    the_exception= "";
    the_report   = "";
  }
}
#endif

/******************************************************************************
* miscellaneous routines
******************************************************************************/

int
new_type_identifier () {
  static int id= 0;
  id--;
  return id;
}

static int current_indent= 0;

tm_ostream&
operator << (tm_ostream& out, display_control ctrl) {
  int i;
  switch (ctrl) {
  case INDENT:
    out << "  ";
    current_indent += 2;
    break;
  case UNINDENT:
    out << "\b\b";
    current_indent -= 2;
    break;
  case HRULE:
    for (i=current_indent; i<78; i++) out << "-";
  case LF:
    out << "\n";
    for (i=0; i<current_indent; i++) out << " ";
    break;    
  }
  return out;
}

/******************************************************************************
* Various TeXmacs blends
******************************************************************************/

bool
gui_is_x () {
  // "x" here means the historical X11 look and feel, which drives a few
  // choices in the Scheme layer (the confirmation before overwriting a
  // file, for one). Vue is not it: it has native dialogs of its own, and
  // neither is Cocoa, whose save panel asks before overwriting a file.
  // Qtwk is: it uses Qt as a platform layer, but the widgets of Widkit.
#if (defined (QTTEXMACS) && !defined (QTWKTEXMACS)) || \
    defined (VUETEXMACS) || defined (AQUATEXMACS)
  return false;
#else
  return true;
#endif
}

bool
gui_is_vue () {
#ifdef VUETEXMACS
  return true;
#else
  return false;
#endif
}

bool
gui_is_qt () {
  // NOTE: the native interface of macOS implements the widgets of Qt;
  // Qtwk does not (it draws the widgets of Widkit), although it defines
  // QTTEXMACS for its platform layer
#if (defined (QTTEXMACS) && !defined (QTWKTEXMACS)) || defined (AQUATEXMACS)
  return true;
#else
  return false;
#endif
}

bool
os_win32 () {
#if defined (OS_WIN32)
  return true;
#else
  return false;
#endif
}

bool
os_mingw () {
#ifdef OS_MINGW
  return true;
#else
  return false;
#endif
}

bool
os_mingw64 () {
#ifdef OS_MINGW64
  return true;
#else
  return false;
#endif
}

bool
os_macos () {
#if defined (OS_MACOS)
  return true;
#else
  return false;
#endif
}

bool os_android () {
#if defined (OS_ANDROID)
  return true;
#else
  return false;
#endif
}

bool
use_macos_fonts () {
#ifdef OS_MACOS
  if (gui_is_qt ()) return true;
  string s= get_preference ("look and feel");
  if (s != "default" && s != "macos") return false;
  string l= get_output_language ();
  if (l == "bulgarian" || l == "russian" || l == "ukrainian") return false;
  return tt_font_exists ("LucidaGrande");
#else
  return false;
#endif
}

// The keyboard shortcuts written with the symbols of a Mac (the command
// sign...) rather than as M-x: where the fonts of the Mac are (above), and in
// the browser of a Mac (the Vue port draws the symbols from a font of
// TeXmacs, see layout_keys in vue_gui.cpp)
bool
use_macos_keys () {
#ifdef __EMSCRIPTEN__
  string s= get_preference ("look and feel");
  if (s == "default") s= default_look_and_feel ();
  return s == "macos";
#else
  return use_macos_fonts ();
#endif
}

static const char*
default_look_and_feel_impl () {
#ifdef __EMSCRIPTEN__
  // in the browser, that of the platform of the browser (web-pre.js), so
  // that the shortcuts of TeXmacs and of the browser agree (Cmd+V on a Mac)
  string web= get_env ("TEXMACS_WEB_PLATFORM");
  if (web == "macos") return "macos";
  if (web == "windows") return "windows";
  return "gnome";
#endif
  if (os_mingw () || os_win32 ()) return "windows";
  if (os_macos ()) return "macos";
  string session= get_env ("DESKTOP_SESSION");
  if (session == "") session= get_env ("XDG_CURRENT_DESKTOP");
  session= locase_all (session);
  if (occurs ("gnome", session))    return "gnome";
  if (occurs ("cinnamon", session)) return "gnome";
  if (occurs ("mate", session))     return "gnome";
  //if (occurs ("ubuntu", session))   return "unity";
  if (occurs ("kde", session))      return "kde";
  //if (occurs ("xfce", session))     return "xfce";
  //if (occurs ("lxde", session))     return "lxde";
  //return "emacs";
  return "gnome"; // default UI (much more "standard" than emacs) 
}

const char*
default_look_and_feel () {
  static const char* ret= default_look_and_feel_impl ();
  return ret;
}

#ifdef QTTEXMACS
bool qt_support_functionality (string s);
#endif

bool
support_functionality (string functionality) {
#ifdef QTTEXMACS
  return qt_support_functionality (functionality);
#endif
  return false;
}

#ifndef QTTEXMACS
void
gui_set_next_window_as_popup () {}
#endif

#if !defined (QTTEXMACS) && !defined (VUETEXMACS) && !defined (AQUATEXMACS)
void
gui_set_next_window_without_focus () {}
#endif
