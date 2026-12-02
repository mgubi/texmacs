
/******************************************************************************
* MODULE     : tau_call.cpp
* DESCRIPTION: The messages of the page which are not input
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* An action of a menu, the answer of a dialog, a buffer of the tabs, a file
* which was chosen...: what they ask is decided by Scheme (tau-call in
* kernel/gui/tau-turn.scm). Their arguments come as Scheme writes data and
* are read here as data, never evaluated. Also here: the contents of a
* submenu, and Scheme for the tests and for the JavaScript of the worker.
******************************************************************************/

#include "Tau/tau_core.hpp"
#include "converter.hpp"
#include "analyze.hpp"
#include <string.h>
#include <stdlib.h>

// The messages of the page which are not input (an action, a dialog, a
// buffer, a file...): their arguments come as Scheme writes data, by the
// worker or the shell (strings, numbers, #t and #f, lists of them: "(list
// ...)" or "(...)"). They are read as data here, never evaluated: what is
// not data makes the message none. What the message asks is decided by
// Scheme (tau-call in kernel/gui/tau-turn.scm).
static void
data_space (const char*& p) {
  while (*p == ' ' || *p == '\t' || *p == '\n' || *p == '\r') p++;
}

static bool data_value (const char*& p, object& v, int depth);

static bool
data_list (const char*& p, object& v, int depth) {
  // after the "(": the values up to the ")", the first of which may be the
  // name list, as (list "a" "b") is written
  array<object> a;
  data_space (p);
  if (!strncmp (p, "list", 4) && (p[4] == ' ' || p[4] == ')')) p += 4;
  while (true) {
    data_space (p);
    if (*p == ')') { p++; break; }
    if (*p == 0) return false;
    object x;
    if (!data_value (p, x, depth + 1)) return false;
    a << x;
  }
  v= as_list_object (a);
  return true;
}

static bool
data_value (const char*& p, object& v, int depth) {
  if (depth > 64) return false;
  data_space (p);
  if (*p == '(') { p++; return data_list (p, v, depth); }
  if (*p == '"') {
    string r;
    for (p++; *p != '"'; p++) {
      if (*p == 0) return false;
      if (*p == '\\') {
        p++;
        if (*p == 0) return false;
        r << (*p == 'n'? '\n': *p == 't'? '\t': *p);
      }
      else r << *p;
    }
    p++;
    v= object (r);
    return true;
  }
  if (*p == '#') {
    const char* words[]= { "#true", "#false", "#t", "#f" };
    for (int i= 0; i < 4; i++) {
      int k= strlen (words[i]);
      if (!strncmp (p, words[i], k) &&
          (p[k] == 0 || p[k] == ' ' || p[k] == ')' || p[k] == '\t' || p[k] == '\n')) {
        p += k;
        v= object (i == 0 || i == 2);
        return true;
      }
    }
    return false;
  }
  // a number, and nothing else after it
  char* end= NULL;
  double x= strtod (p, &end);
  if (end == p || x != x || x > 1e300 || x < -1e300) return false;
  if (*end != 0 && *end != ' ' && *end != ')' && *end != '\t' && *end != '\n')
    return false;
  bool whole= true;
  for (const char* q= p; q < end; q++)
    if (*q == '.' || *q == 'e' || *q == 'E') whole= false;
  v= (whole && x >= -2147483647.0 && x <= 2147483647.0)? object ((int) x): object (x);
  p= end;
  return true;
}

// the values written in args, or false when they are not data
static bool
read_data (const char* args, array<object>& a) {
  const char* p= (args == NULL? "": args);
  while (true) {
    data_space (p);
    if (*p == 0) return true;
    object v;
    if (!data_value (p, v, 0)) return false;
    a << v;
  }
}

// a message of the page with its arguments (tau_native.cpp has them read)
void
tau_call_with (string name, object args) {
  call ("tau-call", object (name), args);
  tau_turn ();
}

extern "C" {

EMSCRIPTEN_KEEPALIVE
void
tau_call (const char* name, const char* args) {
  array<object> a;
  if (!read_data (args, a)) {
    cerr << "tau: a message which is not data: " << name << " " << args << "\n";
    return;
  }
  tau_call_with (string (name), as_list_object (a));
}

// a Scheme command of the tests: the worker passes it on only when the
// page was opened with ?debug (tau-worker.js)
EMSCRIPTEN_KEEPALIVE
void
tau_scheme (const char* code) {
  exec_delayed (scheme_cmd (string (code)));
  tau_turn ();
}

// Scheme for the JavaScript of the worker (misc/wasm/javascript.js, the
// global TeXmacs of the JavaScript plugin), under the names which that
// script calls in the browser build of TeXmacs. The text of a command is
// in UTF-8: what is not ASCII goes to the encoding of TeXmacs, the rest
// stays as it is (utf8_to_cork would make symbols of "<" and ">").
static string
scheme_text (string s) {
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

// a command which the loop runs, as the delayed commands
EMSCRIPTEN_KEEPALIVE
void
vue_web_scheme (const char* cmd) {
  exec_delayed (scheme_cmd (scheme_text (string (cmd))));
}

// an expression evaluated now: its value as text (a string as it is, the
// rest as object->string writes it, an error as (error ...)). Not from
// code which TeXmacs runs. The text stays until the next call.
EMSCRIPTEN_KEEPALIVE
const char*
vue_web_scheme_eval (const char* cmd) {
  static char* last= NULL;
  string expr= "(let ((r (catch #t (lambda () (begin " *
               scheme_text (string (cmd)) *
               "\n)) (lambda args (cons 'error args)))))"
               " (if (string? r) r (object->string r)))";
  string r;
  try {
    object o= eval (expr);
    r= is_string (o) ? as_string (o) : string ("");
  }
  catch (string msg) {
    r= "(error " * scm_quote (msg) * ")";
  }
  if (last != NULL) tm_delete_array (last);
  last= as_charp (cork_to_utf8 (r));
  return last;
}

EMSCRIPTEN_KEEPALIVE
void
tau_expand (int n) {
  // the contents of a submenu, by its number
  string json= as_string (call ("tau-expand", object (n)));
  tau_post_json ("contents", as_string (n), json);
}

// What the user pastes in a view, from the clipboard of the browser
} // extern "C"
