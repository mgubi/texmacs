
/******************************************************************************
* MODULE     : services.hpp
* DESCRIPTION: What the lower layers of Tau ask of the application
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The layers of Tau (docs/tau-design.md, "The layers"; misc/tau/layers.txt):
* the kernel, the data, the graphics, the typesetter and the editor do not
* know the interpreter of Scheme, which is the application's. What they
* ask of it goes through these services: a function called by its name,
* now or later, a script of a document, the preferences. The application
* gives their implementation when it starts (set_services, in
* Scheme/Scheme/scheme_services.cpp); without it a service does nothing,
* says so once, and gives nothing (a preference: its value of the file of
* the preferences, or its default).
*
* The values which go to a service and come back are blackboxes: a tree, a
* string, a url, a path, a modification, an int, a double, a bool, a symbol
* (service_symbol), or a list of them (array<blackbox>). A function of the
* application given to a lower layer (a callback) is a blackbox too, which
* the lower layer keeps and gives back to apply_service.
******************************************************************************/

#ifndef SERVICES_H
#define SERVICES_H
#include "blackbox.hpp"
#include "tree.hpp"
#include "array.hpp"
#include "url.hpp"
#include "path.hpp"
#include "modification.hpp"

// a symbol, for the services which take code as data
struct service_symbol {
  string name;
  service_symbol (string n= ""): name (n) {}
};
inline bool operator == (service_symbol a, service_symbol b) {
  return a.name == b.name; }
inline tm_ostream& operator << (tm_ostream& out, service_symbol s) {
  return out << s.name; }

// the values of the services
inline blackbox service_box (blackbox b) { return b; }
inline blackbox service_box (tree t) { return close_box<tree> (t); }
inline blackbox service_box (string s) { return close_box<string> (s); }
inline blackbox service_box (const char* s) { return close_box<string> (string (s)); }
inline blackbox service_box (int i) { return close_box<int> (i); }
inline blackbox service_box (double x) { return close_box<double> (x); }
inline blackbox service_box (bool b) { return close_box<bool> (b); }
inline blackbox service_box (url u) { return close_box<url> (u); }
inline blackbox service_box (path p) { return close_box<path> (p); }
inline blackbox service_box (modification m) { return close_box<modification> (m); }
inline blackbox service_box (service_symbol s) { return close_box<service_symbol> (s); }
inline blackbox service_box (array<blackbox> l) { return close_box<array<blackbox> > (l); }

inline void service_args (array<blackbox>& a) { (void) a; }
template<typename T, typename... R> inline void
service_args (array<blackbox>& a, T x, R... rest) {
  a << service_box (x); service_args (a, rest...); }

// a list of values (to give a call as data, for instance)
template<typename... R> inline blackbox
service_list (R... l) {
  array<blackbox> a; service_args (a, l...); return service_box (a); }

// what came back: a string, a tree, a bool... (or their default)
bool   service_is_string (blackbox r);
bool   service_is_tree (blackbox r);
bool   service_is_bool (blackbox r);
bool   service_is_list (blackbox r);
string service_string (blackbox r);
tree   service_tree (blackbox r);    // a tree, or a string as a tree
bool   service_bool (blackbox r);    // false only for false (as in Scheme)
bool   service_true (blackbox r);    // the same, and false for nothing
int    service_int (blackbox r);
url    service_url (blackbox r);     // a url, or a string as a url (or none)
path   service_path (blackbox r);    // a path, or a list of numbers
array<blackbox> service_array (blackbox r);  // a list (or none)
array<string>   service_strings (blackbox r); // a list of strings

/******************************************************************************
* The services
******************************************************************************/

class services_rep {
public:
  inline virtual ~services_rep () {}
  // the function name of the application, with args, and what it gives
  virtual blackbox call (string name, array<blackbox> args) = 0;
  // the same, once the application has a moment
  virtual void call_later (string name, array<blackbox> args) = 0;
  // the value of a variable of the application
  virtual blackbox value (string name) = 0;
  // a function of the application which was given as a value (a callback)
  virtual blackbox apply (blackbox fun, array<blackbox> args) = 0;
  // a script of a document (<extern|fun|args>): fun is code, the args
  // trees; check: refused (an error tree) unless the code is secure
  virtual tree eval_script (string fun, array<tree> args, bool check) = 0;
  // whether a call (a list: a symbol and its arguments) is secure
  virtual bool is_secure (blackbox call) = 0;
  // the module of the scripts of a document ("(a b)") or a plugin, loaded
  virtual bool use_module (string s) = 0;
  // the preferences
  virtual string get_preference (string var, string def) = 0;
  virtual void set_preference (string var, string val) = 0;
  virtual void notify_preference (string var) = 0;
};

// the implementation of the application (NULL: none)
void set_services (services_rep* s);
bool has_services ();

blackbox call_service (string name, array<blackbox> args);
template<typename... R> inline blackbox
call_service (string name, R... args) {
  array<blackbox> a; service_args (a, args...); return call_service (name, a); }

void call_service_later (string name, array<blackbox> args);
template<typename... R> inline void
call_service_later (string name, R... args) {
  array<blackbox> a; service_args (a, args...); call_service_later (name, a); }

blackbox service_value (string name);
blackbox apply_service (blackbox fun, array<blackbox> args);
template<typename... R> inline blackbox
apply_service (blackbox fun, R... args) {
  array<blackbox> a; service_args (a, args...); return apply_service (fun, a); }

tree eval_script (string fun, array<tree> args, bool check);
bool is_secure (blackbox call);
bool use_module (string s);

string get_preference (string var, string def= "default");
void   set_preference (string var, string val);
void   notify_preference (string var);

#endif // SERVICES_H
