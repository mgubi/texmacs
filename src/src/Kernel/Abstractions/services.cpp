
/******************************************************************************
* MODULE     : services.cpp
* DESCRIPTION: What the lower layers of Tau ask of the application
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "services.hpp"
#include "boot.hpp"
#include "hashset.hpp"

static services_rep* the_services= NULL;

void set_services (services_rep* s) { the_services= s; }
bool has_services () { return the_services != NULL; }

// (a service which is asked for without an application: said once)
static void
missing (string name) {
  static hashset<string> told;
  if (told->contains (name)) return;
  told->insert (name);
  cerr << "TeXmacs] no application for the service " << name << LF;
}

blackbox
call_service (string name, array<blackbox> args) {
  if (the_services == NULL) { missing (name); return blackbox (); }
  return the_services->call (name, args);
}

void
call_service_later (string name, array<blackbox> args) {
  if (the_services == NULL) { missing (name); return; }
  the_services->call_later (name, args);
}

blackbox
service_value (string name) {
  if (the_services == NULL) { missing (name); return blackbox (); }
  return the_services->value (name);
}

blackbox
apply_service (blackbox fun, array<blackbox> args) {
  if (is_nil (fun)) return blackbox ();
  if (the_services == NULL) { missing ("callbacks"); return blackbox (); }
  return the_services->apply (fun, args);
}

tree
eval_script (string fun, array<tree> args, bool check) {
  if (the_services == NULL) {
    missing ("scripts");
    return tree (_ERROR, "no scripts");
  }
  return the_services->eval_script (fun, args, check);
}

bool
is_secure (blackbox call) {
  // (without an application nothing runs: nothing is secure)
  if (the_services == NULL) return false;
  return the_services->is_secure (call);
}

bool
use_module (string s) {
  if (the_services == NULL) { missing ("modules"); return false; }
  return the_services->use_module (s);
}

string
get_preference (string var, string def) {
  if (the_services == NULL) return get_user_preference (var, def);
  return the_services->get_preference (var, def);
}

void
set_preference (string var, string val) {
  if (the_services == NULL) set_user_preference (var, val);
  else the_services->set_preference (var, val);
}

void
notify_preference (string var) {
  if (the_services != NULL) the_services->notify_preference (var);
}

/******************************************************************************
* What came back
******************************************************************************/

bool service_is_string (blackbox r) {
  return type_box (r) == type_helper<string>::id; }
bool service_is_tree (blackbox r) {
  return type_box (r) == type_helper<tree>::id; }
bool service_is_list (blackbox r) {
  return type_box (r) == type_helper<array<blackbox> >::id; }
bool service_is_bool (blackbox r) {
  return type_box (r) == type_helper<bool>::id; }

string
service_string (blackbox r) {
  if (service_is_string (r)) return open_box<string> (r);
  if (type_box (r) == type_helper<service_symbol>::id)
    return open_box<service_symbol> (r).name;
  if (service_is_tree (r) && is_atomic (open_box<tree> (r)))
    return open_box<tree> (r)->label;
  return "";
}

tree
service_tree (blackbox r) {
  if (service_is_tree (r)) return open_box<tree> (r);
  if (service_is_string (r)) return tree (open_box<string> (r));
  return tree ("");
}

bool
service_bool (blackbox r) {
  return !service_is_bool (r) || open_box<bool> (r);
}

bool
service_true (blackbox r) {
  return !is_nil (r) && service_bool (r);
}

int
service_int (blackbox r) {
  if (type_box (r) == type_helper<int>::id) return open_box<int> (r);
  if (type_box (r) == type_helper<double>::id) return (int) open_box<double> (r);
  return 0;
}

array<blackbox>
service_array (blackbox r) {
  if (service_is_list (r)) return open_box<array<blackbox> > (r);
  return array<blackbox> ();
}

array<string>
service_strings (blackbox r) {
  array<blackbox> a= service_array (r);
  array<string> s;
  for (int i= 0; i < N(a); i++) s << service_string (a[i]);
  return s;
}

url
service_url (blackbox r) {
  if (type_box (r) == type_helper<url>::id) return open_box<url> (r);
  if (service_is_string (r)) return url_system (open_box<string> (r));
  return url_none ();
}

path
service_path (blackbox r) {
  if (type_box (r) == type_helper<path>::id) return open_box<path> (r);
  array<blackbox> a= service_array (r);
  path p;
  for (int i= N(a)-1; i >= 0; i--) p= path (service_int (a[i]), p);
  return p;
}
