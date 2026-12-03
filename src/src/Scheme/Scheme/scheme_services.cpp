
/******************************************************************************
* MODULE     : scheme_services.cpp
* DESCRIPTION: The services of the lower layers, given by Scheme
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* What the kernel, the data, the graphics, the typesetter and the editor ask
* of the application (Kernel/Abstractions/services.hpp) is done here by
* Scheme: a service is the function of Scheme of the same name, called with
* its values (the blackboxes become objects of Scheme, and what comes back
* a blackbox again: no object leaves this file). register_scheme_services
* is called once the interpreter is there (initialize_scheme).
******************************************************************************/

#include "scheme.hpp"
#include "services.hpp"
#include "boot.hpp"

/******************************************************************************
* Values
******************************************************************************/

static object
to_object (blackbox b) {
  int t= type_box (b);
  if (t == type_helper<tree>::id) return object (open_box<tree> (b));
  if (t == type_helper<string>::id) return object (open_box<string> (b));
  if (t == type_helper<int>::id) return object (open_box<int> (b));
  if (t == type_helper<double>::id) return object (open_box<double> (b));
  if (t == type_helper<bool>::id) return object (open_box<bool> (b));
  if (t == type_helper<url>::id) return object (open_box<url> (b));
  if (t == type_helper<path>::id) return object (open_box<path> (b));
  if (t == type_helper<modification>::id)
    return object (open_box<modification> (b));
  if (t == type_helper<object>::id) return open_box<object> (b);
  if (t == type_helper<service_symbol>::id)
    return symbol_object (open_box<service_symbol> (b).name);
  if (t == type_helper<array<blackbox> >::id) {
    array<blackbox> a= open_box<array<blackbox> > (b);
    object r= null_object ();
    for (int i= N(a) - 1; i >= 0; i--) r= cons (to_object (a[i]), r);
    return r;
  }
  return object (false);
}

static blackbox
to_blackbox (object o) {
  if (is_bool (o)) return service_box (as_bool (o));
  if (is_int (o)) return service_box (as_int (o));
  if (is_double (o)) return service_box (as_double (o));
  if (is_string (o)) return service_box (as_string (o));
  if (is_symbol (o)) return service_box (service_symbol (as_symbol (o)));
  if (is_tree (o)) return service_box (as_tree (o));
  if (is_url (o)) return service_box (as_url (o));
  if (is_list (o)) {
    // (is_list: also a dotted pair, whose last cdr ends the list here)
    array<blackbox> a;
    for (; is_list (o) && !is_null (o); o= cdr (o)) a << to_blackbox (car (o));
    if (!is_null (o)) a << to_blackbox (o);
    return service_box (a);
  }
  return blackbox ();
}

static array<object>
to_objects (array<blackbox> a) {
  array<object> r;
  for (int i= 0; i < N(a); i++) r << to_object (a[i]);
  return r;
}

object
service_to_object (blackbox b) {
  return to_object (b);
}

// a function of Scheme as the value of a service (a callback)
blackbox
callback_box (object fun) {
  return close_box<object> (fun);
}

/******************************************************************************
* The services
******************************************************************************/

// (until the preferences of Scheme are there, those of the file)
static bool preferences_ok= false;

void
notify_preferences_booted () {
  preferences_ok= true;
}

class scheme_services_rep: public services_rep {
public:
  blackbox call (string name, array<blackbox> args) {
    return to_blackbox (::call (name, to_objects (args)));
  }

  void call_later (string name, array<blackbox> args) {
    // (name 'arg ...): the values are quoted, a symbol or a list is no code
    object quote= symbol_object ("quote");
    object cmd= null_object ();
    for (int i= N(args) - 1; i >= 0; i--)
      cmd= cons (list_object (quote, to_object (args[i])), cmd);
    cmd= cons (symbol_object (name), cmd);
    exec_delayed (scheme_cmd (cmd));
  }

  blackbox value (string name) {
    return to_blackbox (eval (symbol_object (name)));
  }

  blackbox apply (blackbox fun, array<blackbox> args) {
    return to_blackbox (::call (to_object (fun), to_objects (args)));
  }

  tree eval_script (string fun, array<tree> args, bool check) {
    object expr= null_object ();
    for (int i= N(args) - 1; i >= 0; i--) expr= cons (object (args[i]), expr);
    expr= cons (string_to_object (fun), expr);
    if (check && !as_bool (::call ("secure?", expr)))
      return tree (_ERROR, "insecure script");
    return content_to_tree (eval (expr));
  }

  bool is_secure (blackbox c) {
    return as_bool (::call ("secure?", to_object (c)));
  }

  bool use_module (string s) {
    bool scheme_use_module (string s); // object.cpp
    return scheme_use_module (s);
  }

  string get_preference (string var, string def) {
    if (!preferences_ok) return get_user_preference (var, def);
    string pref= as_string (::call ("get-preference", var));
    return pref == "default"? def: pref;
  }

  void set_preference (string var, string val) {
    if (!preferences_ok) set_user_preference (var, val);
    else (void) ::call ("set-preference", var, val);
  }

  void notify_preference (string var) {
    if (preferences_ok) (void) ::call ("notify-preference", var);
  }
};

void
register_scheme_services () {
  static scheme_services_rep the_scheme_services;
  set_services (&the_scheme_services);
}
