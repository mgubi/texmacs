/******************************************************************************
* MODULE     : throw_quiet_test.cpp
* DESCRIPTION: tm_throw keeps its report off the terminal while
*              tm_throw_quiet is set; print_throw_report prints it (#792)
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_test.hpp"
#include "analyze.hpp"

extern string the_report;

static string
throw_output (const char* msg, bool quiet, bool& thrown) {
  // what tm_throw prints on the terminal (cout) for msg
  thrown= false;
  if (quiet) tm_throw_quiet++;
  cout.buffer ();
  try { tm_throw (msg); }
  catch (string& s) { thrown= (s == string (msg)); }
  string out= cout.unbuffer ();
  if (quiet) tm_throw_quiet--;
  return out;
}

static void
test_loud () {
  // (as before: the report on the terminal)
  bool thrown;
  string out= throw_output ("throw quiet test, loud", false, thrown);
  CHECK (thrown);
  CHECK (occurs ("Throwing throw quiet test, loud", out));
  the_exception= ""; the_report= "";
}

static void
test_quiet () {
  // the error is thrown and its report kept, but nothing is printed
  bool thrown;
  string out= throw_output ("throw quiet test, quiet", true, thrown);
  CHECK (thrown);
  CHECK_EQ (out, string (""));
  CHECK_EQ (the_exception, string ("throw quiet test, quiet"));
  CHECK (occurs ("throw quiet test, quiet", the_report));
  // the catcher prints it when it shows the error, as tm_throw would
  string report= the_report;
  cout.buffer ();
  print_throw_report (the_exception, report);
  string printed= cout.unbuffer ();
  CHECK (occurs ("Throwing throw quiet test, quiet", printed));
  CHECK (occurs (report, printed));
  the_exception= ""; the_report= "";
  CHECK_EQ (tm_throw_quiet, 0);
}

int
main () {
  RUN (test_loud);
  RUN (test_quiet);
  return test_report ();
}
