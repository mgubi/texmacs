/******************************************************************************
* MODULE     : throw_quiet_test.cpp
* DESCRIPTION: tm_throw keeps its reports off the terminal in a quiet
*              scope; print_throw_reports prints them (#792)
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
throw_output (const char* msg, bool& thrown) {
  // what tm_throw prints on the terminal (cout) for msg
  thrown= false;
  cout.buffer ();
  try { tm_throw (msg); }
  catch (string& s) { thrown= (s == string (msg)); }
  return cout.unbuffer ();
}

static void
test_loud () {
  // (as before: the report on the terminal)
  bool thrown;
  string out= throw_output ("throw quiet test, loud", thrown);
  CHECK (thrown);
  CHECK (occurs ("Throwing throw quiet test, loud", out));
  the_exception= ""; the_report= "";
}

static void
throw_in_scope (const char* msg) {
  try { tm_throw (msg); }
  catch (string&) {}
}

static void
test_several () {
  // all the throws of the scope are kept, in order (a root cause caught
  // and then the error which it made, e.g. "widget expected"), and are
  // printed in order by print_throw_reports
  array<string> msgs, reports;
  int dropped;
  quiet_throws_begin ();
  cout.buffer ();
  throw_in_scope ("throw quiet test, root cause");
  throw_in_scope ("throw quiet test, consequence");
  string out= cout.unbuffer ();
  quiet_throws_end (msgs, reports, dropped);
  CHECK_EQ (out, string (""));
  CHECK_EQ (N (msgs), 2);
  CHECK_EQ (dropped, 0);
  if (N (msgs) != 2) return;
  CHECK_EQ (msgs[0], string ("throw quiet test, root cause"));
  CHECK_EQ (msgs[1], string ("throw quiet test, consequence"));
  CHECK (occurs ("throw quiet test, root cause", reports[0]));
  CHECK (occurs ("throw quiet test, consequence", reports[1]));
  cout.buffer ();
  print_throw_reports (msgs, reports, dropped);
  string printed= cout.unbuffer ();
  int a= search_forwards ("Throwing throw quiet test, root cause", printed);
  int b= search_forwards ("Throwing throw quiet test, consequence", printed);
  CHECK (a >= 0 && b > a);
  CHECK_EQ (tm_throw_quiet, 0);
  the_exception= ""; the_report= "";
}

static void
test_bounded () {
  // at most quiet_throws_max reports: the first ones and the last
  array<string> msgs, reports;
  int dropped;
  int n= quiet_throws_max + 4;
  quiet_throws_begin ();
  cout.buffer ();
  for (int i= 0; i < n; i++) {
    string msg= "throw quiet test, bounded " * as_string (i);
    throw_in_scope (as_charp (msg));
  }
  string out= cout.unbuffer ();
  quiet_throws_end (msgs, reports, dropped);
  CHECK_EQ (out, string (""));
  CHECK_EQ (N (msgs), quiet_throws_max);
  CHECK_EQ (N (reports), quiet_throws_max);
  CHECK_EQ (dropped, n - quiet_throws_max);
  if (N (msgs) != quiet_throws_max) return;
  CHECK_EQ (msgs[0], string ("throw quiet test, bounded 0"));
  CHECK_EQ (msgs[quiet_throws_max - 2], "throw quiet test, bounded " *
            as_string (quiet_throws_max - 2));
  CHECK_EQ (msgs[quiet_throws_max - 1], "throw quiet test, bounded " *
            as_string (n - 1));
  CHECK (occurs ("bounded " * as_string (n - 1),
                 reports[quiet_throws_max - 1]));
  cout.buffer ();
  print_throw_reports (msgs, reports, dropped);
  string printed= cout.unbuffer ();
  CHECK (occurs (as_string (dropped) * " more errors", printed));
  CHECK_EQ (tm_throw_quiet, 0);
  the_exception= ""; the_report= "";
}

static void
test_nested () {
  // an inner scope keeps its own throws, the outer one the others
  array<string> m1, r1, m2, r2;
  int d1, d2;
  quiet_throws_begin ();
  cout.buffer ();
  throw_in_scope ("throw quiet test, outer 1");
  quiet_throws_begin ();
  throw_in_scope ("throw quiet test, inner");
  quiet_throws_end (m2, r2, d2);
  throw_in_scope ("throw quiet test, outer 2");
  string out= cout.unbuffer ();
  quiet_throws_end (m1, r1, d1);
  CHECK_EQ (out, string (""));
  CHECK_EQ (N (m2), 1);
  CHECK_EQ (N (m1), 2);
  if (N (m2) == 1) CHECK_EQ (m2[0], string ("throw quiet test, inner"));
  if (N (m1) == 2) {
    CHECK_EQ (m1[0], string ("throw quiet test, outer 1"));
    CHECK_EQ (m1[1], string ("throw quiet test, outer 2")); }
  CHECK_EQ (tm_throw_quiet, 0);
  // (and outside the scopes, tm_throw prints again)
  bool thrown;
  out= throw_output ("throw quiet test, loud again", thrown);
  CHECK (occurs ("Throwing throw quiet test, loud again", out));
  the_exception= ""; the_report= "";
}

static void
test_no_stale_report () {
  // a scope without throw keeps nothing, even after an older report:
  // that one cannot pass for the report of an error of the scope (the
  // Chez glue throws a string without tm_throw)
  bool thrown;
  throw_output ("throw quiet test, older", thrown);
  CHECK (occurs ("throw quiet test, older", the_report));
  array<string> msgs, reports;
  int dropped;
  quiet_throws_begin ();
  bool caught= false;
  try { throw string ("throw quiet test, not from tm_throw"); }
  catch (string&) { caught= true; }
  quiet_throws_end (msgs, reports, dropped);
  CHECK (caught);
  CHECK_EQ (N (msgs), 0);
  CHECK_EQ (N (reports), 0);
  CHECK_EQ (dropped, 0);
  the_exception= ""; the_report= "";
}

static void
test_quiet () {
  // the error is thrown and its report kept, but nothing is printed
  array<string> msgs, reports;
  int dropped;
  bool thrown;
  quiet_throws_begin ();
  CHECK_EQ (tm_throw_quiet, 1);
  string out= throw_output ("throw quiet test, quiet", thrown);
  quiet_throws_end (msgs, reports, dropped);
  CHECK (thrown);
  CHECK_EQ (out, string (""));
  CHECK_EQ (the_exception, string ("throw quiet test, quiet"));
  CHECK_EQ (N (msgs), 1);
  CHECK_EQ (dropped, 0);
  if (N (msgs) != 1) return;
  CHECK_EQ (msgs[0], string ("throw quiet test, quiet"));
  CHECK_EQ (reports[0], the_report);
  CHECK (occurs ("throw quiet test, quiet", reports[0]));
  // the catcher prints it when it shows the error, as tm_throw would
  cout.buffer ();
  print_throw_reports (msgs, reports, dropped);
  string printed= cout.unbuffer ();
  CHECK (occurs ("Throwing throw quiet test, quiet", printed));
  CHECK (occurs (reports[0], printed));
  the_exception= ""; the_report= "";
  CHECK_EQ (tm_throw_quiet, 0);
}

int
main () {
  RUN (test_loud);
  RUN (test_quiet);
  RUN (test_several);
  RUN (test_bounded);
  RUN (test_nested);
  RUN (test_no_stale_report);
  return test_report ();
}
