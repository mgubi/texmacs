/******************************************************************************
* MODULE     : throw_quiet_test.cpp
* DESCRIPTION: tm_throw keeps its reports off the terminal in a quiet
*              scope, quiet_errput what Scheme writes to the error port;
*              print_throw_reports prints them (#792)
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
  array<string> msgs, reports, lines;
  int dropped;
  quiet_throws_begin ();
  cout.buffer ();
  throw_in_scope ("throw quiet test, root cause");
  throw_in_scope ("throw quiet test, consequence");
  string out= cout.unbuffer ();
  quiet_throws_end (msgs, reports, lines, dropped);
  CHECK_EQ (out, string (""));
  CHECK_EQ (N (msgs), 2);
  CHECK_EQ (dropped, 0);
  if (N (msgs) != 2) return;
  CHECK_EQ (msgs[0], string ("throw quiet test, root cause"));
  CHECK_EQ (msgs[1], string ("throw quiet test, consequence"));
  CHECK (occurs ("throw quiet test, root cause", reports[0]));
  CHECK (occurs ("throw quiet test, consequence", reports[1]));
  cout.buffer ();
  print_throw_reports (msgs, reports, lines, dropped);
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
  array<string> msgs, reports, lines;
  int dropped;
  int n= quiet_throws_max + 4;
  quiet_throws_begin ();
  cout.buffer ();
  for (int i= 0; i < n; i++) {
    string msg= "throw quiet test, bounded " * as_string (i);
    throw_in_scope (as_charp (msg));
  }
  string out= cout.unbuffer ();
  quiet_throws_end (msgs, reports, lines, dropped);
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
  print_throw_reports (msgs, reports, lines, dropped);
  string printed= cout.unbuffer ();
  CHECK (occurs (as_string (dropped) * " more errors", printed));
  CHECK_EQ (tm_throw_quiet, 0);
  the_exception= ""; the_report= "";
}

static void
test_nested () {
  // an inner scope keeps its own throws, the outer one the others
  array<string> m1, r1, l1, m2, r2, l2;
  int d1, d2;
  quiet_throws_begin ();
  cout.buffer ();
  throw_in_scope ("throw quiet test, outer 1");
  quiet_throws_begin ();
  throw_in_scope ("throw quiet test, inner");
  quiet_throws_end (m2, r2, l2, d2);
  throw_in_scope ("throw quiet test, outer 2");
  string out= cout.unbuffer ();
  quiet_throws_end (m1, r1, l1, d1);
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
  array<string> msgs, reports, lines;
  int dropped;
  quiet_throws_begin ();
  bool caught= false;
  try { throw string ("throw quiet test, not from tm_throw"); }
  catch (string&) { caught= true; }
  quiet_throws_end (msgs, reports, lines, dropped);
  CHECK (caught);
  CHECK_EQ (N (msgs), 0);
  CHECK_EQ (N (reports), 0);
  CHECK_EQ (dropped, 0);
  the_exception= ""; the_report= "";
}

static void
test_quiet () {
  // the error is thrown and its report kept, but nothing is printed
  array<string> msgs, reports, lines;
  int dropped;
  bool thrown;
  quiet_throws_begin ();
  CHECK_EQ (tm_throw_quiet, 1);
  string out= throw_output ("throw quiet test, quiet", thrown);
  quiet_throws_end (msgs, reports, lines, dropped);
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
  print_throw_reports (msgs, reports, lines, dropped);
  string printed= cout.unbuffer ();
  CHECK (occurs ("Throwing throw quiet test, quiet", printed));
  CHECK (occurs (reports[0], printed));
  the_exception= ""; the_report= "";
  CHECK_EQ (tm_throw_quiet, 0);
}

static void
test_errput () {
  // what Scheme writes to the error port (tm-errput, the "Error: ..." of
  // the s7 calls) is kept with the throws, in order, and printed with them
  array<string> msgs, reports, lines;
  int dropped;
  quiet_throws_begin ();
  cout.buffer (); cerr.buffer ();
  quiet_errput ("throw quiet test, Guile error line\n");
  quiet_errput ("throw quiet test, Error line\n");
  throw_in_scope ("throw quiet test, widget expected");
  quiet_errput ("throw quiet test, after\n");
  string out= cout.unbuffer (), err= cerr.unbuffer ();
  quiet_throws_end (msgs, reports, lines, dropped);
  CHECK_EQ (out, string (""));
  CHECK_EQ (err, string (""));
  CHECK_EQ (N (msgs), 1);
  CHECK_EQ (N (lines), 2);
  if (N (lines) != 2) return;
  CHECK_EQ (lines[0], string ("throw quiet test, Guile error line\n"
                              "throw quiet test, Error line\n"));
  CHECK_EQ (lines[1], string ("throw quiet test, after\n"));
  // (printed to the error port, before and after the report of the throw)
  cout.buffer (); cerr.buffer ();
  print_throw_reports (msgs, reports, lines, dropped);
  out= cout.unbuffer (); err= cerr.unbuffer ();
  CHECK (occurs ("Throwing throw quiet test, widget expected", out));
  CHECK_EQ (err, lines[0] * lines[1]);
  // a scope without anything keeps one empty line
  quiet_throws_begin ();
  quiet_throws_end (msgs, reports, lines, dropped);
  CHECK_EQ (N (msgs), 0);
  CHECK_EQ (N (lines), 1);
  if (N (lines) == 1) CHECK_EQ (lines[0], string (""));
  // outside a scope, it is written at once
  cerr.buffer ();
  quiet_errput ("throw quiet test, loud line\n");
  err= cerr.unbuffer ();
  CHECK_EQ (err, string ("throw quiet test, loud line\n"));
  CHECK_EQ (tm_throw_quiet, 0);
  the_exception= ""; the_report= "";
}

static void
test_errput_dropped () {
  // the text written around a throw which was not kept stays, in order,
  // before the next throw; the text is bounded by quiet_errput_max
  array<string> msgs, reports, lines;
  int dropped;
  int n= quiet_throws_max + 2;
  quiet_throws_begin ();
  cout.buffer (); cerr.buffer ();
  for (int i= 0; i < n; i++) {
    quiet_errput ("line " * as_string (i) * "\n");
    string msg= "throw quiet test, errput " * as_string (i);
    throw_in_scope (as_charp (msg));
  }
  string big (quiet_errput_max);
  for (int i= 0; i < N (big); i++) big[i]= 'x';
  quiet_errput (big);
  quiet_errput ("not kept\n");
  string out= cout.unbuffer (), err= cerr.unbuffer ();
  quiet_throws_end (msgs, reports, lines, dropped);
  CHECK_EQ (out, string (""));
  CHECK_EQ (err, string (""));
  CHECK_EQ (N (msgs), quiet_throws_max);
  CHECK_EQ (N (lines), quiet_throws_max + 1);
  CHECK_EQ (dropped, n - quiet_throws_max);
  if (N (lines) != quiet_throws_max + 1) return;
  // (the last kept throw is the last one, after all the lines before it)
  string before_last= lines[quiet_throws_max - 1];
  int m= quiet_throws_max - 1;
  for (int i= m; i < n; i++)
    CHECK (occurs ("line " * as_string (i) * "\n", before_last));
  CHECK (search_forwards ("line " * as_string (m) * "\n", before_last) <
         search_forwards ("line " * as_string (n - 1) * "\n", before_last));
  // (the beginning of the big text is kept, up to the bound, then a line
  // says that the rest was not kept)
  string tail= lines[quiet_throws_max];
  CHECK (occurs ("xxxx\nTeXmacs] (more error output, not kept)\n", tail));
  CHECK (ends (tail, "TeXmacs] (more error output, not kept)\n"));
  int total= 0;
  for (int i= 0; i < N (lines); i++) total += N (lines[i]);
  CHECK (total > quiet_errput_max - 64);
  CHECK (total <= quiet_errput_max + 64);
  CHECK_EQ (tm_throw_quiet, 0);
  the_exception= ""; the_report= "";
}

static void
test_errput_bound () {
  // a text which reaches the bound exactly, without a newline: the line
  // which says that the rest was not kept is on a line of its own; and a
  // cut never splits a UTF-8 character
  array<string> msgs, reports, lines;
  int dropped;
  quiet_throws_begin ();
  cerr.buffer ();
  quiet_errput (string ('a', quiet_errput_max - 3));
  quiet_errput ("abc");
  quiet_errput ("Error: next\n");
  string err= cerr.unbuffer ();
  quiet_throws_end (msgs, reports, lines, dropped);
  CHECK_EQ (err, string (""));
  CHECK_EQ (N (lines), 1);
  if (N (lines) == 1) {
    CHECK (ends (lines[0], "aabc\nTeXmacs] (more error output, not kept)\n"));
    CHECK (!occurs ("Error: next", lines[0])); }
  // (a two-byte character across the bound: dropped whole)
  quiet_throws_begin ();
  quiet_errput (string ('a', quiet_errput_max - 1));
  quiet_errput ("\xC3\xA9z");
  quiet_throws_end (msgs, reports, lines, dropped);
  if (N (lines) == 1) {
    CHECK (!occurs ("\xC3", lines[0]));
    CHECK (ends (lines[0], "aa\nTeXmacs] (more error output, not kept)\n")); }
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
  RUN (test_errput);
  RUN (test_errput_dropped);
  RUN (test_errput_bound);
  return test_report ();
}
