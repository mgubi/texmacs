/******************************************************************************
* MODULE     : file_watch_test.cpp
* DESCRIPTION: tests of the watch of the files by the system (file_watch.hpp)
* COPYRIGHT  : (C) 2026  the TeXmacs team
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// The backend of the system (kqueue on macOS, inotify on Linux,
// ReadDirectoryChangesW on Windows) tells, from its thread, the changes of
// the watched files: written in place, replaced by a rename (as editors and
// git save), removed, written again. The GUI is woken by the hook, once
// until it dispatches.

#include "tm_test.hpp"
#include "file_watch.hpp"
#include "file.hpp"
#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <thread>
#ifdef OS_MINGW
#include <windows.h>
#include <direct.h>
#else
#include <sys/stat.h>
#include <unistd.h>
#endif

static std::atomic<int> wakeups (0);
static void count_wakeup () { wakeups++; }

static string folder;

static string
in_folder (string name) {
#ifdef OS_MINGW
  return folder * "\\" * name;
#else
  return folder * "/" * name;
#endif
}

static void
write_file (string name, const char* text) {
  c_string p (in_folder (name));
  FILE* f= fopen ((char*) p, "w");
  if (f == NULL) return;
  fputs (text, f);
  fclose (f);
}

static bool
told_within (string name, int ms) {
  // the file is told within @ms milliseconds
  for (int t= 0; t <= ms; t += 20) {
    array<string> l= file_watch_drain ();
    for (int i= 0; i < N(l); i++)
      if (l[i] == in_folder (name)) return true;
    std::this_thread::sleep_for (std::chrono::milliseconds (20));
  }
  return false;
}

static bool
make_folder () {
  // (a new folder each time: folder is set to "" to make another)
  if (N(folder) > 0) return true;
#ifdef OS_MINGW
  const char* tmp= getenv ("TEMP");
  if (tmp == NULL) return false;
  string d= string (tmp) * "\\tm-file-watch-" * as_string ((int) GetCurrentProcessId ());
  if (_mkdir ((char*) c_string (d)) != 0) return false;
  folder= d;
  return true;
#else
  const char* tmp= getenv ("TMPDIR");
  string templ= string (tmp != NULL? tmp: "/tmp");
  if (N(templ) > 0 && templ[N(templ)-1] == '/') templ= templ (0, N(templ)-1);
  templ << "/tm-file-watch-XXXXXX";
  c_string ct (templ);
  char* r= mkdtemp ((char*) ct);
  if (r == NULL) return false;
  // (the name of the system: macOS gives /private/var for /var)
  char real[4096];
  if (realpath (r, real) == NULL) return false;
  folder= string (real);
  return true;
#endif
}

void
test_backend () {
  string b= file_watch_backend_name ();
#if defined (__APPLE__)
  CHECK_EQ (b, string ("kqueue"));
#elif defined (__linux__)
  CHECK_EQ (b, string ("inotify"));
#elif defined (OS_MINGW)
  CHECK_EQ (b, string ("win32"));
#endif
}

void
test_changes () {
  if (file_watch_backend_name () == "none") SKIP ("no watch on this system");
  if (!make_folder ()) SKIP ("no temporary folder");
  set_file_watch_wakeup (count_wakeup);
  write_file ("a.tm", "one");
  write_file ("b.tm", "other");
  CHECK (file_watch (url_system (in_folder ("a.tm"))));
  CHECK (file_watch (url_system (in_folder ("b.tm"))));
  file_watch_drain ();
  wakeups= 0;
  // written in place
  write_file ("a.tm", "two");
  CHECK (told_within ("a.tm", 3000));
  CHECK (wakeups >= 1);
  // replaced by a rename
  write_file ("a.tm.tmp", "three");
  CHECK (rename ((char*) c_string (in_folder ("a.tm.tmp")),
                 (char*) c_string (in_folder ("a.tm"))) == 0);
  CHECK (told_within ("a.tm", 3000));
  // the new file is watched in turn
  std::this_thread::sleep_for (std::chrono::milliseconds (100));
  file_watch_drain ();
  write_file ("a.tm", "four");
  CHECK (told_within ("a.tm", 3000));
  // removed, then made again
  CHECK (remove ((char*) c_string (in_folder ("a.tm"))) == 0);
  CHECK (told_within ("a.tm", 3000));
  write_file ("a.tm", "five");
  CHECK (told_within ("a.tm", 3000));
  // another file of the folder, not watched: not told
  file_watch_drain ();
  write_file ("c.tm", "not watched");
  CHECK (!told_within ("c.tm", 300));
  // no longer watched: not told; the other file of the folder still is
  file_unwatch (url_system (in_folder ("a.tm")));
  write_file ("a.tm", "six");
  CHECK (!told_within ("a.tm", 300));
  write_file ("b.tm", "other two");
  CHECK (told_within ("b.tm", 3000));
  file_unwatch (url_system (in_folder ("b.tm")));
#if !defined (OS_MINGW)
  // the folder removed and made again (as git does on a change of branch):
  // told, and the new folder watched (within the 2 s of the backend)
  CHECK (file_watch (url_system (in_folder ("a.tm"))));
  remove ((char*) c_string (in_folder ("a.tm")));
  remove ((char*) c_string (in_folder ("b.tm")));
  remove ((char*) c_string (in_folder ("c.tm")));
  file_watch_drain ();
  CHECK (rmdir ((char*) c_string (folder)) == 0);
  CHECK (told_within ("a.tm", 3000));
  // (told once: not again at each look for the folder while it is gone)
  std::this_thread::sleep_for (std::chrono::milliseconds (300));
  file_watch_drain ();
  CHECK (!told_within ("a.tm", 4500));
  CHECK (mkdir ((char*) c_string (folder), 0700) == 0);
  std::this_thread::sleep_for (std::chrono::milliseconds (2500));
  file_watch_drain ();
  write_file ("a.tm", "seven");
  CHECK (told_within ("a.tm", 3000));
  file_unwatch (url_system (in_folder ("a.tm")));
#endif
  set_file_watch_wakeup (NULL);
  remove ((char*) c_string (in_folder ("a.tm")));
  remove ((char*) c_string (in_folder ("b.tm")));
  remove ((char*) c_string (in_folder ("c.tm")));
#ifdef OS_MINGW
  _rmdir ((char*) c_string (folder));
#else
  rmdir ((char*) c_string (folder));
#endif
}

// an ancestor of the folder of two watched files moved away, and the same
// path made again: the files watched again (as Scheme does after a change
// it was not told) are told, though their folder was known (#1037)
void
test_ancestor_moved () {
#ifdef OS_MINGW
  SKIP ("the folder handles of Windows: checked every 10 s");
#else
  if (file_watch_backend_name () == "none") SKIP ("no watch on this system");
  folder= "";
  if (!make_folder ()) SKIP ("no temporary folder");
  string top= folder;
  string p= top * "/P", d= p * "/D";
  CHECK (mkdir ((char*) c_string (p), 0700) == 0);
  CHECK (mkdir ((char*) c_string (d), 0700) == 0);
  folder= d;
  write_file ("a.tm", "one");
  write_file ("b.tm", "other");
  CHECK (file_watch (url_system (in_folder ("a.tm"))));
  CHECK (file_watch (url_system (in_folder ("b.tm"))));
  string old= top * "/P.old";
  CHECK (rename ((char*) c_string (p), (char*) c_string (old)) == 0);
  std::this_thread::sleep_for (std::chrono::milliseconds (200));
  // (the re-watch of one file renews the watch of the folder; here while
  // the folder is gone: it is then looked for, and found when made again)
  file_unwatch (url_system (in_folder ("a.tm")));
  file_watch (url_system (in_folder ("a.tm")));
  CHECK (mkdir ((char*) c_string (p), 0700) == 0);
  CHECK (mkdir ((char*) c_string (d), 0700) == 0);
  std::this_thread::sleep_for (std::chrono::milliseconds (3000));
  file_watch_drain ();
  write_file ("a.tm.tmp", "two");
  CHECK (rename ((char*) c_string (in_folder ("a.tm.tmp")),
                 (char*) c_string (in_folder ("a.tm"))) == 0);
  CHECK (told_within ("a.tm", 3000));
  file_watch_drain ();
  write_file ("b.tm", "other two");
  CHECK (told_within ("b.tm", 3000));
  file_unwatch (url_system (in_folder ("a.tm")));
  file_unwatch (url_system (in_folder ("b.tm")));
  remove ((char*) c_string (in_folder ("a.tm")));
  remove ((char*) c_string (in_folder ("b.tm")));
  rmdir ((char*) c_string (d));
  rmdir ((char*) c_string (p));
  remove ((char*) c_string (old * "/D/a.tm"));
  remove ((char*) c_string (old * "/D/b.tm"));
  rmdir ((char*) c_string (old * "/D"));
  rmdir ((char*) c_string (old));
  rmdir ((char*) c_string (top));
  folder= "";
#endif
}

void
test_not_watchable () {
  if (file_watch_backend_name () == "none") SKIP ("no watch on this system");
  // a file in a folder which does not exist
  CHECK (!file_watch (url_system ("/no/such/folder/x.tm")));
  // nothing to drain for it
  CHECK_EQ (N(file_watch_drain ()), 0);
}

int
main () {
  RUN (test_backend);
  RUN (test_changes);
  RUN (test_ancestor_moved);
  RUN (test_not_watchable);
  return test_report ();
}
