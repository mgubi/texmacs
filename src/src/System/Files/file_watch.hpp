/******************************************************************************
* MODULE     : file_watch.hpp
* DESCRIPTION: being told by the system when files change on disk
* COPYRIGHT  : (C) 2026  the TeXmacs team
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef FILE_WATCH_H
#define FILE_WATCH_H
#include "url.hpp"
#include "array.hpp"
#include <string>

/******************************************************************************
* The interface (main thread only)
*
* A file is watched by its folder as well, so that a file replaced by a new
* one (written beside it, then renamed over it, as editors and git do), or
* removed, is noticed. What changed is told as the names of the watched
* files, possibly more than once and possibly for nothing: the caller looks
* at the files (their dates and sizes) to know.
*
* The changes are seen by a thread of the backend; the GUI is woken (the
* wakeup hook, set by each GUI), and on its main thread it calls
* file_watch_dispatch, which queues the Scheme command (file-watch-notify)
* among the delayed commands. Scheme then takes the names with
* file_watch_drain. Nothing of TeXmacs (strings, trees) is made or freed on
* the thread of a backend: TeXmacs' allocator is not thread safe.
******************************************************************************/

bool          file_watch (url u);        // false: not watched (poll it)
void          file_unwatch (url u);
array<string> file_watch_drain ();       // the files changed since then
string        file_watch_backend_name (); // "kqueue", "inotify", "win32", "none"
bool          file_watch_available ();   // a backend and a GUI which wakes

/******************************************************************************
* For the GUIs
******************************************************************************/

// called on any thread when changes are waiting: wake the main loop, which
// then calls file_watch_dispatch (on its thread)
void set_file_watch_wakeup (void (*wake) ());
void file_watch_dispatch ();

/******************************************************************************
* For the backends (Plugins/<OS>), which use only std types
******************************************************************************/

class file_watch_backend {
public:
  virtual ~file_watch_backend () {}
  virtual const char* name () = 0;
  // the system name of a file, to be watched with its folder; false when
  // the system cannot watch it
  virtual bool add (const std::string& file) = 0;
  virtual void remove (const std::string& file) = 0;
};

// the backend of the system, or NULL (Plugins/<OS>/*_file_watch.cpp)
file_watch_backend* make_os_file_watch_backend ();

// a backend saw a change of the watched @file (any thread)
void file_watch_post (const std::string& file);

#endif // FILE_WATCH_H
