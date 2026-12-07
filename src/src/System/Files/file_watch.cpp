/******************************************************************************
* MODULE     : file_watch.cpp
* DESCRIPTION: being told by the system when files change on disk
* COPYRIGHT  : (C) 2026  the TeXmacs team
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "file_watch.hpp"
#include "file.hpp"
#include "scheme.hpp"
#include <atomic>
#include <map>
#include <mutex>
#include <set>

/******************************************************************************
* What the backends post (any thread): std types only
******************************************************************************/

// (made once and never freed: the threads of the backends may still post
// while the process exits, after the static objects are destroyed)
static std::mutex&            posted_lock= *new std::mutex ();
static std::set<std::string>& posted= *new std::set<std::string> ();
static std::atomic<bool>      wake_pending (false);
static std::atomic<void (*) ()> wakeup_hook (NULL);

void
file_watch_post (const std::string& file) {
  {
    std::lock_guard<std::mutex> guard (posted_lock);
    posted.insert (file);
  }
  // one wakeup until the main thread has dispatched
  void (*wake) ()= wakeup_hook.load ();
  if (wake != NULL && !wake_pending.exchange (true))
    wake ();
}

void
set_file_watch_wakeup (void (*wake) ()) {
  wakeup_hook= wake;
}

/******************************************************************************
* The main thread
******************************************************************************/

static bool                       backend_made= false;
static file_watch_backend*        backend= NULL;
static std::map<std::string, int> watched; // system name -> number of watches
static bool                       notify_queued= false;

static file_watch_backend*
get_backend () {
  if (!backend_made) {
    backend_made= true;
    backend= make_os_file_watch_backend ();
  }
  return backend;
}

static std::string
system_name (url u) {
  // (the name Scheme gives as url->system, to which it compares them)
  c_string cs (as_system_string (u));
  return std::string ((char*) cs);
}

bool
file_watch (url u) {
  file_watch_backend* b= get_backend ();
  // (a local file only: one named file://... is looked at by the timer)
  if (b == NULL || !is_rooted (u, "default")) return false;
  std::string f= system_name (u);
  auto it= watched.find (f);
  if (it != watched.end ()) { it->second++; return true; }
  if (!b->add (f)) return false;
  watched[f]= 1;
  return true;
}

void
file_unwatch (url u) {
  if (backend == NULL) return;
  std::string f= system_name (u);
  auto it= watched.find (f);
  if (it == watched.end ()) return;
  if (--(it->second) > 0) return;
  watched.erase (it);
  backend->remove (f);
}

array<string>
file_watch_drain () {
  std::set<std::string> l;
  {
    std::lock_guard<std::mutex> guard (posted_lock);
    l.swap (posted);
  }
  notify_queued= false;
  array<string> r;
  for (const std::string& f: l)
    // (a file which is no longer watched, a post which came late)
    if (watched.find (f) != watched.end ())
      r << string (f.c_str ());
  return r;
}

string
file_watch_backend_name () {
  file_watch_backend* b= get_backend ();
  return b == NULL? string ("none"): string (b->name ());
}

bool
file_watch_available () {
  return get_backend () != NULL && wakeup_hook.load () != NULL;
}

void
file_watch_dispatch () {
  // on the main thread, woken by the GUI: Scheme takes the names among the
  // delayed commands, where it may change buffers safely
  wake_pending= false;
  if (notify_queued) return;
  {
    std::lock_guard<std::mutex> guard (posted_lock);
    if (posted.empty ()) return;
  }
  notify_queued= true;
  exec_delayed (scheme_cmd ("(file-watch-notify)"));
}
