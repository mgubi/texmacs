/******************************************************************************
* MODULE     : unix_file_watch.cpp
* DESCRIPTION: the files changed on disk, told by the system: kqueue (macOS,
*              the BSDs), inotify (Linux); none elsewhere (the browser)
* COPYRIGHT  : (C) 2026  the TeXmacs team
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// (no TeXmacs object is made here: the thread of the backend may not use
// TeXmacs' allocator; see file_watch.hpp)
#include "file_watch.hpp"

// (not with the allocator of the X11 build, which replaces the global new
// and delete and is not thread safe, see fast_alloc.cpp: the thread of a
// backend allocates)
#if defined (X11TEXMACS) && !defined (NO_FAST_ALLOC)
#define TM_FILE_WATCH_NONE
#elif (defined (__APPLE__) || defined (__FreeBSD__) || defined (__NetBSD__) || \
     defined (__OpenBSD__) || defined (__DragonFly__)) && \
    !defined (__EMSCRIPTEN__)
#define TM_FILE_WATCH_KQUEUE
#elif defined (__linux__) && !defined (__ANDROID__) && !defined (__EMSCRIPTEN__)
#define TM_FILE_WATCH_INOTIFY
#endif

#if defined (TM_FILE_WATCH_KQUEUE) || defined (TM_FILE_WATCH_INOTIFY)
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>
#include <map>
#include <mutex>
#include <set>
#include <chrono>
#include <thread>
#include <vector>

static std::string
folder_of (const std::string& file) {
  size_t i= file.rfind ('/');
  if (i == std::string::npos) return ".";
  if (i == 0) return "/";
  return file.substr (0, i);
}

#endif

/******************************************************************************
* kqueue: the file itself (its writes, its removal or renaming) and its
* folder (a file put in its place, removed or renamed); a file replaced is
* watched again in its new version
******************************************************************************/

#ifdef TM_FILE_WATCH_KQUEUE
#include <sys/event.h>
#include <sys/time.h>

#ifdef O_EVTONLY
#define TM_WATCH_OPEN O_EVTONLY   // (macOS: the volume may be ejected)
#else
#define TM_WATCH_OPEN O_RDONLY
#endif

class kqueue_file_watch: public file_watch_backend {
  int kq;
  std::mutex lock;
  std::map<std::string, int> file_fd;       // file -> fd, or -1 (not there)
  std::map<std::string, std::pair<dev_t, ino_t> > file_id; // when opened
  std::map<std::string, int> folder_fd;     // folder -> fd, or -1 (gone)
  std::map<std::string, std::pair<dev_t, ino_t> > folder_id;
  std::map<std::string, int> folder_count;  // folder -> number of files
  std::map<int, std::string> fd_file;       // fd -> file
  std::map<int, std::string> fd_folder;     // fd -> folder
  int dead;                                 // folders which are gone
  bool started;

  // the thread waits again, with the time limit if a folder is gone
  void wake () {
#ifdef EVFILT_USER
    struct kevent ev;
    EV_SET (&ev, 0, EVFILT_USER, 0, NOTE_TRIGGER, 0, NULL);
    kevent (kq, &ev, 1, NULL, 0, NULL);
#endif
  }

  void arm (int fd, unsigned int flags) {
    struct kevent ev;
    EV_SET (&ev, fd, EVFILT_VNODE, EV_ADD | EV_CLEAR, flags, 0, NULL);
    kevent (kq, &ev, 1, NULL, 0, NULL);
  }

  // (with the lock) open the file again if it is another one now: replaced
  // by a rename, removed, or made again (a vnode without links)
  void rearm_file (const std::string& f) {
    auto it= file_fd.find (f);
    if (it == file_fd.end ()) return;
    struct stat st, fst;
    bool there= (stat (f.c_str (), &st) == 0);
    if (it->second >= 0 && there &&
        file_id[f] == std::make_pair (st.st_dev, st.st_ino) &&
        fstat (it->second, &fst) == 0 && fst.st_nlink > 0)
      return;
    if (it->second >= 0) {
      fd_file.erase (it->second);
      close (it->second); // (closing removes its events from the queue)
      it->second= -1;
    }
    if (!there) return;
    int fd= open (f.c_str (), TM_WATCH_OPEN | O_CLOEXEC);
    if (fd < 0) return;
    it->second= fd;
    file_id[f]= std::make_pair (st.st_dev, st.st_ino);
    fd_file[fd]= f;
    arm (fd, NOTE_WRITE | NOTE_EXTEND | NOTE_ATTRIB | NOTE_DELETE |
             NOTE_RENAME | NOTE_REVOKE);
  }

  // (with the lock) open the folder again if it is another one now, or
  // gone; true if it changed
  bool rearm_folder (const std::string& folder) {
    auto it= folder_fd.find (folder);
    if (it == folder_fd.end ()) return false;
    struct stat st;
    bool there= (stat (folder.c_str (), &st) == 0);
    if (it->second >= 0 && there &&
        folder_id[folder] == std::make_pair (st.st_dev, st.st_ino))
      return false;
    bool was_watched= (it->second >= 0);
    if (was_watched) {
      fd_folder.erase (it->second);
      close (it->second);
      it->second= -1;
      dead++;
      // (the thread may wait without a time limit: it looks for the gone
      // folders from now on; from the thread itself, harmless)
      wake ();
    }
    // (true if it went away now; a folder which stays gone is not told
    // again at each look)
    if (!there) return was_watched;
    int fd= open (folder.c_str (), TM_WATCH_OPEN | O_CLOEXEC);
    if (fd < 0) return was_watched;
    it->second= fd;
    dead--;
    folder_id[folder]= std::make_pair (st.st_dev, st.st_ino);
    fd_folder[fd]= folder;
    arm (fd, NOTE_WRITE | NOTE_DELETE | NOTE_RENAME | NOTE_REVOKE);
    return true;
  }

  // (with the lock) every watched file of a folder is told and opened
  // again if it is another one
  void tell_folder (const std::string& folder, std::vector<std::string>& told) {
    for (auto& e: file_fd)
      if (folder_of (e.first) == folder) {
        told.push_back (e.first);
        rearm_file (e.first);
      }
  }

  void run () {
    struct kevent evs[32];
    // (while a folder is gone, it is looked for every 2 s, whatever else
    // happens: a folder removed and made again, as git does on a change of
    // branch)
    auto last_look= std::chrono::steady_clock::now ();
    while (true) {
      struct timespec two= { 2, 0 };
      int n;
      {
        bool any_dead;
        { std::lock_guard<std::mutex> guard (lock); any_dead= (dead > 0); }
#ifdef EVFILT_USER
        n= kevent (kq, NULL, 0, evs, 32, any_dead? &two: NULL);
#else
        // (no way to wake it: it looks every 2 s)
        (void) any_dead;
        n= kevent (kq, NULL, 0, evs, 32, &two);
#endif
      }
      if (n < 0) {
        if (errno == EINTR) continue;
        return;
      }
      std::vector<std::string> told;
      {
        std::lock_guard<std::mutex> guard (lock);
        auto now= std::chrono::steady_clock::now ();
        if (dead > 0 && now - last_look >= std::chrono::seconds (2)) {
          last_look= now;
          std::vector<std::string> gone;
          for (auto& e: folder_fd) if (e.second < 0) gone.push_back (e.first);
          for (const std::string& folder: gone)
            if (rearm_folder (folder)) tell_folder (folder, told);
        }
        for (int i=0; i<n; i++) {
#ifdef EVFILT_USER
          if (evs[i].filter == EVFILT_USER) continue; // (woken)
#endif
          int fd= (int) evs[i].ident;
          auto f= fd_file.find (fd);
          if (f != fd_file.end ()) {
            std::string file= f->second;
            told.push_back (file);
            if (evs[i].fflags & (NOTE_DELETE | NOTE_RENAME | NOTE_REVOKE))
              rearm_file (file);
            continue;
          }
          auto d= fd_folder.find (fd);
          if (d != fd_folder.end ()) {
            // an entry of the folder changed (a new file in the place of
            // a watched one, or none), or the folder itself went away
            std::string folder= d->second;
            if (evs[i].fflags & (NOTE_DELETE | NOTE_RENAME | NOTE_REVOKE))
              rearm_folder (folder);
            tell_folder (folder, told);
          }
        }
      }
      for (const std::string& f: told) file_watch_post (f);
    }
  }

public:
  kqueue_file_watch (): kq (kqueue ()), dead (0), started (false) {
    if (kq >= 0) fcntl (kq, F_SETFD, FD_CLOEXEC);
#ifdef EVFILT_USER
    if (kq >= 0) {
      struct kevent ev;
      EV_SET (&ev, 0, EVFILT_USER, EV_ADD | EV_CLEAR, 0, 0, NULL);
      kevent (kq, &ev, 1, NULL, 0, NULL);
    }
#endif
  }
  const char* name () { return "kqueue"; }

  bool add (const std::string& f) {
    if (kq < 0) return false;
    std::string folder= folder_of (f);
    std::lock_guard<std::mutex> guard (lock);
    if (file_fd.count (f)) return true;
    if (folder_fd.count (folder)) {
      // (watched for another file: still the folder of that name? an
      // ancestor moved away takes the folder with it; the re-watch of a
      // file by Scheme, after a change it was not told, comes here)
      if (rearm_folder (folder)) {
        // (its other files are told: back, or gone)
        std::vector<std::string> told;
        tell_folder (folder, told);
        for (const std::string& g: told) file_watch_post (g);
      }
    }
    else {
      struct stat st;
      if (stat (folder.c_str (), &st) != 0) return false;
      int fd= open (folder.c_str (), TM_WATCH_OPEN | O_CLOEXEC);
      if (fd < 0) return false;
      folder_fd[folder]= fd;
      folder_id[folder]= std::make_pair (st.st_dev, st.st_ino);
      folder_count[folder]= 0;
      fd_folder[fd]= folder;
      arm (fd, NOTE_WRITE | NOTE_DELETE | NOTE_RENAME | NOTE_REVOKE);
    }
    folder_count[folder]++;
    file_fd[f]= -1;
    file_id[f]= std::make_pair ((dev_t) 0, (ino_t) 0);
    rearm_file (f);
    if (!started) {
      started= true;
      // (never joined: it lives as long as TeXmacs)
      std::thread ([this] () { run (); }).detach ();
    }
    return true;
  }

  void remove (const std::string& f) {
    std::lock_guard<std::mutex> guard (lock);
    auto it= file_fd.find (f);
    if (it == file_fd.end ()) return;
    if (it->second >= 0) {
      fd_file.erase (it->second);
      close (it->second);
    }
    file_fd.erase (it);
    file_id.erase (f);
    std::string folder= folder_of (f);
    if (--folder_count[folder] <= 0) {
      int fd= folder_fd[folder];
      if (fd >= 0) {
        fd_folder.erase (fd);
        close (fd);
      }
      else dead--;
      folder_fd.erase (folder);
      folder_id.erase (folder);
      folder_count.erase (folder);
    }
  }
};

file_watch_backend*
make_os_file_watch_backend () {
  return new kqueue_file_watch ();
}

/******************************************************************************
* inotify: the folder, whose events name the file (written in place, put in
* its place by a rename, removed)
******************************************************************************/

#elif defined (TM_FILE_WATCH_INOTIFY)
#include <limits.h>
#include <poll.h>
#include <stdlib.h>
#include <sys/inotify.h>

static std::string
name_of (const std::string& file) {
  size_t i= file.rfind ('/');
  return i == std::string::npos? file: file.substr (i + 1);
}

class inotify_file_watch: public file_watch_backend {
  int fd;
  int waker[2];   // a pipe: the thread waits again (a folder now gone)
  std::mutex lock;
  std::map<std::string, int> folder_wd;          // folder -> watch, -1: gone
  // watch -> folders (two names of one folder, through a link, share it)
  std::map<int, std::set<std::string> > wd_folders;
  // folder -> name in it -> the watched files it is (the file itself, and a
  // link to it from another folder: its target is watched in its folder)
  std::map<std::string, std::map<std::string, std::set<std::string> > > names;
  std::map<std::string, std::vector<std::string> > file_places; // file -> folder/name
  int dead;
  bool started;

  static const uint32_t mask=
    IN_MODIFY | IN_ATTRIB | IN_CLOSE_WRITE | IN_MOVED_FROM | IN_MOVED_TO |
    IN_CREATE | IN_DELETE | IN_DELETE_SELF | IN_MOVE_SELF;

  // (with the lock) watch a folder, or look for it again (also a folder
  // already watched: the watch of the folder now of that name, which may
  // be another one, an ancestor having moved); true if watched
  bool watch_folder (const std::string& folder) {
    int wd= inotify_add_watch (fd, folder.c_str (), mask);
    auto it= folder_wd.find (folder);
    if (wd < 0) {
      // (gone, too many watches, no notifications); a folder watched for
      // other files is gone now: its old watch, which followed it
      // elsewhere, is dropped for this name, and the name looked for
      if (it != folder_wd.end () && it->second >= 0) {
        int old= it->second;
        auto fs= wd_folders.find (old);
        if (fs != wd_folders.end ()) {
          fs->second.erase (folder);
          if (fs->second.empty ()) {
            inotify_rm_watch (fd, old);
            wd_folders.erase (fs);
          }
        }
        it->second= -1;
        dead++;
        wake ();
      }
      return false;
    }
    if (it != folder_wd.end ()) {
      if (it->second < 0) dead--;
      else if (it->second != wd) {
        // (the old folder of that name is no longer watched for it)
        auto fs= wd_folders.find (it->second);
        if (fs != wd_folders.end ()) {
          fs->second.erase (folder);
          if (fs->second.empty ()) {
            inotify_rm_watch (fd, it->second);
            wd_folders.erase (fs);
          }
        }
      }
    }
    folder_wd[folder]= wd;
    wd_folders[wd].insert (folder);
    return true;
  }

  void wake () {
    if (waker[1] >= 0) {
      char c= 0;
      ssize_t r= write (waker[1], &c, 1);
      (void) r; // (full: the thread will wake anyway)
    }
  }

  // (with the lock) the folders of a watch are gone: looked for every 2 s
  void lose_folder (int wd) {
    auto w= wd_folders.find (wd);
    if (w == wd_folders.end ()) return;
    std::set<std::string> folders= w->second;
    wd_folders.erase (w);
    for (const std::string& folder: folders) {
      auto it= folder_wd.find (folder);
      if (it != folder_wd.end () && it->second == wd) {
        it->second= -1;
        dead++;
      }
    }
  }

  void tell_folder (const std::string& folder, std::vector<std::string>& told) {
    auto it= names.find (folder);
    if (it == names.end ()) return;
    for (auto& e: it->second)
      for (const std::string& f: e.second) told.push_back (f);
  }

  void tell_all (std::vector<std::string>& told) {
    for (auto& e: file_places) told.push_back (e.first);
  }

  void run () {
    alignas (struct inotify_event) char buf[16384];
    auto last_look= std::chrono::steady_clock::now ();
    while (true) {
      int timeout;
      { std::lock_guard<std::mutex> guard (lock); timeout= (dead > 0? 2000: -1); }
      struct pollfd pw[2];
      pw[0].fd= fd; pw[0].events= POLLIN; pw[0].revents= 0;
      pw[1].fd= waker[0]; pw[1].events= POLLIN; pw[1].revents= 0;
      int r= poll (pw, waker[0] >= 0? 2: 1, timeout);
      if (r < 0) {
        if (errno == EINTR) continue;
        return;
      }
      if (waker[0] >= 0 && (pw[1].revents & POLLIN)) {
        char drain[64];
        while (read (waker[0], drain, sizeof (drain)) > 0) {}
      }
      struct pollfd& p= pw[0];
      std::vector<std::string> told;
      {
        // (a folder which was gone: made again? every 2 s, whatever else
        // happens)
        std::lock_guard<std::mutex> guard (lock);
        auto now= std::chrono::steady_clock::now ();
        if (dead > 0 && now - last_look >= std::chrono::seconds (2)) {
          last_look= now;
          std::vector<std::string> gone;
          for (auto& e: folder_wd) if (e.second < 0) gone.push_back (e.first);
          for (const std::string& folder: gone)
            if (watch_folder (folder)) tell_folder (folder, told);
        }
      }
      if (r > 0 && (p.revents & POLLIN)) {
        ssize_t len= read (fd, buf, sizeof (buf));
        if (len <= 0) {
          // (the names of the look above are told all the same)
          for (const std::string& f: told) file_watch_post (f);
          if (len < 0 && (errno == EINTR || errno == EAGAIN)) continue;
          return;
        }
        std::lock_guard<std::mutex> guard (lock);
        for (char* q= buf; q < buf + len; ) {
          struct inotify_event* ev= (struct inotify_event*) q;
          q += sizeof (struct inotify_event) + ev->len;
          if (ev->mask & IN_Q_OVERFLOW) {
            // (events were lost: every file; its watch descriptor is -1)
            tell_all (told);
            continue;
          }
          auto w= wd_folders.find (ev->wd);
          if (w == wd_folders.end ()) continue;
          std::set<std::string> folders= w->second;
          if (ev->mask & (IN_DELETE_SELF | IN_MOVE_SELF | IN_IGNORED)) {
            // the folder itself went away; moved, its watch would follow
            // it elsewhere: dropped, and the name looked for again
            for (const std::string& folder: folders) tell_folder (folder, told);
            if (ev->mask & IN_MOVE_SELF) inotify_rm_watch (fd, ev->wd);
            if (ev->mask & (IN_MOVE_SELF | IN_IGNORED)) lose_folder (ev->wd);
            continue;
          }
          if (ev->len == 0) continue;
          for (const std::string& folder: folders) {
            auto it= names.find (folder);
            if (it == names.end ()) continue;
            auto n= it->second.find (std::string (ev->name));
            if (n != it->second.end ())
              for (const std::string& f: n->second) told.push_back (f);
          }
        }
      }
      for (const std::string& f: told) file_watch_post (f);
    }
  }

  // (with the lock) watch @f under the name @name of @folder
  bool add_place (const std::string& f, const std::string& folder,
                  const std::string& name) {
    auto known= folder_wd.find (folder);
    bool was_known= (known != folder_wd.end ());
    int old_wd= was_known? known->second: -1;
    if (!watch_folder (folder) && !folder_wd.count (folder)) return false;
    if (was_known && old_wd != folder_wd[folder]) {
      // (back, replaced by another folder of that name, or just gone, as
      // kqueue's rearm_folder: its other files are told, before @f is
      // added to them)
      std::vector<std::string> told;
      tell_folder (folder, told);
      for (const std::string& g: told) file_watch_post (g);
    }
    names[folder][name].insert (f);
    file_places[f].push_back (folder + "\n" + name);
    return true;
  }

public:
  inotify_file_watch (): fd (inotify_init1 (IN_CLOEXEC | IN_NONBLOCK)),
                         dead (0), started (false) {
    waker[0]= waker[1]= -1;
    if (fd >= 0 && pipe (waker) == 0) {
      for (int i=0; i<2; i++) {
        fcntl (waker[i], F_SETFL, fcntl (waker[i], F_GETFL) | O_NONBLOCK);
        fcntl (waker[i], F_SETFD, FD_CLOEXEC);
      }
    }
    else waker[0]= waker[1]= -1;
  }
  const char* name () { return "inotify"; }

  bool add (const std::string& f) {
    if (fd < 0) return false;
    std::lock_guard<std::mutex> guard (lock);
    if (file_places.count (f)) return true;
    if (!add_place (f, folder_of (f), name_of (f))) return false;
    // a link: its target, in its own folder, too
    char real[PATH_MAX];
    if (realpath (f.c_str (), real) != NULL) {
      std::string r (real);
      if (r != f) add_place (f, folder_of (r), name_of (r));
    }
    if (!started) {
      started= true;
      std::thread ([this] () { run (); }).detach ();
    }
    return true;
  }

  void remove (const std::string& f) {
    std::lock_guard<std::mutex> guard (lock);
    auto it= file_places.find (f);
    if (it == file_places.end ()) return;
    for (const std::string& place: it->second) {
      size_t i= place.find ('\n');
      std::string folder= place.substr (0, i), name= place.substr (i + 1);
      auto fo= names.find (folder);
      if (fo == names.end ()) continue;
      auto n= fo->second.find (name);
      if (n != fo->second.end ()) {
        n->second.erase (f);
        if (n->second.empty ()) fo->second.erase (n);
      }
      if (!fo->second.empty ()) continue;
      names.erase (fo);
      auto w= folder_wd.find (folder);
      if (w != folder_wd.end ()) {
        if (w->second >= 0) {
          auto fs= wd_folders.find (w->second);
          if (fs != wd_folders.end ()) {
            fs->second.erase (folder);
            // (the watch is shared by another name of the folder: kept)
            if (fs->second.empty ()) {
              inotify_rm_watch (fd, w->second);
              wd_folders.erase (fs);
            }
          }
        }
        else dead--;
        folder_wd.erase (w);
      }
    }
    file_places.erase (it);
  }
};

file_watch_backend*
make_os_file_watch_backend () {
  return new inotify_file_watch ();
}

/******************************************************************************
* None (the browser, the other systems): Scheme polls
******************************************************************************/

#else

file_watch_backend*
make_os_file_watch_backend () {
  return NULL;
}

#endif
