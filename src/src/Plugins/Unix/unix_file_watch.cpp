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

#if (defined (__APPLE__) || defined (__FreeBSD__) || defined (__NetBSD__) || \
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
  std::map<std::string, ino_t> file_ino;    // file -> its inode when opened
  std::map<std::string, int> folder_fd;     // folder -> fd
  std::map<std::string, int> folder_count;  // folder -> number of files
  std::map<int, std::string> fd_file;       // fd -> file
  std::map<int, std::string> fd_folder;     // fd -> folder
  bool started;

  void arm (int fd, unsigned int flags) {
    struct kevent ev;
    EV_SET (&ev, fd, EVFILT_VNODE, EV_ADD | EV_CLEAR, flags, 0, NULL);
    kevent (kq, &ev, 1, NULL, 0, NULL);
  }

  // (with the lock) open the file again if it is another one now
  void rearm_file (const std::string& f) {
    auto it= file_fd.find (f);
    if (it == file_fd.end ()) return;
    struct stat st;
    bool there= (stat (f.c_str (), &st) == 0);
    if (it->second >= 0 && there && file_ino[f] == st.st_ino) return;
    if (it->second >= 0) {
      fd_file.erase (it->second);
      close (it->second); // (closing removes its events from the queue)
      it->second= -1;
    }
    if (!there) return;
    int fd= open (f.c_str (), TM_WATCH_OPEN | O_CLOEXEC);
    if (fd < 0) return;
    it->second= fd;
    file_ino[f]= st.st_ino;
    fd_file[fd]= f;
    arm (fd, NOTE_WRITE | NOTE_EXTEND | NOTE_ATTRIB | NOTE_DELETE |
             NOTE_RENAME | NOTE_REVOKE);
  }

  void run () {
    struct kevent evs[32];
    while (true) {
      int n= kevent (kq, NULL, 0, evs, 32, NULL);
      if (n < 0) {
        if (errno == EINTR) continue;
        return;
      }
      std::vector<std::string> told;
      {
        std::lock_guard<std::mutex> guard (lock);
        for (int i=0; i<n; i++) {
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
            // an entry of the folder changed: each watched file in it is
            // looked at again (a new file in its place, or none)
            std::string folder= d->second;
            for (auto& e: file_fd)
              if (folder_of (e.first) == folder) {
                told.push_back (e.first);
                rearm_file (e.first);
              }
          }
        }
      }
      for (const std::string& f: told) file_watch_post (f);
    }
  }

public:
  kqueue_file_watch (): kq (kqueue ()), started (false) {
    if (kq >= 0) fcntl (kq, F_SETFD, FD_CLOEXEC);
  }
  const char* name () { return "kqueue"; }

  bool add (const std::string& f) {
    if (kq < 0) return false;
    std::string folder= folder_of (f);
    std::lock_guard<std::mutex> guard (lock);
    if (file_fd.count (f)) return true;
    if (!folder_fd.count (folder)) {
      int fd= open (folder.c_str (), TM_WATCH_OPEN | O_CLOEXEC);
      if (fd < 0) return false;
      folder_fd[folder]= fd;
      folder_count[folder]= 0;
      fd_folder[fd]= folder;
      arm (fd, NOTE_WRITE | NOTE_DELETE | NOTE_RENAME | NOTE_REVOKE);
    }
    folder_count[folder]++;
    file_fd[f]= -1;
    file_ino[f]= 0;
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
    file_ino.erase (f);
    std::string folder= folder_of (f);
    if (--folder_count[folder] <= 0) {
      int fd= folder_fd[folder];
      fd_folder.erase (fd);
      close (fd);
      folder_fd.erase (folder);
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
#include <poll.h>
#include <sys/inotify.h>

static std::string
name_of (const std::string& file) {
  size_t i= file.rfind ('/');
  return i == std::string::npos? file: file.substr (i + 1);
}

class inotify_file_watch: public file_watch_backend {
  int fd;
  int stop[2];
  std::mutex lock;
  std::map<std::string, int> folder_wd;          // folder -> watch
  std::map<int, std::string> wd_folder;          // watch -> folder
  std::map<std::string, std::set<std::string> > folder_files; // -> names
  bool started;

  void run () {
    alignas (struct inotify_event) char buf[16384];
    while (true) {
      struct pollfd p[2];
      p[0].fd= fd; p[0].events= POLLIN; p[0].revents= 0;
      p[1].fd= stop[0]; p[1].events= POLLIN; p[1].revents= 0;
      int r= poll (p, 2, -1);
      if (r < 0) {
        if (errno == EINTR) continue;
        return;
      }
      if (p[1].revents) return;
      if (!(p[0].revents & POLLIN)) continue;
      ssize_t len= read (fd, buf, sizeof (buf));
      if (len <= 0) {
        if (len < 0 && (errno == EINTR || errno == EAGAIN)) continue;
        return;
      }
      std::vector<std::string> told;
      {
        std::lock_guard<std::mutex> guard (lock);
        for (char* q= buf; q < buf + len; ) {
          struct inotify_event* ev= (struct inotify_event*) q;
          q += sizeof (struct inotify_event) + ev->len;
          auto w= wd_folder.find (ev->wd);
          if (w == wd_folder.end ()) continue;
          const std::string& folder= w->second;
          std::set<std::string>& names= folder_files[folder];
          if (ev->mask & (IN_DELETE_SELF | IN_MOVE_SELF | IN_Q_OVERFLOW |
                          IN_IGNORED)) {
            // the folder itself went away (or events were lost)
            for (const std::string& n: names)
              told.push_back (folder == "/"? "/" + n: folder + "/" + n);
            continue;
          }
          if (ev->len == 0) continue;
          std::string n (ev->name);
          if (names.count (n))
            told.push_back (folder == "/"? "/" + n: folder + "/" + n);
        }
      }
      for (const std::string& f: told) file_watch_post (f);
    }
  }

public:
  inotify_file_watch (): fd (inotify_init1 (IN_CLOEXEC | IN_NONBLOCK)),
                         started (false) {
    stop[0]= stop[1]= -1;
    if (fd >= 0 && pipe (stop) != 0) { close (fd); fd= -1; }
  }
  const char* name () { return "inotify"; }

  bool add (const std::string& f) {
    if (fd < 0) return false;
    std::string folder= folder_of (f);
    std::lock_guard<std::mutex> guard (lock);
    if (!folder_wd.count (folder)) {
      int wd= inotify_add_watch (fd, folder.c_str (),
                                 IN_MODIFY | IN_ATTRIB | IN_CLOSE_WRITE |
                                 IN_MOVED_FROM | IN_MOVED_TO | IN_CREATE |
                                 IN_DELETE | IN_DELETE_SELF | IN_MOVE_SELF);
      if (wd < 0) return false; // (too many watches, a file system without)
      folder_wd[folder]= wd;
      wd_folder[wd]= folder;
    }
    folder_files[folder].insert (name_of (f));
    if (!started) {
      started= true;
      std::thread ([this] () { run (); }).detach ();
    }
    return true;
  }

  void remove (const std::string& f) {
    std::string folder= folder_of (f);
    std::lock_guard<std::mutex> guard (lock);
    auto it= folder_files.find (folder);
    if (it == folder_files.end ()) return;
    it->second.erase (name_of (f));
    if (!it->second.empty ()) return;
    folder_files.erase (it);
    auto w= folder_wd.find (folder);
    if (w != folder_wd.end ()) {
      inotify_rm_watch (fd, w->second);
      wd_folder.erase (w->second);
      folder_wd.erase (w);
    }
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
