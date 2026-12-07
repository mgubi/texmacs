/******************************************************************************
* MODULE     : windows_file_watch.cpp
* DESCRIPTION: the files changed on disk, told by Windows
*              (ReadDirectoryChangesW on the folder of each file)
* COPYRIGHT  : (C) 2026  the TeXmacs team
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// (no TeXmacs object is made here: the thread of the backend may not use
// TeXmacs' allocator; see file_watch.hpp)
#include "file_watch.hpp"
#include <windows.h>
#include <map>
#include <mutex>
#include <set>
#include <string>
#include <thread>
#include <vector>

static std::wstring
to_wide (const std::string& s) {
  int n= MultiByteToWideChar (CP_UTF8, 0, s.c_str (), (int) s.size (), NULL, 0);
  std::wstring w (n, L'\0');
  if (n > 0)
    MultiByteToWideChar (CP_UTF8, 0, s.c_str (), (int) s.size (), &w[0], n);
  return w;
}

static std::wstring
lower (std::wstring s) {
  // (the names of Windows are compared without their case)
  if (!s.empty ()) CharLowerBuffW (&s[0], (DWORD) s.size ());
  return s;
}

static size_t
last_separator (const std::string& f) {
  size_t a= f.rfind ('/'), b= f.rfind ('\\');
  if (a == std::string::npos) return b;
  if (b == std::string::npos) return a;
  return a > b? a: b;
}

struct watched_folder {
  HANDLE dir;
  OVERLAPPED ov;
  bool pending;    // a read is under way
  bool closing;    // removed: the thread cancels it and frees it
  alignas (DWORD) char buf[16384];
  std::map<std::wstring, std::string> files; // lower case name -> file
};

class windows_file_watch: public file_watch_backend {
  HANDLE wake;
  std::mutex lock;
  std::map<std::string, watched_folder*> folders;  // folder -> its watch
  std::vector<watched_folder*> closing;
  bool started;

  // (with the lock)
  void start_read (watched_folder* w) {
    if (w->pending || w->closing) return;
    ResetEvent (w->ov.hEvent);
    DWORD dummy= 0;
    if (ReadDirectoryChangesW (w->dir, w->buf, sizeof (w->buf), FALSE,
                               FILE_NOTIFY_CHANGE_FILE_NAME |
                               FILE_NOTIFY_CHANGE_LAST_WRITE |
                               FILE_NOTIFY_CHANGE_SIZE,
                               &dummy, &w->ov, NULL))
      w->pending= true;
  }

  void free_folder (watched_folder* w) {
    if (w->pending) {
      CancelIoEx (w->dir, &w->ov);
      DWORD n= 0;
      GetOverlappedResult (w->dir, &w->ov, &n, TRUE);
    }
    CloseHandle (w->ov.hEvent);
    CloseHandle (w->dir);
    delete w;
  }

  void run () {
    while (true) {
      std::vector<HANDLE> handles;
      std::vector<watched_folder*> which;
      {
        std::lock_guard<std::mutex> guard (lock);
        for (watched_folder* w: closing) free_folder (w);
        closing.clear ();
        handles.push_back (wake);
        which.push_back (NULL);
        for (auto& e: folders) {
          start_read (e.second);
          if (e.second->pending && handles.size () < MAXIMUM_WAIT_OBJECTS) {
            handles.push_back (e.second->ov.hEvent);
            which.push_back (e.second);
          }
        }
      }
      DWORD r= WaitForMultipleObjects ((DWORD) handles.size (), &handles[0],
                                       FALSE, INFINITE);
      if (r == WAIT_FAILED) return;
      DWORD i= r - WAIT_OBJECT_0;
      if (i == 0 || i >= which.size ()) continue; // (woken: the set changed)
      std::vector<std::string> told;
      {
        std::lock_guard<std::mutex> guard (lock);
        watched_folder* w= which[i];
        bool known= false;
        for (auto& e: folders) if (e.second == w) known= true;
        if (!known) continue; // (removed meanwhile: freed above, next turn)
        DWORD n= 0;
        BOOL ok= GetOverlappedResult (w->dir, &w->ov, &n, FALSE);
        w->pending= false;
        if (!ok || n == 0) {
          // (the buffer overflowed, or the folder went away: every file)
          for (auto& f: w->files) told.push_back (f.second);
        }
        else {
          char* q= w->buf;
          while (true) {
            FILE_NOTIFY_INFORMATION* info= (FILE_NOTIFY_INFORMATION*) q;
            std::wstring name (info->FileName,
                               info->FileNameLength / sizeof (WCHAR));
            auto f= w->files.find (lower (name));
            if (f != w->files.end ()) told.push_back (f->second);
            if (info->NextEntryOffset == 0) break;
            q += info->NextEntryOffset;
          }
        }
      }
      for (const std::string& f: told) file_watch_post (f);
    }
  }

public:
  windows_file_watch (): wake (CreateEventW (NULL, FALSE, FALSE, NULL)),
                         started (false) {}
  const char* name () { return "win32"; }

  bool add (const std::string& f) {
    if (wake == NULL) return false;
    size_t i= last_separator (f);
    if (i == std::string::npos) return false;
    std::string folder= f.substr (0, i == 0 || f[i-1] == ':'? i + 1: i);
    std::wstring name= lower (to_wide (f.substr (i + 1)));
    {
      std::lock_guard<std::mutex> guard (lock);
      auto it= folders.find (folder);
      if (it == folders.end ()) {
        HANDLE dir= CreateFileW (to_wide (folder).c_str (), FILE_LIST_DIRECTORY,
                                 FILE_SHARE_READ | FILE_SHARE_WRITE |
                                 FILE_SHARE_DELETE, NULL, OPEN_EXISTING,
                                 FILE_FLAG_BACKUP_SEMANTICS |
                                 FILE_FLAG_OVERLAPPED, NULL);
        if (dir == INVALID_HANDLE_VALUE) return false;
        if (folders.size () + 1 >= MAXIMUM_WAIT_OBJECTS) {
          CloseHandle (dir);
          return false; // (the others are polled by Scheme)
        }
        watched_folder* w= new watched_folder ();
        w->dir= dir;
        ZeroMemory (&w->ov, sizeof (w->ov));
        w->ov.hEvent= CreateEventW (NULL, TRUE, FALSE, NULL);
        w->pending= false;
        w->closing= false;
        it= folders.insert (std::make_pair (folder, w)).first;
      }
      it->second->files[name]= f;
    }
    if (!started) {
      started= true;
      std::thread ([this] () { run (); }).detach ();
    }
    SetEvent (wake);
    return true;
  }

  void remove (const std::string& f) {
    size_t i= last_separator (f);
    if (i == std::string::npos) return;
    std::string folder= f.substr (0, i == 0 || f[i-1] == ':'? i + 1: i);
    {
      std::lock_guard<std::mutex> guard (lock);
      auto it= folders.find (folder);
      if (it == folders.end ()) return;
      it->second->files.erase (lower (to_wide (f.substr (i + 1))));
      if (!it->second->files.empty ()) return;
      it->second->closing= true;
      closing.push_back (it->second);
      folders.erase (it);
    }
    SetEvent (wake);
  }
};

file_watch_backend*
make_os_file_watch_backend () {
  return new windows_file_watch ();
}
