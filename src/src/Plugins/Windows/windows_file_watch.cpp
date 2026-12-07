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
  std::string path;
  std::wstring final; // the name of the system when opened
  HANDLE dir;      // INVALID_HANDLE_VALUE: gone, looked for every 2 s
  OVERLAPPED ov;
  bool pending;    // a read is under way
  int failures;    // reads which failed in a row
  bool given_up;   // its reads keep failing: left to the safety net of
                   // Scheme, which looks at its files every 3 or 6 s
  int empty;       // reads which told nothing (an overflow) in a row
  ULONGLONG retry_at; // when to look for it again, while it is gone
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

  static HANDLE open_folder (const std::string& folder) {
    return CreateFileW (to_wide (folder).c_str (), FILE_LIST_DIRECTORY,
                        FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                        NULL, OPEN_EXISTING,
                        FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OVERLAPPED,
                        NULL);
  }

  // the name the system gives to an open folder ("" if it cannot)
  static std::wstring final_name (HANDLE dir) {
    WCHAR buf[MAX_PATH * 2];
    DWORD n= GetFinalPathNameByHandleW (dir, buf, MAX_PATH * 2,
                                        FILE_NAME_NORMALIZED);
    if (n == 0 || n >= MAX_PATH * 2) return std::wstring ();
    return lower (std::wstring (buf, n));
  }

  // (with the lock) the handle is still the folder it was opened as: a
  // folder renamed or moved keeps its handle, which then watches it
  // elsewhere, and tells nothing (compared with the name the system gave
  // when it was opened, so that the forms of the names do not matter)
  static bool same_folder (watched_folder* w) {
    if (w->final.empty ()) return true; // (cannot tell)
    return final_name (w->dir) == w->final;
  }

  // (with the lock) a read of the changes is under way; false if it cannot
  // be (the folder went away, or its file system does not tell)
  bool start_read (watched_folder* w) {
    if (w->closing) return false;
    if (w->pending) return true;
    if (w->dir == INVALID_HANDLE_VALUE) return false;
    ResetEvent (w->ov.hEvent);
    DWORD dummy= 0;
    if (ReadDirectoryChangesW (w->dir, w->buf, sizeof (w->buf), FALSE,
                               FILE_NOTIFY_CHANGE_FILE_NAME |
                               FILE_NOTIFY_CHANGE_LAST_WRITE |
                               FILE_NOTIFY_CHANGE_SIZE,
                               &dummy, &w->ov, NULL)) {
      w->pending= true;
      return true;
    }
    // (gone: looked for again later)
    lose (w);
    return false;
  }

  // (with the lock) the folder cannot be watched now: looked for again in
  // 2 s; after 5 failures in a row of a folder which is there (a share
  // which does not tell its changes but accepts the request), given up to
  // the safety net of Scheme
  void lose (watched_folder* w) {
    if (w->pending) {
      CancelIoEx (w->dir, &w->ov);
      DWORD n= 0;
      GetOverlappedResult (w->dir, &w->ov, &n, TRUE);
      w->pending= false;
    }
    if (w->dir != INVALID_HANDLE_VALUE) CloseHandle (w->dir);
    w->dir= INVALID_HANDLE_VALUE;
    w->retry_at= GetTickCount64 () + 2000;
    // (a folder which went away, as git does on a change of branch, is no
    // failure of its reads)
    bool there= (GetFileAttributesW (to_wide (w->path).c_str ()) !=
                 INVALID_FILE_ATTRIBUTES);
    if (there && ++w->failures >= 5) w->given_up= true;
  }

  void free_folder (watched_folder* w) {
    if (w->pending) {
      CancelIoEx (w->dir, &w->ov);
      DWORD n= 0;
      GetOverlappedResult (w->dir, &w->ov, &n, TRUE);
    }
    CloseHandle (w->ov.hEvent);
    if (w->dir != INVALID_HANDLE_VALUE) CloseHandle (w->dir);
    delete w;
  }

  void run () {
    ULONGLONG last_check= GetTickCount64 ();
    while (true) {
      std::vector<HANDLE> handles;
      std::vector<watched_folder*> which;
      std::vector<std::string> told;
      bool any_gone= false;
      {
        std::lock_guard<std::mutex> guard (lock);
        for (watched_folder* w: closing) free_folder (w);
        closing.clear ();
        ULONGLONG now= GetTickCount64 ();
        // every 10 s, whatever else happens: whether a folder was renamed
        // or moved, which tells nothing (its handle follows it)
        bool check= (now - last_check >= 10000);
        if (check) last_check= now;
        handles.push_back (wake);
        which.push_back (NULL);
        for (auto& e: folders) {
          watched_folder* w= e.second;
          if (w->given_up) continue;
          if (check && w->dir != INVALID_HANDLE_VALUE && !same_folder (w)) {
            for (auto& f: w->files) told.push_back (f.second);
            lose (w);
            w->failures= 0;
            w->given_up= false;
          }
          if (w->dir == INVALID_HANDLE_VALUE) {
            // (a folder which was gone, every 2 s: made again? its files
            // are told)
            if (now < w->retry_at) { any_gone= true; continue; }
            w->dir= open_folder (w->path);
            if (w->dir == INVALID_HANDLE_VALUE) {
              w->retry_at= now + 2000;
              any_gone= true;
              continue;
            }
            w->final= final_name (w->dir);
            for (auto& f: w->files) told.push_back (f.second);
          }
          if (!start_read (w)) { any_gone= true; continue; }
          if (handles.size () < MAXIMUM_WAIT_OBJECTS) {
            handles.push_back (w->ov.hEvent);
            which.push_back (w);
          }
        }
      }
      for (const std::string& f: told) file_watch_post (f);
      told.clear ();
      DWORD r= WaitForMultipleObjects ((DWORD) handles.size (), &handles[0],
                                       FALSE, any_gone? 2000: 10000);
      if (r == WAIT_FAILED) return;
      if (r == WAIT_TIMEOUT) continue;
      DWORD i= r - WAIT_OBJECT_0;
      if (i == 0 || i >= which.size ()) continue; // (woken: the set changed)
      {
        std::lock_guard<std::mutex> guard (lock);
        watched_folder* w= which[i];
        bool known= false;
        for (auto& e: folders) if (e.second == w) known= true;
        if (!known) continue; // (removed meanwhile: freed above, next turn)
        DWORD n= 0;
        BOOL ok= GetOverlappedResult (w->dir, &w->ov, &n, FALSE);
        // (an overflow of the buffer is no failure: every file is told)
        if (!ok && GetLastError () == ERROR_NOTIFY_ENUM_DIR) { ok= TRUE; n= 0; }
        w->pending= false;
        if (!ok || n == 0) {
          // (the buffer overflowed, or the folder went away: every file)
          for (auto& f: w->files) told.push_back (f.second);
          if (!ok) lose (w);
          // (a share may answer every read so, at once: after 3 in a row,
          // as a failure, so that it is not read again before 2 s)
          else if (++w->empty >= 3) { w->empty= 0; lose (w); }
        }
        else {
          w->failures= 0;
          w->empty= 0;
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
        if (folders.size () + 1 >= MAXIMUM_WAIT_OBJECTS)
          return false; // (the others are looked at by the timer of Scheme)
        HANDLE dir= open_folder (folder);
        if (dir == INVALID_HANDLE_VALUE) return false;
        watched_folder* w= new watched_folder ();
        w->path= folder;
        w->dir= dir;
        w->final= final_name (dir);
        ZeroMemory (&w->ov, sizeof (w->ov));
        w->ov.hEvent= CreateEventW (NULL, TRUE, FALSE, NULL);
        w->pending= false;
        w->closing= false;
        w->failures= 0;
        w->given_up= false;
        w->empty= 0;
        w->retry_at= 0;
        // (the first read now: a file system which does not tell changes,
        // as some network drives, is refused here and polled instead)
        if (!start_read (w)) {
          CloseHandle (w->ov.hEvent);
          delete w;
          return false;
        }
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
