/******************************************************************************
* MODULE   : windows64_system.cpp
* DESCRIPTION: Windows system functions with UTF-8 input/output instead of ANSI
* COPYRIGHT  : (C) 2024 Liza Belos
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include <initguid.h>
#include <windows.h>
#ifdef PACKAGE_VERSION
#undef PACKAGE_VERSION
#endif
#include <appmodel.h>
#include <shlobj.h>
#include <knownfolders.h>
#include <io.h>
#include <fcntl.h>
#include <process.h>
#include <dwmapi.h> 
#include <windowsx.h>
#include <string>
#include <vector>
#include <iostream>
#include <chrono>
#include <vector>

#undef FAILED

#include "config.h"
#include "windows64_system.hpp"
#include "windows64_encoding.hpp"
#include "windows64_spawn.hpp"

#ifdef USE_GUILE
#include "Scheme/Guile/guile_tm.hpp"
#ifdef SCM_HAVE_HOOKS
#include "libguile/system.h"
#endif
#endif

#ifdef QTTEXMACS
#include <QGuiApplication>
#include <QCoreApplication>
#include <QStyleHints>
#include <QWidget>
#endif

#include "analyze.hpp"
#include "tm_timer.hpp"

typedef struct texmacs_dir_t {
  HANDLE handle;
  WIN32_FIND_DATAW find_data;
  bool is_find_data_valid;
} texmacs_dir_t;

void texmacs_reset_last_error() {
  SetLastError(0);
  errno = 0;
}

int64_t texmacs_get_last_error() {
  DWORD errorMessageID = GetLastError();
  if (errorMessageID != 0 && errno != 0) {
    return errno;
  }
  if (errorMessageID != 0) {
    return errorMessageID;
  }
  return errno;
}

string texmacs_get_last_error_str() {
  string result = "";
  DWORD errorMessageID = GetLastError();
  if (errorMessageID != 0) {
    LPWSTR messageBuffer = nullptr;
    size_t size = FormatMessageW(
        FORMAT_MESSAGE_ALLOCATE_BUFFER | FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS,
        NULL, errorMessageID, MAKELANGID(LANG_NEUTRAL, SUBLANG_DEFAULT),
        (LPWSTR)&messageBuffer, 0, NULL);

    result = texmacs_wide_to_utf8(std::wstring(messageBuffer, size));
    LocalFree(messageBuffer);
  }
  if (errno != 0) {
    if (N(result) > 0) {
      result = result * " ; ";
    }
    result = result * strerror(errno);
  }
  return result;
}

void texmacs_lock_file(FILE *&file, bool nonblock) {
  int fd = _fileno(file);
  HANDLE hFile = (HANDLE)_get_osfhandle(fd);
  DWORD flags = LOCKFILE_EXCLUSIVE_LOCK;
  if (nonblock) flags |= LOCKFILE_FAIL_IMMEDIATELY;
  OVERLAPPED overlapped = { 0 };
  if (!LockFileEx(hFile, flags, 0, MAXDWORD, MAXDWORD, &overlapped)) {
    fclose(file);
    file = nullptr;
  }
}

void texmacs_unlock_file(FILE *&file) {
    int fd = _fileno(file);
    HANDLE hFile = (HANDLE)_get_osfhandle(fd);
    OVERLAPPED overlapped = { 0 };
    UnlockFileEx(hFile, 0, MAXDWORD, MAXDWORD, &overlapped);
}

bool is_running_in_msix() {
    UINT32 length = 0;
    LONG result = GetCurrentPackageFullName(&length, NULL);
    return result != APPMODEL_ERROR_NO_PACKAGE;
}

FILE* texmacs_fopen(string filename, string mode, bool lock) {
  std::wstring wide_filename = texmacs_utf8_to_wide(filename);
  std::wstring wide_mode = texmacs_utf8_to_wide(mode);
  wide_mode += L"b";
  FILE* result = _wfopen(wide_filename.c_str(), wide_mode.c_str());
  // lock the file with LockFileEx if requested
  if (result && lock) {
    texmacs_lock_file(result);
  }
  return result;
}

ssize_t texmacs_fsize(FILE *stream) {
  int fd = _fileno(stream);
  return _filelengthi64(fd);
}

ssize_t texmacs_fread(char *z, size_t n, FILE *stream) {
  return fread(z, 1, n, stream);
}

ssize_t texmacs_fwrite(const char *str, size_t size, FILE *stream) {
  if (stream == stdout || stream == stderr) {
    // a console: the text in UTF-16, which it shows whatever its code page.
    // A file or a pipe (the logs of the tests): the UTF-8 bytes as they
    // are. (Not std::wcout, which in the "C" locale cannot convert a
    // character above U+00FF, then fails and drops all the output after
    // it, #1000.)
    HANDLE h= (HANDLE) _get_osfhandle (_fileno (stream));
    DWORD mode;
    if (h != INVALID_HANDLE_VALUE && GetConsoleMode (h, &mode)) {
      fflush (stream);
      std::wstring wide_str= texmacs_utf8_to_wide (string (str, size));
      DWORD done;
      if (WriteConsoleW (h, wide_str.c_str (), (DWORD) wide_str.size (),
                         &done, NULL))
        return size;
      // the console refused the text (too long for an old console): its
      // bytes, as to a file
    }
  }
  size_t ret= fwrite(str, size, 1, stream);
  return ret < 1 ? 0 : size;
}

void texmacs_fclose(FILE *&file, bool unlock) {
  if (unlock && file) {
    texmacs_unlock_file(file);
  }
  if (file) {
    fclose(file);
    file = nullptr;
  }
}

TEXMACS_DIR texmacs_opendir(string dirname) {
  dirname = dirname * "\\*";
  texmacs_dir_t *dir = new texmacs_dir_t;
  dir->handle = FindFirstFileW(
    texmacs_utf8_to_wide(dirname).c_str(), &dir->find_data
  );
  if (dir->handle == INVALID_HANDLE_VALUE) {
    delete dir;
    return nullptr;
  }
  dir->is_find_data_valid = true;
  return dir;
}

void texmacs_closedir(TEXMACS_DIR dir) {
  FindClose(dir->handle);
  delete dir;
}

texmacs_dirent texmacs_readdir(TEXMACS_DIR dirp) {
  texmacs_dirent dirent;
  dirent.is_valid = dirp->is_find_data_valid;
  dirent.d_name = texmacs_wide_to_utf8(dirp->find_data.cFileName);
  dirp->is_find_data_valid = FindNextFileW(dirp->handle, &dirp->find_data);
  return dirent;
}

int texmacs_stat(string filename, struct_stat* buf) {
  return _wstat64(texmacs_utf8_to_wide(filename).c_str(), buf);
}

string get_local_appdata_path() {
  PWSTR path = NULL;  
  HRESULT hr = SHGetKnownFolderPath(FOLDERID_LocalAppData, KF_FLAG_CREATE, NULL, &path);  
  if (SUCCEEDED(hr)) {
    string result = texmacs_wide_to_utf8(std::wstring(path));
    CoTaskMemFree(path);
    return result;
  }
  FAILED("Could not get AppData path");
  return "";
}

bool texmacs_getenv(string var_name, string &var_value) {
  std::wstring wide_var_name = texmacs_utf8_to_wide(var_name);
  size_t required_size;
  _wgetenv_s(&required_size, nullptr, 0, wide_var_name.c_str());

  if (required_size == 0) {
    return false;
  }

  std::vector<wchar_t> value(required_size);
  _wgetenv_s(&required_size, value.data(), required_size, wide_var_name.c_str());

  var_value = texmacs_wide_to_utf8(value.data());
  return true;
}

string texmacs_short_path(string path) {
  std::wstring wide = texmacs_utf8_to_wide(path);
  DWORD n = GetShortPathNameW(wide.c_str(), nullptr, 0);
  if (n == 0) return path;
  std::vector<wchar_t> buf(n);
  DWORD m = GetShortPathNameW(wide.c_str(), buf.data(), n);
  if (m == 0 || m >= n) return path;
  return texmacs_wide_to_utf8(std::wstring(buf.data(), m));
}

bool texmacs_not_in_ansi(string s) {
  bool ascii = true;
  for (int i = 0; i < N(s); i++)
    if ((unsigned char)s[i] >= 128) ascii = false;
  if (ascii) return false;
  UINT cp = GetACP();
  // UTF-8, UTF-7 and the code pages above 50000 (ISO-2022, GB18030...) cannot
  // be asked for the default character; UTF-8 and GB18030 hold every letter
  if (cp == CP_UTF8 || cp == CP_UTF7 || cp >= 50000) return false;
  std::wstring wide = texmacs_utf8_to_wide(s);
  if (wide.empty()) return false;
  BOOL used = FALSE;
  int n = WideCharToMultiByte(CP_ACP, WC_NO_BEST_FIT_CHARS, wide.c_str(),
                              (int)wide.size(), nullptr, 0, nullptr, &used);
  if (n == 0) return true;
  return used != FALSE;
}

bool texmacs_setenv(string var_name, string new_value) {
  std::wstring wide_var_name = texmacs_utf8_to_wide(var_name);
  std::wstring wide_new_value = texmacs_utf8_to_wide(new_value);
  return _wputenv_s(wide_var_name.c_str(), wide_new_value.c_str()) == 0;
}

bool texmacs_putenv(string variable) {
  std::wstring wide_variable = texmacs_utf8_to_wide(variable);
  return _wputenv(wide_variable.c_str()) == 0;
}

bool texmacs_mkdir(string dirname, int mode) {
  return CreateDirectoryW(
    texmacs_utf8_to_wide(dirname).c_str(), 
    nullptr
  ) != 0;
}

bool texmacs_rmdir(string dirname) {
  return RemoveDirectoryW(texmacs_utf8_to_wide(dirname).c_str()) != 0;
}

bool texmacs_rename(string oldname, string newname) {
  // Mimic Linux rename: atomic + overwrite existing destination.
  return MoveFileExW(
    texmacs_utf8_to_wide(oldname).c_str(),
    texmacs_utf8_to_wide(newname).c_str(),
    MOVEFILE_REPLACE_EXISTING|MOVEFILE_WRITE_THROUGH
  ) != 0;
}

bool texmacs_chmod(string filename, int mode) {
  return _wchmod(texmacs_utf8_to_wide(filename).c_str(), mode) == 0;
}

bool texmacs_remove(string filename) {
  return _wremove(texmacs_utf8_to_wide(filename).c_str()) == 0;
}


#ifdef SCM_HAVE_HOOKS
int texmacs_guile_stat(const char *path, guile_stat_t *buf) {
  std::wstring wide_path = texmacs_utf8_to_wide(path);
  int result = _wstat64(wide_path.c_str(), buf);
  return result;
}

int texmacs_guile_lstat(const char *path, guile_stat_t *buf) {
  std::wstring wide_path = texmacs_utf8_to_wide(path);
  return _wstat64(wide_path.c_str(), buf);
}

int texmacs_guile_open(const char *pathname, int flags, mode_t mode) {
  std::wstring wide_path = texmacs_utf8_to_wide(pathname);
  int result = _wopen(wide_path.c_str(), flags, mode);
  return result;
}

DIR *texmacs_guile_opendir(const char *name) {
  return (DIR*)texmacs_opendir(name);
}

guile_dirent_t *texmacs_guile_readdir(DIR *_dirp) {
  texmacs_dir_t *dirp = (texmacs_dir_t*)_dirp;
  if (dirp->is_find_data_valid == false) {
    return nullptr;
  }
  guile_dirent_t *dirent = (guile_dirent_t*)malloc(sizeof(guile_dirent_t));
  string name = texmacs_wide_to_utf8(dirp->find_data.cFileName);
  c_string c_name = name;
  strncpy(dirent->d_name, c_name, 256);
  dirp->is_find_data_valid = FindNextFileW(dirp->handle, &dirp->find_data);
  return dirent;
}

int texmacs_guile_truncate(const char *path, guile_off_t length) {
  std::wstring wide_path = texmacs_utf8_to_wide(path);
  HANDLE file = CreateFileW(
    wide_path.c_str(), GENERIC_WRITE, 0, nullptr,
    OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, nullptr
  );
  if (file == INVALID_HANDLE_VALUE) {
    return -1;
  }
  LARGE_INTEGER li;
  li.QuadPart = length;
  if (!SetFilePointerEx(file, li, nullptr, FILE_BEGIN)) {
    CloseHandle(file);
    return -1;
  }
  if (!SetEndOfFile(file)) {
    CloseHandle(file);
    return -1;
  }
  CloseHandle(file);
  return 0;
}

char *texmacs_guile_getenv(const char *name) {
  string utf8_string;
  bool res = texmacs_getenv(name, utf8_string);
  if (!res) {
    return nullptr;
  }
  const size_t current_size = N(utf8_string) + 1;

  static size_t c_utf8_string_size = 1024;
  static char *c_utf8_string = (char*)malloc(c_utf8_string_size);
  
  if (current_size > c_utf8_string_size) {
    free(c_utf8_string);
    c_utf8_string_size = current_size * 2;
    c_utf8_string = (char*)malloc(c_utf8_string_size);
  }

  memcpy(c_utf8_string, &utf8_string[0], N(utf8_string));
  c_utf8_string[N(utf8_string)] = 0;
  return c_utf8_string;
}

// the output of Guile (its formats end their lines themselves): to a file as
// it is, to stdout or stderr through texmacs_fwrite, which writes UTF-8 text
// to a console in UTF-16
static int
texmacs_guile_vfprintf (FILE *stream, const char *format, va_list args) {
  if (stream != stdout && stream != stderr)
    return vfprintf (stream, format, args);
  va_list copy;
  va_copy (copy, args);
  int size= vsnprintf (nullptr, 0, format, copy);
  va_end (copy);
  if (size <= 0) return size;
  char *buffer= (char*) malloc (size + 1);
  if (buffer == nullptr) return -1;
  vsnprintf (buffer, size + 1, format, args);
  texmacs_fwrite (buffer, size, stream);
  fflush (stream);
  free (buffer);
  return size;
}

int texmacs_guile_printf(const char *format, ...) {
  va_list args;
  va_start(args, format);
  int res = texmacs_guile_vfprintf(stdout, format, args);
  va_end(args);
  return res;
}

int texmacs_guile_fprintf(FILE *stream, const char *format, ...) {
  va_list args;
  va_start(args, format);
  int res = texmacs_guile_vfprintf(stream, format, args);
  va_end(args);
  return res;
}

#endif

void texmacs_init_guile_hooks() {
#ifdef SCM_HAVE_HOOKS
  guile_stat = texmacs_guile_stat;
  guile_lstat = texmacs_guile_lstat;
  guile_open = texmacs_guile_open;
  guile_opendir = texmacs_guile_opendir;
  guile_readdir = texmacs_guile_readdir;
  guile_truncate = texmacs_guile_truncate;
  guile_getenv = texmacs_guile_getenv;
  guile_fprintf = texmacs_guile_fprintf;
  guile_printf = texmacs_guile_printf;
#else
  cout << "warning: guile hooks are not available" << LF;
#endif
}

// _wspawnvp joins its arguments with spaces into the command line of the
// process, which splits it again (CommandLineToArgvW, the C runtime): an
// argument with a space or a quote must be quoted, else it comes in pieces
static std::wstring
quote_argument (const std::wstring& a) {
  if (!a.empty () && a.find_first_of (L" \t\n\v\"") == std::wstring::npos)
    return a;
  std::wstring r= L"\"";
  size_t i= 0;
  while (true) {
    size_t backslashes= 0;
    while (i < a.size () && a[i] == L'\\') { i++; backslashes++; }
    if (i == a.size ()) {
      // before the closing quote, each backslash is doubled
      r.append (2 * backslashes, L'\\');
      break;
    }
    if (a[i] == L'"')
      // before a quote, each backslash is doubled and the quote escaped
      r.append (2 * backslashes + 1, L'\\');
    else
      r.append (backslashes, L'\\');
    r.push_back (a[i]);
    i++;
  }
  r.push_back (L'"');
  return r;
}

static HANDLE
std_handle (int fd) {
  intptr_t h= _get_osfhandle (fd);
  return (h == -1 || h == -2)? INVALID_HANDLE_VALUE: (HANDLE) h;
}

// The process gets as standard input, output and error the descriptors 0, 1
// and 2 of TeXmacs, which spawn_system has redirected to its pipes. They are
// given as the standard handles of the process (STARTF_USESTDHANDLES):
// _wspawnvp passed them only in the descriptors of the C runtime, which
// TeXmacs, a program without console, does not make standard handles, so
// a program which reads its standard handle (gpg, the programs of MSYS2)
// read that of TeXmacs and never saw the end of its input. The handles of
// the pipes are inherited (a pipe may also be given by its number, as
// gpg --passphrase-fd), and no console window is opened.
// Returns the handle of the process (for _cwait) or -1; with _P_WAIT, the
// exit code of the process.

static bool
is_file (const std::wstring& f) {
  DWORD a= GetFileAttributesW (f.c_str ());
  return a != INVALID_FILE_ATTRIBUTES && !(a & FILE_ATTRIBUTE_DIRECTORY);
}

static bool
has_suffix (const std::wstring& f, const wchar_t* suf) {
  size_t n= wcslen (suf);
  return f.size () >= n && _wcsicmp (f.c_str () + f.size () - n, suf) == 0;
}

// the file of a program, looked for as _wspawnvp does (not as CreateProcessW,
// which looks next to texmacs.exe first and only adds .exe): a name with a
// directory as it is, else in the current directory, then in those of PATH;
// the name as it is, then with .com, .exe, .bat, .cmd
static std::wstring
find_program (const std::wstring& name) {
  static const wchar_t* sufs[]= { L"", L".com", L".exe", L".bat", L".cmd" };
  std::vector<std::wstring> dirs;
  if (name.find_first_of (L"\\/:") != std::wstring::npos) dirs.push_back (L"");
  else {
    dirs.push_back (L"");
    const wchar_t* path= _wgetenv (L"PATH");
    std::wstring p= path? path: L"";
    size_t start= 0;
    while (start <= p.size ()) {
      size_t end= p.find (L';', start);
      if (end == std::wstring::npos) end= p.size ();
      std::wstring d= p.substr (start, end - start);
      if (d.size () >= 2 && d.front () == L'"' && d.back () == L'"')
        d= d.substr (1, d.size () - 2);
      if (!d.empty ()) {
        if (d.back () != L'\\' && d.back () != L'/') d += L'\\';
        dirs.push_back (d);
      }
      start= end + 1;
    }
  }
  // (the name as it is only if it has a suffix: else a script of the
  // same name without suffix, as fig2ps or those of MSYS2, would be taken
  // before the program, and could not be started)
  size_t sep= name.find_last_of (L"\\/");
  size_t dot= name.find_last_of (L'.');
  bool has_suffix= dot != std::wstring::npos &&
                   (sep == std::wstring::npos || dot > sep);
  for (const std::wstring& d: dirs)
    for (const wchar_t* suf: sufs) {
      if (*suf == 0 && !has_suffix) continue;
      std::wstring f= d + name + suf;
      if (is_file (f)) return f;
    }
  return L"";
}

intptr_t texmacs_spawnvp(int mode, string name, array<string> args) {
  (void) name;  // (the program is the first argument)
  if (N(args) == 0) return -1;
  std::wstring prog= find_program (texmacs_utf8_to_wide (args[0]));
  if (prog.empty ()) {
    debug_io << "texmacs_spawnvp, program not found: " << args[0] << "\n";
    return -1;
  }
  std::wstring cmd= quote_argument (prog);
  for (int i = 1; i < N(args); i++) {
    cmd += L' ';
    cmd += quote_argument (texmacs_utf8_to_wide (args[i]));
  }
  // a batch file is run by the command interpreter (CreateProcessW cannot
  // start it): cmd /s /c "<command line>", the outer quotes being removed
  std::wstring app;
  if (has_suffix (prog, L".bat") || has_suffix (prog, L".cmd")) {
    const wchar_t* comspec= _wgetenv (L"ComSpec");
    app= comspec? comspec: L"cmd.exe";
    cmd= quote_argument (app) + L" /s /c \"" + cmd + L"\"";
  }
  else app= prog;
  std::vector<wchar_t> cmd_buffer (cmd.begin (), cmd.end ());
  cmd_buffer.push_back (0);

  STARTUPINFOW si;
  PROCESS_INFORMATION pi;
  ZeroMemory (&si, sizeof (si));
  ZeroMemory (&pi, sizeof (pi));
  si.cb= sizeof (si);
  si.dwFlags= STARTF_USESTDHANDLES;
  si.hStdInput = std_handle (0);
  si.hStdOutput= std_handle (1);
  si.hStdError = std_handle (2);
  if (!CreateProcessW (app.c_str (), cmd_buffer.data (), NULL, NULL, TRUE,
                       CREATE_NO_WINDOW, NULL, NULL, &si, &pi)) {
    debug_io << "texmacs_spawnvp, cannot start " << args[0]
             << " (error " << (int) GetLastError () << ")\n";
    return -1;
  }
  CloseHandle (pi.hThread);
  if (mode == _P_WAIT) {
    DWORD code= 0;
    WaitForSingleObject (pi.hProcess, INFINITE);
    GetExitCodeProcess (pi.hProcess, &code);
    CloseHandle (pi.hProcess);
    return (intptr_t) code;
  }
  return (intptr_t) pi.hProcess;
}

bool IsWindowsDarkMode() {
  HKEY hKey;
  DWORD value;
  DWORD valueSize = sizeof(value);
  LONG result;

  result = RegOpenKeyExW(
              HKEY_CURRENT_USER,
              L"Software\\Microsoft\\Windows\\CurrentVersion\\Themes\\Personalize",
              0, KEY_READ, &hKey
  );

  if (result != ERROR_SUCCESS) {
      return false;
  }

  // Query the value of the AppsUseLightTheme key
  result = RegQueryValueExW(hKey, L"AppsUseLightTheme", nullptr,
                            nullptr, (LPBYTE)&value, &valueSize);
  RegCloseKey(hKey);

  if (result != ERROR_SUCCESS) {
      return false;   // Probably windows 7 or below
  }

  return value == 0;  // If value is 0, dark mode is enabled
}


string get_default_theme() {
#if defined(QTTEXMACS) && QT_VERSION >= 0x060500
  if (QGuiApplication::styleHints()->colorScheme() == Qt::ColorScheme::Dark) {
    return "dark";
  } else {
    return "light";
  }
#else
  if (IsWindowsDarkMode()) {
    return "dark";
  }
  return "light";
#endif
}

string texmacs_get_application_directory_str() {
  std::wstring wide_path(MAX_PATH, 0);
  DWORD len = GetModuleFileNameW(nullptr, &wide_path[0], MAX_PATH);
  DWORD error = GetLastError();
  if (error != ERROR_SUCCESS)
    return "";
  wide_path.resize(len);
  size_t pos = wide_path.find_last_of(L"\\");
  if (pos == std::wstring::npos) {
    pos = wide_path.find_last_of(L"/");
  } else {
    size_t pos2 = wide_path.find_last_of(L"/");
    if (pos2 != std::wstring::npos && pos2 > pos)
      pos = std::max(pos, pos2);
  }

  if (pos == std::wstring::npos)
    return "";
  wide_path = wide_path.substr(0, pos);
  return texmacs_wide_to_utf8(wide_path);
}

/* ScopedHandle is a class to automatically close a handle in windows_system function,
 * simplifying the code and avoiding resource leaks.
 */
class ScopedHandle {

public:
  ~ScopedHandle() {
    if (h) {
      CloseHandle(h);
    }
  }

  HANDLE h = 0;
};

/* The output of a command, read from its pipe, as UTF-16. Most programs
 * (git, pandoc, python, the LaTeX tools...) write UTF-8 on a pipe: the
 * bytes are decoded as UTF-8 when they are valid UTF-8 (#641), else in the
 * OEM code page of the system (the messages of cmd and of older tools).
 * ASCII is the same in both.
 */
static std::wstring ConsoleOutputToWide(const std::string& str) {
    if (str.empty()) return std::wstring();
    UINT code_page = CP_UTF8;
    DWORD flags = MB_ERR_INVALID_CHARS;
    int size_needed = MultiByteToWideChar(code_page, flags, &str[0], (int)str.size(), NULL, 0);
    if (size_needed == 0) {
        // not valid UTF-8 (ERROR_NO_UNICODE_TRANSLATION)
        code_page = CP_OEMCP;
        flags = 0;
        size_needed = MultiByteToWideChar(code_page, flags, &str[0], (int)str.size(), NULL, 0);
        if (size_needed == 0) return std::wstring();
    }
    std::wstring wstrTo(size_needed, 0);
    MultiByteToWideChar(code_page, flags, &str[0], (int)str.size(), &wstrTo[0], size_needed);
    return wstrTo;
}

/* Reads a pipe to its end (EOF or error) into a string. */
struct PipeReader {
  HANDLE pipe;
  std::string* data;
};

static DWORD WINAPI PipeReaderProc(LPVOID param) {
  PipeReader* r = (PipeReader*) param;
  DWORD bytesRead;
  CHAR buffer[4096];
  while (ReadFile(r->pipe, buffer, sizeof(buffer), &bytesRead, NULL) &&
         bytesRead > 0)
    r->data->append(buffer, bytesRead);
  return 0;
}

int windows_system(string cmd, string *cmdout, string *cmderr) {

  SECURITY_ATTRIBUTES sa;
  sa.nLength = sizeof(SECURITY_ATTRIBUTES);
  sa.bInheritHandle = TRUE;
  sa.lpSecurityDescriptor = NULL;

  ScopedHandle hOutRead, hOutWrite;
  ScopedHandle hErrRead, hErrWrite;

  bool res = CreatePipe(&hOutRead.h, &hOutWrite.h, &sa, 0);
  if (!res) {
    std_warning << "failed to create pipe" << LF;
    return 1;
  }

  res = CreatePipe(&hErrRead.h, &hErrWrite.h, &sa, 0);
  if (!res) {
    std_warning << "failed to create pipe"  << LF;
    return 1;
  }

  res = SetHandleInformation(hOutRead.h, HANDLE_FLAG_INHERIT, 0);
  if (!res) {
    std_warning << "failed to set handle information"  << LF;
    return 1;
  }

  res = SetHandleInformation(hErrRead.h, HANDLE_FLAG_INHERIT, 0);
  if (!res) {
    std_warning << "failed to set handle information"  << LF;
    return 1;
  }

  PROCESS_INFORMATION pi;
  STARTUPINFOW si;
  ZeroMemory(&pi, sizeof(PROCESS_INFORMATION));
  ZeroMemory(&si, sizeof(STARTUPINFOW));
  si.cb = sizeof(STARTUPINFOW);
  si.hStdOutput = hOutWrite.h;
  si.hStdError = hErrWrite.h;
  si.dwFlags |= STARTF_USESTDHANDLES;

  std::wstring wide_cmd = texmacs_utf8_to_wide(cmd);

  std::vector<wchar_t> cmdBuffer(wide_cmd.begin(), wide_cmd.end());
  cmdBuffer.push_back(0);

  // CreateProcessW will work only on executable files.
  // It will not work to open PDF, links, etc.
  res = CreateProcessW(NULL, cmdBuffer.data(), NULL, NULL,
                       TRUE, CREATE_NO_WINDOW, NULL, NULL, &si, &pi);
  if (!res) {
    // If we are here, it means that windows_system is trying to
    // open a file, like a PDF, or a link.
    res = (uintptr_t)ShellExecuteW(NULL, NULL, wide_cmd.c_str(), 
                                   NULL, NULL, SW_SHOW) >= 32;

    if (!res) {
      std_warning << "failed to launch command '" << cmd << "'" << LF;
      return 1;
    }

    // in the case of PDF or link, we don't want (and have)
    // to read stdout and stderr, so we immediately.
    return 0;
  }

  if (cmdout == nullptr && cmderr == nullptr) {
    // If we are here, we launched a command, and we don't want to read
    // the output, so we immediately return (the pipes are closed by
    // their ScopedHandle, the process and thread handles here).
    CloseHandle(pi.hProcess);
    CloseHandle(pi.hThread);
    return 0;
  }

  // Close our copies of the write ends at once (reset, else ScopedHandle
  // closes them a second time, maybe closing another object which got the
  // value): the pipes then reach EOF when the child, and the processes it
  // started with these handles, have closed theirs.
  CloseHandle(hOutWrite.h);
  hOutWrite.h = 0;
  CloseHandle(hErrWrite.h);
  hErrWrite.h = 0;

  // Read stdout and stderr while the process runs (#655): a command which
  // writes more than the pipe buffer would block on its write, and one
  // which fills stderr while we read stdout would never end. Stderr is read
  // by a thread, stdout here; the process is waited for only afterwards.
  // Both are always drained, also when the caller wants only one of them.
  std::string raw_stdout, raw_stderr;
  PipeReader err_reader;
  err_reader.pipe = hErrRead.h;
  err_reader.data = &raw_stderr;
  ScopedHandle hThread;
  hThread.h = CreateThread(NULL, 0, PipeReaderProc, &err_reader, 0, NULL);
  if (hThread.h == NULL) {
    std_warning << "failed to create the reader thread of '" << cmd << "'" << LF;
    // the child could block on a full pipe: end it rather than hang
    TerminateProcess(pi.hProcess, 1);
    CloseHandle(pi.hProcess);
    CloseHandle(pi.hThread);
    return 1;
  }
  PipeReader out_reader;
  out_reader.pipe = hOutRead.h;
  out_reader.data = &raw_stdout;
  PipeReaderProc(&out_reader);
  WaitForSingleObject(hThread.h, INFINITE);

  // Both pipes are at EOF. The process normally ends at once; a command
  // which closed its output and keeps running is waited for 30 s as before
  // (the limit of the old code), not longer.
  DWORD exitCode = 1;
  if (WaitForSingleObject(pi.hProcess, 30000) == WAIT_OBJECT_0) {
    if (!GetExitCodeProcess(pi.hProcess, &exitCode)) exitCode = 1;
  }
  else {
    // still running: no exit status yet (not STILL_ACTIVE, 259)
    std_warning << "command '" << cmd << "' still runs after 30 s" << LF;
    exitCode = 1;
  }
  CloseHandle(pi.hProcess);
  CloseHandle(pi.hThread);

  if (cmdout != nullptr) {
      std::wstring wout = ConsoleOutputToWide(raw_stdout);
      *cmdout = texmacs_wide_to_utf8(wout); 
  }

  if (cmderr != nullptr) {
      std::wstring werr = ConsoleOutputToWide(raw_stderr);
      *cmderr = texmacs_wide_to_utf8(werr); 
  }

  return exitCode;
}

int windows_system(string cmd, string &cmdout, string &cmderr) {
  return windows_system(cmd, &cmdout, &cmderr);
}

int windows_system(string cmd, string &cmdout) {
  return windows_system(cmd, &cmdout, nullptr);
}

int windows_system(string cmd) {
  std::wstring wide_cmd = texmacs_utf8_to_wide(cmd);
  HINSTANCE res = ShellExecuteW(NULL, NULL, wide_cmd.c_str(), NULL, NULL, SW_SHOW );
  return (uintptr_t)res >= 32 ? 0 : -1;
}

static void
mingw_system_warn (pid_t pid, ::string which, ::string msg) {
  debug_io << "unix_system, pid " << pid << ", warning: " << msg << "\n";
}

int
mingw_system (::array< ::string> arg,
	    ::array<int> fd_in, ::array< ::string> str_in,
      ::array<int> fd_out, ::array< ::string*> str_out) {
	// Run command arg[0] with arguments arg[i], i >= 1.
  // str_in[i] is sent to the file descriptor fd_in[i].
  // str_out[i] is filled from the file descriptor fd_out[i].
  // If str_in[i] is -1 then $$i automatically replaced by a valid
  // file descriptor in arg.
  if (N(arg) == 0) return 0;
  ::string which= recompose (arg, " ");
  int n_in= N (fd_in), n_out= N (fd_out);
  ASSERT(N(str_in)  == n_in, "size mismatch");
  ASSERT(N(str_out) == n_out, "size mismatch");
  ::array<Channel> ch (n_in + n_out);

  for (int i= 0; i < n_in; i++) {
    int fd= fd_in[i];
    if (fd >= 0) ch[i].Init (fd,Channel::CHIN); 
    else ch[i].Init(Channel::CHIN);
  }
  for (int i= 0; i < n_out; i++) {
    int fd= fd_out[i];
    if (fd >= 0) ch[i + n_in].Init (fd,Channel::CHOUT); 
    else ch[i + n_in].Init(Channel::CHOUT);
  }

  ::array< ::string> arg_= arg;
  for (int j= 0; j < N(arg); j++)
    for (int i= 0; i < n_in; i++)
      if (fd_in[i] < 0) {
        arg_[j]= replace (arg_[j], "$%" * as_string (i),
          as_string (_get_osfhandle (ch[i].getPipe ())));
        arg_[j]= replace (arg_[j], "$$" * as_string (i),
          as_string (ch[i].getPipe ()));
      }
  debug_io << "unix_system, launching: " << arg_ << "\n"; 

  spawn_system process (ch, arg_[0], arg_);
  if (!process.isRunning ()) {
    debug_io << "unix_system, failed" << "\n";
    return -1;
  }
  debug_io << "unix_system, succeeded to create pid " << \
      process.getpid() <<  LF;

  // receive data from spawn process
  // class string is not thread safe, use std::string instead
  ::array<std::string> str(n_out);
  for (int i= 0; i < n_out; i++) ch[i + n_in].read(&str[i]);

  // send data to spawn process
  ::array<int> pos_in (n_in);
  for (int i= 0; i < n_in; i++) pos_in[i]= 0;
  time_t last_wait_time= texmacs_time ();

  bool busy;
  do {
    busy= false;
    if (texmacs_time () - last_wait_time > 5000) { // FIXME?
      last_wait_time= texmacs_time ();
      mingw_system_warn (process.getpid(), which, "waiting spawn process");
    }
    for (int i= 0; i < n_in; i++) {
      if (N(str_in[i]) > pos_in[i]) {
        int m= min (ch[i].sz, N(str_in[i]) - pos_in[i]); //do not fill the pipe
        int o= ch[i].write (&(str_in[i][pos_in[i]]), m);
        if (o >= 0) { 
          pos_in[i] += o;
          if (N(str_in[i]) == pos_in[i]) ch[i].close (); else busy= true;
        } else {
          debug_io << "unix_system, pid " << process.getpid ()
               << ", warning: write error on fd " 
               << ch[i].getPipe () << "\n";
          pos_in[i]= N(str_in[i]);
          ch[i].close ();
        } 
      }
      // an empty input is closed too (close does nothing the second time):
      // a process which reads its input to the end waits for that
      else ch[i].close ();
    }
  } while (busy);

  // wait for process
  int wret= process.wait();
  debug_io << "unix_system, pid " << process.getpid ()
           << " terminated with code" << wret << "\n"; 
  for (int i= 0; i < n_out; ++i) {
    (*(str_out[i])) << ::string(str[i].data (), str[i].length ()); 
  }
  return (wret);
}

#ifdef QTTEXMACS
void applyWindowsAcrylicAndUnifiedToolbar(QWidget* widget) {
  if (widget == nullptr) return;

  widget->setWindowFlag(Qt::NoTitleBarBackgroundHint, true);

  
  widget->setWindowFlag(Qt::Window, true);
  widget->setAttribute(Qt::WA_TranslucentBackground);
  widget->setAttribute(Qt::WA_NoSystemBackground);

  QPalette pal = widget->palette();
  pal.setColor(QPalette::Window, Qt::transparent);
  widget->setPalette(pal);

  widget->show(); // Important to ensure the window is created before applying DWM attributes

  HWND hwnd = reinterpret_cast<HWND>(widget->winId());
  if (hwnd == nullptr) return;

  const int DWMWA_WINDOW_CORNER_PREFERENCE_VAL = 33;
  const int DWMWA_SYSTEMBACKDROP_TYPE_VAL = 38;

  // 1. Rounded corner
  const int cornerPreference = 2; // DWMWCP_ROUND 
  DwmSetWindowAttribute(hwnd, DWMWA_WINDOW_CORNER_PREFERENCE_VAL, &cornerPreference, sizeof(cornerPreference));

  // 2. Acrylic backdrop
  const int backdropType = 3; 
  DwmSetWindowAttribute(hwnd, DWMWA_SYSTEMBACKDROP_TYPE_VAL, &backdropType, sizeof(backdropType));

  // 3. Extend the frame so that the Acrylic covers the client area
  MARGINS margins = {-1, -1, -1, -1};
  DwmExtendFrameIntoClientArea(hwnd, &margins);


}
#endif