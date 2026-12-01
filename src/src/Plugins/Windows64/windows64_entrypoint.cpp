/******************************************************************************
* MODULE   : windows64_entrypoint.cpp
* DESCRIPTION: Windows entry point for TeXmacs
* COPYRIGHT  : (C) 2024 Liza Belos
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// SECURITY_WIN32 is needed to include the security headers and to get 
// the user name using GetUserNameExW
#define SECURITY_WIN32

#include "windows64_entrypoint.hpp"
#include "windows64_system.hpp"
#include "windows64_encoding.hpp"

#include "boot.hpp"

#include <windows.h>
#include <shellapi.h>
#include <sspi.h>
#include <secext.h>
#include <stdio.h>
#include <fcntl.h>
#include <io.h>

#ifdef QTTEXMACS
#include <QApplication>
#include <QDebug>
#endif
#include <iostream>

#ifdef USE_GUILE
#include "Scheme/Guile/guile_tm.hpp"
#endif

/*
 * Qt can replace the main with qMain by doing a #define main qMain.
 * This qMain is doing his own conversion of the arguments.
 * Make sure that we are not using the main function 
 * of Qt by emitting an error.
 */
#if defined(QT_NEEDS_QMAIN)
#error "Qt is replacing main with qMain. \
        Please, remove the usage of QMain \
        (you shouldn't have a QT_NEEDS_QMAIN). \
        With --with-qt-find-method=pkg-config, \
        it is the default behavior."
#endif

void setup_texmacs_path () {
  string environment_texmacs_path;
  if (texmacs_getenv ("TEXMACS_PATH", environment_texmacs_path)) {
    if (test_texmacs_path (url_system (environment_texmacs_path), false)) {
       cout << "TEXMACS_PATH is set to: " 
            << environment_texmacs_path << LF;
       return;
    } else {
      cout << "The environment variable TEXMACS_PATH is set to: " 
           << environment_texmacs_path << LF;
      cout << "but it does not contain a valid TeXmacs installation.\n";
    }
  }
  url exedir = texmacs_get_application_directory ();
  cout << "Executable directory is: " 
       << exedir << LF;
  if (test_texmacs_path (exedir * "TeXmacs")) {
    cout << "TEXMACS_PATH is autoset to: " 
         << exedir * "TeXmacs" << LF;
    return;
  }
  if (test_texmacs_path (exedir * "..")) {
    cout << "TEXMACS_PATH is autoset to: " 
         << exedir * ".." << LF;
    return;
  }
  tm_throw("TeXmacs could not be found in the executable directory or its parent.");
}

void setup_texmacs_home_path () {
  url appdata_path = url_system(get_local_appdata_path());
  url texmacs_home_path = appdata_path * "TeXmacs";
  cout << "TEXMACS_HOME_PATH is autoset to: " 
       << texmacs_home_path << LF;
  texmacs_setenv("TEXMACS_HOME_PATH", concretize(texmacs_home_path));
}

int WINAPI CommonMain() {
  texmacs_attach_console();
  texmacs_initialize_displayname();
  setup_texmacs_path();
  //if (is_running_in_msix()) {
  //  setup_texmacs_home_path();
  //}
  texmacs_init_guile_hooks();

  int argc = 0;
  LPWSTR* pArgvW = CommandLineToArgvW(GetCommandLineW(), &argc);

  string *texmacs_argv = new string[argc];
  char **char_argv = new char*[argc];

  for (int i = 0; i < argc; i++) {
    texmacs_argv[i] = texmacs_wide_to_utf8(pArgvW[i]);
    char_argv[i] = as_charp(texmacs_argv[i]);
  }

  int result = texmacs_entrypoint(argc, char_argv);

  LocalFree(pArgvW);
  delete[] texmacs_argv;
  delete[] char_argv;

  return result;
}

int WINAPI WinMain(HINSTANCE inst, HINSTANCE prev, LPSTR cmdline, int ncmd) {
  return CommonMain();
}

int WINAPI wWinMain(HINSTANCE inst, HINSTANCE prev, LPWSTR cmdline, int ncmd) {
  return CommonMain();
}

int main(int argc, char** argv) {
  // NOTE: TEXMACS_UNBUFFERED=1: the output written at once, also into a
  // file or a pipe (where Windows keeps it until the buffer is full, and
  // loses it when the program is stopped: the logs of the tests)
  char* unbuffered= getenv ("TEXMACS_UNBUFFERED");
  if (unbuffered != NULL && unbuffered[0] == '1') {
    setvbuf (stdout, NULL, _IONBF, 0);
    setvbuf (stderr, NULL, _IONBF, 0);
  }
  return CommonMain();
}

// a stream of the C runtime with a file, a pipe or a console of its own (a
// program of the Windows subsystem started from cmd.exe gets one only for
// the streams that the command line redirects)
static bool texmacs_has_std_handle(FILE *stream) {
  int fd = _fileno(stream);
  if (fd < 0) return false;
  HANDLE h = (HANDLE) _get_osfhandle(fd);
  if (h == INVALID_HANDLE_VALUE || h == NULL) return false;
  return GetFileType(h) != FILE_TYPE_UNKNOWN;
}

void texmacs_attach_console() {  
  // if MSYSTEM is set, we are running in a msys environment
  char *msystem = getenv("MSYSTEM");

  // with native msys terminal, we don't need to attach to the console
  if (msystem != nullptr && !IsDebuggerPresent()) {
    return;
  }

  // the streams which the command line redirected (texmacs > log) keep
  // their file or pipe; only those without one get the console
  bool has_in = texmacs_has_std_handle(stdin);
  bool has_out = texmacs_has_std_handle(stdout);
  bool has_err = texmacs_has_std_handle(stderr);

  // attach to an existing windows command prompt (if any), also when all
  // three are redirected: Ctrl+C in it then reaches TeXmacs, and the
  // programs it starts share the console instead of opening windows
  if (AttachConsole(ATTACH_PARENT_PROCESS)) {
    // the console opened for reading too: GetConsoleMode, by which
    // texmacs_fwrite recognizes a console, needs GENERIC_READ
    if (!has_in) freopen("CONIN$", "r", stdin);
    if (!has_out) freopen("CONOUT$", "w+", stdout);
    if (!has_err) freopen("CONOUT$", "w+", stderr);
  }
}

void texmacs_initialize_displayname() {
  if (_wgetenv(L"TEXMACS_DISPLAYNAME") != nullptr) {
    return;
  }
  wchar_t username[256 + 1];
  DWORD username_size = 256 + 1;
  bool result = GetUserNameExW(NameDisplay, username, &username_size);
  if (!result) {
    result = GetUserNameW(username, &username_size);
  }

  if (result) {
    std::wstring full_username = L"TEXMACS_DISPLAYNAME=" 
                                 + std::wstring(username);
    _wputenv(full_username.c_str());
  } else {
    wchar_t error_message[256];
    FormatMessageW(FORMAT_MESSAGE_FROM_SYSTEM, nullptr, GetLastError(),
                   0, error_message, 256, nullptr);

    cout << "texmacs_initialize_displayname error " 
         << texmacs_wide_to_utf8(error_message) << "\r\n";

    _wputenv(L"TEXMACS_DISPLAYNAME=Default User");
  }
}