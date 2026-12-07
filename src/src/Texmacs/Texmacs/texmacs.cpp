
/******************************************************************************
* MODULE     : texmacs.cpp
* DESCRIPTION: main program
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include <sys/types.h>
#include <sys/stat.h>
#include <fcntl.h>
#include <unistd.h>
#include <locale.h> // for setlocale
#include <signal.h>
#ifdef STACK_SIZE
#include <sys/resource.h>
#ifdef OS_ANDROID
#include "Android/android.hpp"
#endif
#endif

#include "tm_ostream.hpp"
#include "boot.hpp"
#include "build_revision.hpp"
#include "file.hpp"
#include "server.hpp"
#include "tm_timer.hpp"
#include "data_cache.hpp"
#include "tm_window.hpp"
#include "client_server.hpp"
#include "mcp_stdio.hpp"
#include "scheme.hpp"

#if defined(QTWKTEXMACS)
#include "Qtwk/QTWKApplication.hpp"
#include "Qt/qt_utilities.hpp"
#include <QDir>
#define QTMApplication QTWKApplication
#define QTMCoreApplication QTWKCoreApplication
#elif defined(QTTEXMACS)
#include "Qt/QTMApplication.hpp"
#include "Qt/qt_utilities.hpp"
#include <QDir>
#endif

#ifdef MACOSX_EXTENSIONS
#include "MacOS/mac_utilities.h"
#endif

#if defined(X11TEXMACS) && defined(MACOSX_EXTENSIONS)
#include "MacOS/mac_app.h"
#endif

extern bool   char_clip;

extern url    tm_init_file;
extern url    tm_init_buffer_file;
extern string my_init_cmds;
extern string original_path;

extern int geometry_w, geometry_h;
extern int geometry_x, geometry_y;

extern tree the_et;
extern bool texmacs_started;

bool disable_error_recovery= false;
bool start_server_flag= false;
bool headless_mode= false;
bool open_mode= false;
string open_mode_url;
bool tls_no_verify= false;
string extra_init_cmd;
#ifdef USE_CHEZ
// -compile-modules: compile TeXmacs/progs to Chez modules, then quit
static bool compile_modules_mode= false;
static string compile_modules_script= "";
#endif
bool exec_exit= true;
bool quit_at_end= false;
void server_start ();

#ifdef QTTEXMACS
// Qt application infrastructure
static QTMApplication* qtmapp= NULL;
static QTMCoreApplication* qtmcoreapp= NULL;
#if !defined(Q_OS_MAC)
bool send_to_single_instance (string);
#endif
#endif

bool
is_headless () {
  return headless_mode;
}

bool
is_tls_no_verify () {
  return tls_no_verify;
}

/******************************************************************************
* For testing
******************************************************************************/

//#define ENABLE_TESTS
#ifdef ENABLE_TESTS
void
test_routines () {
  extern void test_math ();
  test_math ();
}
#endif

/******************************************************************************
* Clean exit on segmentation faults
******************************************************************************/

#ifndef OS_MINGW
#include <pthread.h>
#include <string.h>
static pthread_t segfault_thread;
static volatile sig_atomic_t segfault_handling= 0;

static void
fatal_segfault (int sig_num, const char* msg) {
  ssize_t r= write (2, msg, strlen (msg));
  (void) r;
  signal (sig_num, SIG_DFL);
  raise (sig_num);
  _exit (128 + sig_num);
}
#endif

void 
clean_exit_on_segfault (int sig_num) {
  (void) sig_num;
#ifndef OS_MINGW
  // only the thread of the event loop can recover by an exception;
  // a fault in another thread (e.g. an AppKit thread) ends the process
  if (!pthread_equal (pthread_self (), segfault_thread))
    fatal_segfault (sig_num, "\nTeXmacs] Fatal error, segmentation fault "
                             "outside the main thread\n");
  // SA_NODEFER: a fault while the crash report is made would recurse
  if (segfault_handling)
    fatal_segfault (sig_num, "\nTeXmacs] Fatal error, segmentation fault "
                             "while handling a segmentation fault\n");
  segfault_handling= 1;
  try {
    FAILED ("segmentation fault");
  }
  catch (...) {
    segfault_handling= 0;
    throw;
  }
#else
  FAILED ("segmentation fault");
#endif
}

static void
install_segfault_handler () {
#ifdef OS_MINGW
  signal (SIGSEGV, clean_exit_on_segfault);
#else
  // the handler is left by an exception, so the signal mask is never
  // restored: SA_NODEFER keeps SIGSEGV unblocked while it runs, else
  // only the first fault could be recovered (#996)
  segfault_thread= pthread_self ();
  struct sigaction sa;
  memset (&sa, 0, sizeof (sa));
  sa.sa_handler= clean_exit_on_segfault;
  sigemptyset (&sa.sa_mask);
  sa.sa_flags= SA_NODEFER;
  sigaction (SIGSEGV, &sa, NULL);
#endif
}

void
clean_exit_on_sigterm (int sig_num) {
  (void) sig_num;
#ifdef ADVANCED_DEVELOPER_MODE
  exit (0);
#else
  _exit (0);
#endif
}

/******************************************************************************
* Texmacs paths
******************************************************************************/

void TeXmacs_init_font() {
#if defined(QTTEXMACS) && defined(qt_no_fontconfig)
  string default_font_dir = get_env ("TEXMACS_PATH") * "/fonts/truetype/stix";
  string current_qt_qpa_fontdir = get_env ("QT_QPA_FONTDIR");
  if (is_empty(current_qt_qpa_fontdir))
    set_env("QT_QPA_FONTDIR", default_font_dir);
#endif
}

#if defined(AQUATEXMACS) || defined(Q_OS_MAC) || \
    (defined(X11TEXMACS) && defined (MACOSX_EXTENSIONS)) || \
    (defined(OS_MACOS) && (defined(VUETEXMACS) || defined(SDLTEXMACS)))
static string
macos_login_shell_path () {
  // The PATH of a login shell of the user ($SHELL -l), or "". Only the
  // last line of the output counts, so that the banners which a
  // .zprofile may print come before it and are dropped; errors go to
  // /dev/null, the shell reads no input, and the shell and what it started
  // are killed after 5 seconds, so that a login script which hangs does
  // not block the start of TeXmacs. printenv gives the PATH with colons
  // also for shells, like fish, whose own PATH is a list.
  string shell= get_env ("SHELL");
  if (shell == "" || !exists (url_system (shell))) return "";
  string login= "\"$SHELL\" -l -c '/usr/bin/printenv PATH'";
  string cmd;
  if (exists (url_system ("/usr/bin/perl")))
    cmd= "PATH='' /usr/bin/perl -e '"
         "$p= fork (); "
         "if (!defined $p) { exit 1; } "
         "if ($p == 0) { setpgrp (0, 0); exec @ARGV; exit 127; } "
         "$SIG{ALRM}= sub { kill (\"KILL\", -$p); exit 1; }; "
         "alarm 5; waitpid ($p, 0);' " * login;
  else cmd= "PATH='' " * login;
  string out= eval_system (cmd * " 2>/dev/null </dev/null");
  array<string> lines= tokenize (out, "\n");
  string r;
  for (int i= N(lines)-1; i >= 0; i--) {
    r= trim_spaces (replace (lines[i], "\r", ""));
    if (r != "") break;
  }
  // a PATH: absolute directories, separated by colons (a list separated
  // by spaces, or any other text, is not used)
  if (!starts (r, "/")) return "";
  if (occurs (" ", r) && !occurs (":", r)) return "";
  return r;
}
#endif

void
TeXmacs_init_paths (int& argc, char** argv) {
  (void) argc; (void) argv;
#if defined(QTTEXMACS) && QT_VERSION < 0x050000
  url exedir = url_system (qt_application_directory ());
#else
  url exedir = texmacs_get_application_directory();
#endif

  string current_texmacs_path = get_env ("TEXMACS_PATH");

#ifdef Q_OS_MAC 
  // the following line can inibith external plugin loading
  // QCoreApplication::setLibraryPaths(QStringList());
  // ideally we would like to control the external plugins
  // and add the most useful (gif, jpeg, svg converters)
  // to the bundle package. I still do not have a reliable solution
  // so just allow everything that is reachable.
        
  // plugins need to be installed in TeXmacs.app/Contents/Plugins        
#if QT_VERSION < 0x050000
  QCoreApplication::addLibraryPath( QDir::cleanPath(QCoreApplication::applicationDirPath().append("/../Plugins")) );
#else
  string plugins_path = concretize (exedir * "../Plugins");
  QCoreApplication::addLibraryPath(QString::fromUtf8(&plugins_path[0], N(plugins_path)));
#endif
  // cout << from_qstring ( QCoreApplication::libraryPaths () .join("\n") ) << LF;
  {
    // ensure that private versions of the Qt frameworks have priority on
    // other instances.
    // in the event that we load qt plugins which could possibly link to
    // other instances of the Qt libraries
    string buf;
    buf = as_string(exedir * "../Frameworks");
    if (get_env("DYLD_FRAMEWORK_PATH") != "") buf = buf * ":" * get_env("DYLD_FRAMEWORK_PATH");    
    set_env ("DYLD_FRAMEWORK_PATH", buf);    
    buf = as_string(exedir * "../Resources/lib");
    if (get_env("DYLD_LIBRARY_PATH") != "") buf = buf * ":" * get_env("DYLD_LIBRARY_PATH");    
    if (get_env("TMLD_LIBRARY_PATH") != "") buf = buf * ":" * get_env("TMLD_LIBRARY_PATH");    
    set_env ("DYLD_LIBRARY_PATH", buf);    
  }
#endif

#if defined(AQUATEXMACS) || defined(Q_OS_MAC) || \
    (defined(X11TEXMACS) && defined (MACOSX_EXTENSIONS)) || \
    (defined(OS_MACOS) && (defined(VUETEXMACS) || defined(SDLTEXMACS)))
  // Mac bundle environment initialization
  // We set some environment variables when the executable
  // is in a .app bundle on MacOSX
  // An application started from the Finder or the Dock only has the PATH
  // of launchd (/usr/bin:/bin:/usr/sbin:/sbin), without /usr/local/bin,
  // /opt/homebrew/bin or /Library/TeX/texbin: the PATH of a login shell is
  // added, so that Ghostscript, LaTeX and the programs of the plugins are
  // found. The Vue and SDL interfaces need it as much as Qt and Cocoa:
  // without it, File > Preview of a Vue build, which goes through
  // Ghostscript (no PDF renderer), made no PDF and showed nothing (#546).
  if (is_empty (current_texmacs_path))
    set_env ("TEXMACS_PATH", as_string(exedir * "../Resources/share/TeXmacs"));
  //cout << get_env("PATH") * ":" * as_string(url("$PWD") * argv[0]
  // * "../../Resources/share/TeXmacs/bin") << LF;
  string shell_env= macos_login_shell_path ();
  if (shell_env != "") shell_env= shell_env * ":";
  set_env ("PATH", get_env("PATH") * ":" * shell_env *
           as_string (exedir * "../Resources/share/TeXmacs/bin"));
  // system("set");
#endif

#ifdef OS_MINGW
  // Win bundle environment initialization
  // TEXMACS_PATH is set by assuming that the executable is in TeXmacs/bin/
  // HOME is set to USERPROFILE
  // PWD is set to HOME
  // if PWD is lacking, then the path resolution machinery may not work
  
  // An executable in a TeXmacs tree (TeXmacs/bin, as in a bundle, an
  // installation or a build) uses that tree, even when TEXMACS_PATH is set:
  // the installer of the stock TeXmacs writes it into the environment of
  // the user, and TeXmacs Upsilon, installed beside it, then ran with the
  // files of the stock one. TEXMACS_PATH still counts for an executable
  // which is not in a tree.
  url own_tree= exedir * "..";
  if (exists (own_tree * "progs/init-texmacs.scm"))
    set_env ("TEXMACS_PATH", as_string (own_tree));
  else if (is_empty (current_texmacs_path))
    set_env ("TEXMACS_PATH", as_string (exedir * ".."));
  // if (get_env ("HOME") == "") //now set in immediate_options otherwise --setup option fails
  //   set_env ("HOME", get_env("USERPROFILE"));
  // HACK
  // In WINE the variable PWD is already in the outer Unix environment 
  // so we need to override it to have a correct behaviour
  if ((get_env ("PWD") == "") || (get_env ("PWD")[0] == '/'))  {
    set_env ("PWD", as_string (exedir));
    // set_env ("PWD", get_env("HOME"));
  }
  // system("set");
#endif

#ifdef OS_HAIKU
  // Initialization inside the Haiku package management environment
  // TEXMACS_PATH is set relative to the executable which is in $prefix/app
  // to $prefix/data/TeXmacs

  if (is_empty (current_texmacs_path))
    set_env ("TEXMACS_PATH", as_string (exedir * "../data/TeXmacs"));

  set_env ("PATH", get_env("PATH") * ":" *
           as_string (exedir * "/system/lib/TeXmacs/bin"));
#endif

  // check on the latest $TEXMACS_PATH
  current_texmacs_path = get_env ("TEXMACS_PATH");
  if (is_empty (current_texmacs_path) ||
      !exists (url_system (current_texmacs_path))) {
    cout << "The required TEXMACS_PATH("
         << current_texmacs_path
         << ") does not exists" << LF;
    exit(1);
  }
}

/******************************************************************************
* Parse command line options and set other global variables via preferences
******************************************************************************/

string the_default_font;
string where= "";

void 
set_global_options  (int argc, char** argv)  {

  // parse command line options
  bool flag= true;

  for (int i=1; i<argc; i++) {
    if (argv[i][0] == '\0') argc= i;
    else if ((argv[i][0] == '-') || (argv[i][0] == '+'))
    {
      if (argv[i][1] == '\0') continue;
      // process -x, +x or --xxx option (with optional arguments)
      string s= argv[i];
      if ((N(s)>=2) && (s(0,2)=="--")) s= s (1, N(s));
      if ((s == "-s") || (s == "-silent")) flag= false;
      else if ((s == "-V") || (s == "-verbose")) 
        debug (DEBUG_FLAG_VERBOSE, true);
      else if ((s == "-d") || (s == "-debug")) debug (DEBUG_FLAG_STD, true);
      else if (s == "-debug-events") debug (DEBUG_FLAG_EVENTS, true);
      else if (s == "-debug-io") debug (DEBUG_FLAG_IO, true);
      else if (s == "-debug-sockets") debug (DEBUG_FLAG_SOCKETS, true);
      else if (s == "-debug-gnutls") debug (DEBUG_FLAG_GNUTLS, true);
      else if (s == "-debug-bench") debug (DEBUG_FLAG_BENCH, true);
      else if (s == "-debug-history") debug (DEBUG_FLAG_HISTORY, true);
      else if (s == "-debug-qt") debug (DEBUG_FLAG_QT, true);
      else if (s == "-debug-qt-widgets") debug (DEBUG_FLAG_QT_WIDGETS, true);
      else if (s == "-debug-keyboard") debug (DEBUG_FLAG_KEYBOARD, true);
      else if (s == "-debug-packrat") debug (DEBUG_FLAG_PACKRAT, true);
      else if (s == "-debug-flatten") debug (DEBUG_FLAG_FLATTEN, true);
      else if (s == "-debug-parser") debug (DEBUG_FLAG_PARSER, true);
      else if (s == "-debug-correct") debug (DEBUG_FLAG_CORRECT, true);
      else if (s == "-debug-convert") debug (DEBUG_FLAG_CONVERT, true);
      else if (s == "-debug-remote") debug (DEBUG_FLAG_REMOTE, true);
      else if (s == "-debug-live") debug (DEBUG_FLAG_LIVE, true);
      else if (s == "-debug-all") {
        debug (DEBUG_FLAG_EVENTS, true);
        debug (DEBUG_FLAG_STD, true);
        debug (DEBUG_FLAG_IO, true);
        debug (DEBUG_FLAG_HISTORY, true);
        debug (DEBUG_FLAG_BENCH, true);
        debug (DEBUG_FLAG_QT, true);
        debug (DEBUG_FLAG_QT_WIDGETS, true);
      }
      else if (s == "-disable-error-recovery") disable_error_recovery= true;
      else if ((s == "-fn") || (s == "-font")) {
        i++;
        if (i<argc) the_default_font= argv[i];
      }
      else if ((s == "-g") || (s == "-geometry")) {
        i++;
        if (i<argc) {
          string g= argv[i];
          int j=0, j1, j2, j3;
          for (j=0; j<N(g); j++)
            if (g[j] == 'x') break;
          j1=j; if (j<N(g)) j++;
          for (; j<N(g); j++)
            if ((g[j] == '+') || (g[j] == '-')) break;
          j2=j; if (j<N(g)) j++;
          for (; j<N(g); j++)
            if ((g[j] == '+') || (g[j] == '-')) break;
          j3=j;
          if (j1<N(g)) {
            geometry_w= max (as_int (g (0, j1)), 320);
            geometry_h= max (as_int (g (j1+1, j2)), 200);
          }
          if (j3<N(g)) {
            if (g[j2] == '-') geometry_x= as_int (g (j2, j3)) - 1;
            else geometry_x= as_int (g (j2+1, j3));
            if (g[j3] == '-') geometry_y= as_int (g (j3, N(g))) - 1;
            else geometry_y= as_int (g (j3+1, N(g)));
          }
        }
      }
      else if ((s == "-b") || (s == "-initialize-buffer")) {
        i++;
        if (i<argc) tm_init_buffer_file= url_system (argv[i]);
      }
      else if ((s == "-i") || (s == "-initialize")) {
        i++;
        if (i<argc) tm_init_file= url_system (argv[i]);
      }
      else if ((s == "-v") || (s == "-version")) {
        cout << "\n";
        cout << "TeXmacs version " << TEXMACS_VERSION << "\n";
        cout << "Revision " << get_build_revision () << "\n";
        cout << TEXMACS_COPYRIGHT << "\n";
        cout << "\n";
        exit (0);
      }
      else if ((s == "-p") || (s == "-path")) {
        cout << get_env ("TEXMACS_PATH") << "\n";
        exit (0);
      }
      else if ((s == "-hp") || (s == "-homepath")) {
        cout << get_env ("TEXMACS_HOME_PATH") << "\n";
        exit (0);
      }
      else if ((s == "-bp") || (s == "-binpath")) {
        cout << get_env ("TEXMACS_BIN_PATH") << "\n";
        exit (0);
      }
      else if ((s == "-q") || (s == "-quit"))
        quit_at_end= true;
      else if ((s == "-r") || (s == "-reverse"))
        set_reverse_colors (true);
#if QT_VERSION < 0x060000
      else if (s == "-no-retina") {
        retina_manual= true;
        retina_factor= 1;
        retina_zoom  = 1;
        retina_icons = 1;
        retina_scale = 1.0;
      }
      else if ((s == "-R") || (s == "-retina")) {
        retina_manual= true;
#  ifdef MACOSX_EXTENSIONS
        retina_factor= 2;
        retina_zoom  = 1;
        retina_scale = 1.4;
#  else
        retina_factor= 1;
        retina_zoom  = 2;
        retina_scale = (tm_style_sheet == ""? 1.0: 1.6666);
#  endif
        retina_icons = 2;
      }
      else if (s == "-no-retina-icons") {
        retina_iman  = true;
        retina_icons = 1;
      }
      else if (s == "-retina-icons") {
        retina_iman  = true;
        retina_icons = 2;
      }
#endif
      else if ((s == "-c") || (s == "-convert") || (s == "-C")) {
        i+=2;
        if (i<argc) {
          url in  ("$PWD", argv[i-1]);
          url out ("$PWD", argv[ i ]);
          // a file which could not be loaded (no converter from its
          // format, or a converter which failed, or no file) is not
          // converted: the current buffer would be exported in its place;
          // the next commands still run
          my_init_cmds= my_init_cmds * " " *
            "(when (not (convert-file " * scm_quote (as_string (in)) * " " *
            scm_quote (as_string (out)) * ")) " *
            "(display* \"TeXmacs] could not load \" " *
            scm_quote (as_string (in)) * " \"\\n\"))";
        }
      }
      else if ((s == "-x") || (s == "-execute")) {
        i++;
        if (i<argc) my_init_cmds= (my_init_cmds * " ") * argv[i];
      }
      else if ((s == "-X")) {
        exec_exit= false;
      }
      else if (s == "-mcp") {
        // a headless TeXmacs which serves MCP on its standard input and
        // output (progs/agents/mcp-server.scm); it ends with its input
        exec_exit= false;
        my_init_cmds= my_init_cmds * " (mcp-server-start)";
      }
      else if (s == "-server") set_server ();
      else if (s == "-port") {
        i++;
        if (i<argc) {
          string port_str = argv[i];
          set_server_port (as_int (port_str));
        }
      }
      else if (s == "-reset-server-preferences") {
        set_reset_preferences (true);
      }
      else if (s == "-reset-admin-password") {
        set_reset_admin_password (true);
      }
      else if (s == "-W" || s == "-build-website" ||
	       s == "-U" || s == "-update-website") {
        i+=2;
        if (i<argc) {
	  string cmd= "tmweb-convert-dir";
	  if (s == "-U" || s == "-update-website") cmd = "tmweb-update-dir";
          url in  ("$PWD", argv[i-1]);
          url out ("$PWD", argv[ i ]);
          my_init_cmds= my_init_cmds * " " *
            "(" * cmd * " " * scm_quote (as_string (in)) *
            " " * scm_quote (as_string (out)) * ")";
        }
      }
      else if (s == "-log-file") i++;
      else if ((s == "-Oc") || (s == "-no-char-clipping")) char_clip= false;
      else if ((s == "+Oc") || (s == "-char-clipping")) char_clip= true;
      else if ((s == "-S") || (s == "-setup") ||
               (s == "-delete-cache") || (s == "-delete-font-cache") ||
               (s == "-delete-style-cache") || (s == "-delete-file-cache") ||
               (s == "-delete-doc-cache") || (s == "-delete-plugin-cache") ||
               (s == "-delete-server-data") || (s == "-delete-databases") ||
	       (s == "-headless") || (s == "-H") || s == "-open");
      else if (s == "-tls-no-verify") tls_no_verify= true;
#ifdef USE_CHEZ
      else if (s == "-compile-modules" || s == "-recompile-modules") {
        if (i + 1 < argc && argv[i + 1][0] != '-') i++;
      }
#endif
      else if (s == "-build-manual") {
        // the manual and the test suites quit when they are done
        if (i+1<argc) exec_exit= false;
        if ((++i)<argc)
          extra_init_cmd << "(build-manual "
                         << scm_quote (argv[i]) << " delayed-quit)";
      }
      else if (s == "-reference-suite") {
        if (i+1<argc) exec_exit= false;
        if ((++i)<argc)
          extra_init_cmd << "(build-ref-suite "
                         << scm_quote (argv[i]) << " delayed-quit)";
      }
      else if (s == "-test-suite") {
        if (i+1<argc) exec_exit= false;
        if ((++i)<argc)
          extra_init_cmd << "(run-test-suite "
                         << scm_quote (argv[i]) << " delayed-quit)";
      }
      else if (starts (s, "-psn"));
      else {
        cout << "\n";
        cout << "Options for TeXmacs:\n\n";
        cout << "  -b [file]  Specify scheme buffers initialization file\n";
        cout << "  -C [i] [o] Convert file 'i' into file 'o'\n";
        cout << "  -d         For debugging purposes\n";
        cout << "  -fn [font] Set the default TeX font\n";
        cout << "  -g [geom]  Set geometry of window in pixels\n";
        cout << "  -h         Display this help message\n";
        cout << "  -H         Run TeXmacs in headless mode (also -headless): it quits\n";
        cout << "             after the commands and the files, unless -X is given\n";
        cout << "  -i [file]  Specify scheme initialization file\n";
        cout << "  --mcp      Serve the Model Context Protocol on stdin and stdout\n";
        cout << "  -p         Get the TeXmacs path\n";
        cout << "  -q         Quit after the commands and the files\n";
        cout << "  -r         Reverse video mode\n";
        cout << "  -s         Suppress information messages\n";
        cout << "  -S         Rerun TeXmacs setup program before starting\n";
        cout << "  -v         Display current TeXmacs version\n";
        cout << "  -V         Show some informative messages\n";
        cout << "  -W [i] [o] Recursively convert directory into website\n";
        cout << "  -x [cmd]   Execute scheme command\n";
        cout << "  -X         Do not quit after the commands and the files (headless mode),\n";
        cout << "             e.g. for a script with delayed actions or a server\n";
        cout << "  --tls-no-verify  Skip TLS certificate verification\n";
        cout << "  -Oc        TeX characters bitmap clipping off\n";
        cout << "  +Oc        TeX characters bitmap clipping on (default)\n";
        cout << "\nPlease report bugs to <bugs@texmacs.org>\n";
        cout << "\n";
        exit (0);
      }
    } else {
      string s=argv[i];
      if (DEBUG_STD) debug_boot << "Loading " << s << "...\n";
      url u= url_system (s);
      if (!is_rooted (u)) u= resolve (url_pwd (), "") * u;
      string b= scm_quote (as_string (u));
      // an existing file is named as it is: a*b.tm or a:b.tm (a;b.tm on
      // Windows) is not a pattern nor a list of paths, and ~ or $x in it is
      // not expanded (#905, #1030); other arguments are parsed (a url, a
      // file still to be made)
      string path= s;
#ifdef OS_MINGW
      // (a name from the Explorer is absolute: C:\... or \\server\...; a
      // relative one is in the directory of url_pwd, as u)
      bool is_abs= N(path) >= 2 &&
        ((is_alpha (path[0]) && path[1] == ':') ||
         ((path[0] == '\\' || path[0] == '/') &&
          (path[1] == '\\' || path[1] == '/')));
      if (!is_abs) {
        string pwd= get_env ("PWD");
        path= (pwd == ""? string ("."): pwd) * "\\" * path;
      }
#else
      if (N(path) > 0 && path[0] != '/') {
        // (get_env gives HOME for an unset PWD, as url_pwd: the directory
        // of the process is the one where the name was typed)
        const char* env_pwd= getenv ("PWD");
        string pwd= (env_pwd == NULL)? string (""): string (env_pwd);
        if (pwd == "") {
          char buf[4096];
          if (getcwd (buf, sizeof (buf)) != NULL) pwd= string (buf);
        }
        path= (pwd == ""? string ("."): pwd) * "/" * path;
      }
#endif
      url lit= url_system_literal (path);
      if (u != lit && (is_rooted (lit, "default") || is_rooted (lit, "blank"))
          && is_regular (lit))
        b= "(system-literal->url " * scm_quote (as_system_string (lit)) * ")";
      string cmd= "(load-buffer " * b * " " * where * ")";
      where= " :new-window";
      // with the commands of -x and -c, in the order of the command line
      my_init_cmds= my_init_cmds * " " * cmd;
    }
  } // for (int i...)
  if (flag) debug (DEBUG_FLAG_AUTO, true);
  // End parse command line options

  // in headless mode quit after processing of the command line
  if (headless_mode && exec_exit && !is_server ()) quit_at_end= true;

  // Further options via environment variables
#if QT_VERSION < 0x060000
  if (get_env ("TEXMACS_RETINA") == "off") {
    retina_manual= true;
    retina_factor= 1;
    retina_icons = 1;
    retina_scale = 1.0;
  }
  if (get_env ("TEXMACS_RETINA") == "on") {
    retina_manual= true;
#ifdef MACOSX_EXTENSIONS
    retina_factor= 2;
    retina_zoom  = 1;
    retina_scale = 1.4;
#else
    retina_factor= 1;
    retina_zoom  = 2;
    retina_scale = (tm_style_sheet == ""? 1.0: 1.6666);
#endif
    retina_icons = 2;
  }
  if (get_env ("TEXMACS_RETINA_ICONS") == "off") {
    retina_iman  = true;
    retina_icons = 1;
  }
  if (get_env ("TEXMACS_RETINA_ICONS") == "on") {
    retina_iman  = true;
    retina_icons = 2;
  }
#endif
  // End options via environment variables

#if defined(QTTEXMACS)
  // Further user preferences
  string native= (gui_version () == "qt4"? string ("on"): string ("off"));
  string unify = (gui_version () == "qt4"? string ("on"): string ("off"));
  string mini  = (os_macos ()? string ("off"): string ("on"));
  if (tm_style_sheet != "") mini= "off";
#if (defined(OS_MACOS) && QT_VERSION < 0x060000) || defined(qt_no_fontconfig)
  use_native_menubar = get_preference ("use native menubar", native) == "force";
#else
  use_native_menubar = get_preference ("use native menubar", native) == "on" || get_preference ("use native menubar", native) == "force";
#endif
  use_mini_bars      = get_preference ("use minibars",         mini) == "on";
  // End user preferences
#endif
}
 
/******************************************************************************
* Real main program for encaptulation of guile
******************************************************************************/

void
TeXmacs_main (int argc, char** argv) {

  set_global_options (argc, argv);

  if (DEBUG_STD) debug_boot << "Installing internal plug-ins...\n";
  bench_start ("initialize plugins");
  init_plugins ();
  bench_cumul ("initialize plugins");
  if (DEBUG_STD) debug_boot << "Opening display...\n";
  
  gui_open (argc, argv);
  set_default_font (the_default_font);
  
  { // opening scope for server sv
    if (DEBUG_STD) debug_boot << "Starting server...\n";
#ifdef __EMSCRIPTEN__
    // in the browser the main loop is left by unwinding the stack (see
    // gui_start_loop in the Vue plugin): the server must not be on it
    server& sv= *tm_new<server> ();
    (void) sv;
#else
    server sv;
#endif
#ifdef USE_CHEZ
    if (compile_modules_mode) {
      url script= "$TEXMACS_PATH/../src/Scheme/Chez/compile-texmacs.scm";
      if (compile_modules_script != "") script= url (compile_modules_script);
      cout << "TeXmacs] Executing module compiler: " << concretize (script) << LF;
      exec_file (script);
      // compile-texmacs.scm normally quits itself; here when it raised
      bool ok= as_bool (eval ("(and (top-level-bound? 'compile-modules-succeeded?)"
                              " compile-modules-succeeded?)"));
      exit (ok? 0: 1);
    }
#endif
  
    // append commands to open standard welcome messages if needed
    if (quit_at_end); // no messages before quitting
    else if (install_status == 1) {
      if (DEBUG_STD) debug_boot << "Loading welcome message...\n";
      string cmd= "(load-help-article \"about/welcome/new-welcome\")";
      // FIXME: force to load welcome message into new window
      extra_init_cmd << cmd;
    }
    else if (install_status == 2) {
      if (DEBUG_STD) debug_boot << "Loading upgrade message...\n";
      url u= "tmfs://help/plain/tm/doc/about/changes/changes-recent.en.tm";
      string b= scm_quote (as_string (u));
      string cmd= "(load-buffer " * b * " " * where * ")";
      where= " :new-window";
      extra_init_cmd << cmd;
    }
  
    if (number_buffers () == 0) {
      //FIMXE: the above test is always true since there is no window open yet
      // maybe just remove the test
      if (DEBUG_STD) debug_boot << "Creating 'no name' buffer...\n";
      open_window ();
    }
    extra_init_cmd << "(delayed (:idle 500) (keyboard-focus-on \"canvas\"))"; 
    bench_print ();
    bench_reset ("initialize texmacs");
    bench_reset ("initialize plugins");
    bench_reset ("initialize scheme");
  
    if (DEBUG_STD) debug_boot << "Starting event loop...\n";
    texmacs_started= true;
    if (!disable_error_recovery) install_segfault_handler ();

    // allow docker stop to work
    signal (SIGTERM, clean_exit_on_sigterm);

    // Ignore SIGPIPE: writing to a socket or pipe whose peer has
    // disconnected must not terminate the process (this was killing the
    // server with exit code 141 when a client aborted its TLS connection).
#ifdef SIGPIPE
    signal (SIGPIPE, SIG_IGN);
#endif

    if (is_server () && server_can_start ()) {
      server_start ();
    }
    release_boot_lock ();
    
    // inject scheme commands 
    if (N(extra_init_cmd) > 0) exec_delayed (scheme_cmd (extra_init_cmd));
    // quit after the commands and the files of the command line
    if (quit_at_end) exec_delayed (scheme_cmd ("(quit-TeXmacs)"));
    gui_start_loop ();
  
    if (DEBUG_STD) debug_boot << "Stopping server...\n";
  } // ending scope for server sv
  
  if (DEBUG_STD) debug_boot << "Closing display...\n";
  gui_close ();
      
  if (DEBUG_STD) debug_boot << "Good bye...\n";
}  
  
/******************************************************************************
* Main program
******************************************************************************/

#ifdef OS_MACOS
#include <sys/resource.h>
#endif

void
boot_hacks () {
#ifdef OS_MACOS
// NOTE: under MACOS, there is a limited number of open file descriptors,
// by default 256.  Any open file descriptor can actually count several times
// whenever the files is stored in various chunks on disk.  Hence, the limit
// is easily exceeded, although this situation cannot easily be debugged.
// Our current hack is to allow for at least 4096 open file descriptors.
  rlimit lims;
  getrlimit (RLIMIT_NOFILE, &lims);
  lims.rlim_cur= max ((int) lims.rlim_cur, (int) 4096);
  setrlimit (RLIMIT_NOFILE, &lims);
  //getrlimit (RLIMIT_NOFILE, &lims);
  //printf ("cur: %i\n", lims.rlim_cur);
  //printf ("max: %i\n", lims.rlim_max);
#ifdef MACOSX_EXTENSIONS
  mac_fix_yosemite_bug();
#endif

#ifdef QTTEXMACS
#if defined(MAC_OS_X_VERSION_10_9) || defined(MAC_OS_X_VERSION_10_10)
#if QT_VERSION <= QT_VERSION_CHECK(4,8,5)
  // Work around Qt bug: https://bugreports.qt-project.org/browse/QTBUG-32789
  QFont::insertSubstitution (".Lucida Grande UI", "Lucida Grande");
#endif
#endif
#endif

#endif
}

/******************************************************************************
* Main program
******************************************************************************/

void
immediate_options (int argc, char** argv) {
  // TeXmacs Upsilon has a home of its own (TeXmacs_Upsilon), so that it
  // neither loads what another TeXmacs keeps in ~/.TeXmacs (plugins,
  // progs) nor changes its preferences and caches
  if (get_env ("TEXMACS_HOME_PATH") == "")
#ifdef OS_MINGW
  {
    if (get_env ("HOME") == "")
        set_env ("HOME", get_env("USERPROFILE"));
    set_env ("TEXMACS_HOME_PATH", get_env ("APPDATA") * "\\TeXmacs_Upsilon");
	}
#elif defined(OS_HAIKU)
    set_env ("TEXMACS_HOME_PATH", get_env ("HOME") * "/config/settings/TeXmacs_Upsilon");
#else
    set_env ("TEXMACS_HOME_PATH", get_env ("HOME") * "/.TeXmacs_Upsilon");
#endif
  if (get_env ("TEXMACS_HOME_PATH") == "") return;
  if (get_env ("TEXMACS_SERVER_CERT_DIR") == "")
    set_env ("TEXMACS_SERVER_CERT_DIR",
             get_env ("TEXMACS_HOME_PATH") * "/server");
  for (int i=1; i<argc; i++) {
    string s= argv[i];
    if ((N(s)>=2) && (s(0,2)=="--")) s= s (1, N(s));
    if ((s == "-S") || (s == "-setup")) {
      remove (url ("$TEXMACS_HOME_PATH/system/settings.scm"));
      remove (url ("$TEXMACS_HOME_PATH/system/setup.scm"));
      remove (url ("$TEXMACS_HOME_PATH/system/cache") * url_wildcard ("*"));
      remove (url ("$TEXMACS_HOME_PATH/fonts/font-database.scm"));
      remove (url ("$TEXMACS_HOME_PATH/fonts/font-features.scm"));
      remove (url ("$TEXMACS_HOME_PATH/fonts/font-characteristics.scm"));
      remove (url ("$TEXMACS_HOME_PATH/fonts/error") * url_wildcard ("*"));
    }
    else if (s == "-delete-cache")
      remove (url ("$TEXMACS_HOME_PATH/system/cache") * url_wildcard ("*"));
    else if (s == "-delete-style-cache")
      remove (url ("$TEXMACS_HOME_PATH/system/cache") * url_wildcard ("__*"));
    else if (s == "-delete-font-cache") {
      remove (url ("$TEXMACS_HOME_PATH/system/cache/font_cache.scm"));
      remove (url ("$TEXMACS_HOME_PATH/fonts/font-database.scm"));
      remove (url ("$TEXMACS_HOME_PATH/fonts/font-features.scm"));
      remove (url ("$TEXMACS_HOME_PATH/fonts/font-characteristics.scm"));
      remove (url ("$TEXMACS_HOME_PATH/fonts/error") * url_wildcard ("*"));
    }
    else if (s == "-delete-doc-cache") {
      remove (url ("$TEXMACS_HOME_PATH/system/cache/doc_cache"));
      remove (url ("$TEXMACS_HOME_PATH/system/cache/dir_cache.scm"));
      remove (url ("$TEXMACS_HOME_PATH/system/cache/stat_cache.scm"));
    }
    else if (s == "-delete-file-cache") {
      remove (url ("$TEXMACS_HOME_PATH/system/cache/doc_cache"));
      remove (url ("$TEXMACS_HOME_PATH/system/cache/file_cache"));
      remove (url ("$TEXMACS_HOME_PATH/system/cache/dir_cache.scm"));
      remove (url ("$TEXMACS_HOME_PATH/system/cache/stat_cache.scm"));
    }
    else if (s == "-delete-plugin-cache")
      remove (url ("$TEXMACS_HOME_PATH/system/cache/plugin_cache.scm"));
    else if (s == "-delete-server-data")
      system ("rm -rf", url ("$TEXMACS_HOME_PATH/server"));
    else if (s == "-delete-databases") {
      system ("rm -rf", url ("$TEXMACS_HOME_PATH/system/database"));
      system ("rm -rf", url ("$TEXMACS_HOME_PATH/users"));
    }

    else if (s == "-open" && i + 1 < argc) {
      i++;
#if !defined(OS_MACOS)
      headless_mode= true;
      open_mode= true;
      open_mode_url= string (argv[i]);
#endif
    }

#if defined (QTTEXMACS) || defined (VUETEXMACS) || defined (AQUATEXMACS)
    else if (s == "-headless" || s == "-H" || s == "-C" ||
	     s == "-build-website" || s == "-W" ||
	     s == "-update-website" || s == "-U")
      headless_mode= true;
#endif
    else if (s == "-mcp") {
      headless_mode= true;
      string home= get_env ("TEXMACS_HOME_PATH");
      string sys = home * "/system";
      mkdir (url_system (home));
      mkdir (url_system (sys));
      mcp_stdio_setup (sys * "/mcp.log");
    }
#ifdef USE_CHEZ
    else if (s == "-compile-modules" || s == "-recompile-modules") {
      headless_mode= true;
      compile_modules_mode= true;
      if (s == "-recompile-modules") set_env ("TEXMACS_RECOMPILE_ALL", "1");
      if (i + 1 < argc && argv[i + 1][0] != '-')
        compile_modules_script= argv[++i];
    }
#endif
    else if (s == "-log-file" && i + 1 < argc) {
      i++;
      char* log_file = argv[i];
      tm_ostream logf (log_file);
      if (!logf->is_writable ())
        cerr << "TeXmacs] Error: could not open " << log_file << "\n";
      cout.redirect (logf);
      cerr.redirect (logf);
    }
  }
}

#include <cstdio>

int
texmacs_entrypoint (int argc, char** argv) {
  immediate_options (argc, argv);

#ifdef STACK_SIZE
  struct rlimit limit;

  if (getrlimit(RLIMIT_STACK, &limit) == 0) {
    if (limit.rlim_max < STACK_SIZE) {
      cerr << "Max stack allowed value : " << limit.rlim_max << "\n";
      limit.rlim_cur= limit.rlim_max;
    } else limit.rlim_cur= STACK_SIZE;
    if(setrlimit(RLIMIT_STACK, &limit)) cerr << "Cannot set stack value\n";
  } else cerr << "Cannot get stack value\n";
#endif

  original_path= get_env ("PATH");
  boot_hacks ();
  windows_delayed_refresh (1000000000);
  TeXmacs_init_paths (argc, argv);
  load_user_preferences ();


#ifdef QTTEXMACS
  if (!headless_mode) {
    string scaling = get_user_preference ("gui scaling");
    if (scaling != "default" && scaling != "")
      set_env ("QT_SCALE_FACTOR", scaling);
#if QT_VERSION >= 0x060000
    QGuiApplication::setHighDpiScaleFactorRoundingPolicy
      (Qt::HighDpiScaleFactorRoundingPolicy::Round);
#if defined(OS_GNULINUX) || defined(OS_FREEBSD)
    QApplication::setStyle("fusion");
#endif
#endif
    qtmapp= new QTMApplication (argc, argv);
  }
#endif
#ifdef OS_ANDROID
  init_android();
#endif

#ifndef OS_MINGW
  set_env ("LC_NUMERIC", "POSIX");
#endif
#ifdef MACOSX_EXTENSIONS
  // Reset TeXmacs if Alt is pressed during startup
  if (mac_alternate_startup()) {
    cout << "TeXmacs] Performing setup (Alt on startup)" << LF; 
    remove (url ("$TEXMACS_HOME_PATH/system/settings.scm"));
    remove (url ("$TEXMACS_HOME_PATH/system/setup.scm"));
    remove (url ("$TEXMACS_HOME_PATH/system/cache") * url_wildcard ("*"));
    remove (url ("$TEXMACS_HOME_PATH/fonts/error") * url_wildcard ("*"));    
  }
#endif 

#ifdef QTTEXMACS
  // initialize the Qt application infrastructure
  if (headless_mode)
    qtmcoreapp= new QTMCoreApplication (argc, argv);
  else
    ((QTMApplication*)qtmapp)->load();
#endif

  // Open urls via a single TeXmacs instance
#if !defined(OS_MACOS)  
  if (open_mode) {
    ASSERT (headless_mode, "headless_mode is necessary");
#  ifdef OS_MINGW
    url exe= "$TEXMACS_PATH/bin/texmacs.exe";
#  else
    url exe= "$TEXMACS_PATH/bin/texmacs";
#  endif
    c_string _exe (concretize (exe));
#  if defined(QTTEXMACS)
    string cmd= string ("(load-buffer \"") * open_mode_url
                * string ("\" :confirm-large)");
    if (!send_to_single_instance (cmd))
#  endif
    {
      c_string tmp (open_mode_url);
      execl (_exe, _exe, (const char*) tmp, NULL);
    }
    exit (0);
  }
#endif

  TeXmacs_init_font  ();
#ifdef QTTEXMACS
  if (!headless_mode) {
#  if QT_VERSION >= 0x060000
#    ifndef OS_MACOS
    // (the flat icon of TeXmacs Upsilon, not the chip of the stock TeXmacs)
    tmapp()->set_window_icon("/misc/images/texmacs-vue.svg");
#    endif
#  else
    tmapp()->set_window_icon("/misc/images/texmacs-vue-512.png");
#  endif
  }
#endif
  //cout << "Bench  ] Started TeXmacs\n";
  the_et     = tuple ();
  the_et->obs= ip_observer (path ());
  cache_initialize ();
  bench_start ("initialize texmacs");
  init_texmacs ();
  bench_cumul ("initialize texmacs");
#ifdef ENABLE_TESTS
  test_routines ();
#endif
//#ifdef EXPERIMENTAL
//  test_environments ();
//#endif
  start_scheme (argc, argv, TeXmacs_main);
#ifdef QTTEXMACS
  if (headless_mode)
    delete qtmcoreapp;
  else
    delete qtmapp;
#endif
  return 0;
}
