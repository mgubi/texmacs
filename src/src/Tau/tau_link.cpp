
/******************************************************************************
* MODULE     : tau_link.cpp
* DESCRIPTION: The core of Tau seen from the desktop shell: a process, what
*              it is told and what it says
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifdef TAU_SHELL

#include "Tau/tau_link.hpp"
#include <unistd.h>
#include <signal.h>
#include <fcntl.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
#include <atomic>
#include <map>
#include <mutex>
#include <condition_variable>
#include <thread>
#include <chrono>
#include <algorithm>
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif

static int                     core_in= -1;     // what the core is told
static pid_t                   core_pid= 0;
static std::mutex              frames_lock;
static std::condition_variable frames_came;
static std::deque<core_frame>  frames;
static Uint32                  frame_event= 0;  // wakes the loop of Vue
static bool                    core_gone= false;
// (what waits to be handled, in bytes: past a limit the reader waits for
// the loop of Vue, and the core for the reader, rather than the shell
// growing without end)
static size_t                  queued_bytes= 0;
static std::condition_variable frames_drained;
#define TAU_QUEUE_MAX ((size_t) 256 << 20)
static std::string             wrong;           // why the core is not heard
// the frames which came while something else was waited for
static std::deque<core_frame>  put_aside;

Uint32 core_frame_event () { return frame_event; }

std::string
core_wrong () {
  std::lock_guard<std::mutex> g (frames_lock);
  return wrong;
}

void
core_set_wrong (std::string why) {
  std::lock_guard<std::mutex> g (frames_lock);
  if (wrong == "") wrong= why;
}

/******************************************************************************
* The frames
******************************************************************************/

// The frames which may come, and how long one may be: anything else is a
// core which is wrong (another program, or a stream which lost its place),
// and nothing more of it is read
static bool
frame_known (const char* tag, uint32_t len) {
  static const char* tags[]= { "HELO", "VIEW", "JSON", "PANT", "PONG", "DLST" };
  bool known= false;
  for (const char* t : tags) known= known || !memcmp (tag, t, 4);
  return known && len <= ((uint32_t) 1 << 30);
}

// A whole picture of a view makes those which wait before it for the same
// view useless: they are dropped, and the frames do not pile up when the
// core draws faster than they are shown
static bool
whole_paint (const core_frame& f, int32_t& view) {
  if (strcmp (f.tag, "PANT") || f.body.size () < PANT_HEAD) return false;
  int32_t n[16];
  memcpy (n, f.body.data (), PANT_HEAD);
  view= n[0];
  return n[4] == 0 && n[5] == 0 && n[6] == n[2] && n[7] == n[3];
}

static bool
paint_of (const core_frame& f, int32_t view) {
  if (strcmp (f.tag, "PANT") || f.body.size () < PANT_HEAD) return false;
  int32_t v;
  memcpy (&v, f.body.data (), 4);
  return v == view;
}

static bool
read_all (int fd, void* data, size_t n) {
  char* p= (char*) data;
  while (n > 0) {
    ssize_t r= read (fd, p, n);
    if (r < 0 && errno == EINTR) continue;
    if (r <= 0) return false;
    p += r; n -= (size_t) r;
  }
  return true;
}

// One event wakes the loop of Vue for all the frames which came meanwhile
// (one for each frame filled the queue of SDL when the loop was slow)
static std::atomic<bool> frame_woken (false);

static void
wake_loop () {
  if (frame_woken.exchange (true)) return;
  SDL_Event e; SDL_zero (e); e.type= frame_event;
  SDL_PushEvent (&e);
}

bool
core_is_gone () {
  std::lock_guard<std::mutex> g (frames_lock);
  return core_gone;
}

static void
core_reader (int fd) {
  while (true) {
    char head[8];
    if (!read_all (fd, head, 8)) break;
    uint32_t len;
    memcpy (&len, head + 4, 4);
    if (!frame_known (head, len)) {
      core_set_wrong ("it said something which is not a frame of Tau");
      // (what it says next is read and dropped: a core which waited to
      // write could not save its documents as it is asked to end)
      char sink[65536];
      while (true) {
        ssize_t r= read (fd, sink, sizeof (sink));
        if (r < 0 && errno == EINTR) continue;
        if (r <= 0) break;
      }
      break;
    }
    core_frame f;
    memcpy (f.tag, head, 4); f.tag[4]= 0;
    f.body.resize (len);
    if (len > 0 && !read_all (fd, f.body.data (), len)) break;
    {
      std::lock_guard<std::mutex> g (frames_lock);
      int32_t view;
      if (whole_paint (f, view))
        for (auto it= frames.begin (); it != frames.end (); )
          if (paint_of (*it, view)) {
            queued_bytes -= std::min (queued_bytes, it->body.size ());
            it= frames.erase (it);
          }
          else ++it;
      queued_bytes += f.body.size ();
      frames.push_back (std::move (f));
    }
    frames_came.notify_all ();
    wake_loop ();
    {
      std::unique_lock<std::mutex> g (frames_lock);
      frames_drained.wait (g, [] { return queued_bytes <= TAU_QUEUE_MAX; });
    }
  }
  {
    std::lock_guard<std::mutex> g (frames_lock);
    core_gone= true;
  }
  frames_came.notify_all ();
  wake_loop ();
}

void
core_take_frames (std::deque<core_frame>& got, bool& gone) {
  frame_woken= false;
  std::lock_guard<std::mutex> g (frames_lock);
  got.swap (put_aside);
  for (core_frame& f : frames) got.push_back (std::move (f));
  frames.clear ();
  queued_bytes= 0;
  frames_drained.notify_all ();
  gone= core_gone;
}

bool
core_json_parts (const core_frame& f, std::string& kind, std::string& part,
                 const char*& json, size_t& n) {
  // (the kind, the part and the description, each ended by a zero: a
  // frame without the two zeros is none)
  if (strcmp (f.tag, "JSON") || f.body.empty ()) return false;
  const char* start= (const char*) f.body.data ();
  const char* stop= start + f.body.size ();
  const char* z1= (const char*) memchr (start, 0, f.body.size ());
  if (z1 == NULL) return false;
  const char* z2= (const char*) memchr (z1 + 1, 0, (size_t) (stop - z1 - 1));
  if (z2 == NULL) return false;
  kind= std::string (start, z1);
  part= std::string (z1 + 1, z2);
  json= z2 + 1;
  n= (size_t) (stop - json);
  return true;
}

/******************************************************************************
* What the core is told
******************************************************************************/

// What the core is told goes through a thread of its own: the loop of
// Vue never waits for a core which is busy and does not read (a long paste
// filled the pipe and froze the window), and a line is always written
// whole (one which was cut short was glued to the next one)
static std::mutex              said_lock;
static std::condition_variable said_came;
static std::deque<std::string> said;
static Uint64                  said_at= 0;      // when the last thing was told

Uint64 core_said_at () { return said_at; }

static void
core_writer (int fd) {
  while (true) {
    std::string line;
    {
      std::unique_lock<std::mutex> g (said_lock);
      said_came.wait (g, [] { return !said.empty (); });
      line= std::move (said.front ());
      said.pop_front ();
    }
    const char* p= line.data (); size_t n= line.size ();
    while (n > 0) {
      ssize_t r= write (fd, p, n);
      if (r < 0 && (errno == EINTR || errno == EAGAIN)) continue;
      if (r <= 0) return; // (the core is gone: the reader sees it too)
      p += r; n -= (size_t) r;
    }
  }
}

void
core_say (std::string line) {
  if (core_in < 0) return;
  // (a line is one message: what would cut it is not sent)
  for (char& c : line) if (c == '\n' || c == '\r') c= ' ';
  static bool debug= (getenv ("TAU_SHELL_DEBUG") != NULL);
  static bool moves= debug && !strcmp (getenv ("TAU_SHELL_DEBUG"), "2");
  if (debug && line != "ping busy" && (moves || line.find (" move ") == std::string::npos))
    fprintf (stderr, "tau_shell] > %s\n", line.c_str ());
  if (line != "ping busy") said_at= SDL_GetTicks ();
  line.push_back ('\n');
  {
    std::lock_guard<std::mutex> g (said_lock);
    said.push_back (std::move (line));
  }
  said_came.notify_one ();
}

std::string
core_escaped (std::string s) {
  std::string r;
  for (char c : s)
    if (c == '\n') r += "\\n";
    else if (c == '\r') r += "\\r";
    else if (c == '\\') r += "\\\\";
    else r.push_back (c);
  return r;
}

/******************************************************************************
* The contents of a submenu, waited for
******************************************************************************/

// The requests for the contents of a submenu which were not answered yet:
// the core answers each, in order, and only the last answer is the one to
// show (an earlier one which came late has numbers which the core forgot
// when it answered the next)
static std::map<int,int> expand_asked;

bool
core_contents_answer (int number) {
  int left= expand_asked[number] - 1;
  if (left <= 0) expand_asked.erase (number);
  else expand_asked[number]= left;
  return left <= 0;
}

bool
core_wait_contents (int number, int wait_ms, std::string& json) {
  expand_asked[number]++;
  core_say ("expand " + std::to_string (number));
  std::string part= std::to_string (number);
  auto until= std::chrono::steady_clock::now () +
              std::chrono::milliseconds (wait_ms);
  while (true) {
    std::unique_lock<std::mutex> g (frames_lock);
    while (!frames.empty ()) {
      core_frame f= std::move (frames.front ());
      frames.pop_front ();
      queued_bytes -= std::min (queued_bytes, f.body.size ());
      frames_drained.notify_all ();
      std::string kind, fpart;
      const char* js; size_t n;
      if (core_json_parts (f, kind, fpart, js, n) &&
          kind == "contents" && fpart == part) {
        if (core_contents_answer (number)) {
          json= std::string (js, n);
          return true;
        }
        continue; // (an earlier answer for the same submenu: dropped)
      }
      put_aside.push_back (std::move (f));
    }
    if (core_gone ||
        frames_came.wait_until (g, until) == std::cv_status::timeout)
      return false;
  }
}

/******************************************************************************
* The process
******************************************************************************/

void
shell_exit (int code) {
  fflush (stdout); fflush (stderr);
  _exit (code);
}

bool
core_start (std::string prog, int argc, char** argv) {
  int in_pipe[2], out_pipe[2];
  if (pipe (in_pipe) != 0) return false;
  if (pipe (out_pipe) != 0) { close (in_pipe[0]); close (in_pipe[1]); return false; }
  signal (SIGPIPE, SIG_IGN);
  // (the ends which stay here are not for the programs which are started
  // later, the one which shows a PDF: with them it kept the core alive
  // after the shell had gone)
  fcntl (in_pipe[1], F_SETFD, FD_CLOEXEC);
  fcntl (out_pipe[0], F_SETFD, FD_CLOEXEC);
  // The arguments and the environment of the core, made before fork: the
  // child of a program with threads (SDL's) may only do what is safe in a
  // signal handler until it runs the core (no allocation, no setenv)
  std::vector<std::string> env;
  env.push_back ("TAU_FD=" + std::to_string (out_pipe[1]));
  env.push_back ("TAU_DESKTOP=1");
  // the machine, for the shortcuts of the core (default_look_and_feel in
  // basic.cpp); elsewhere the core looks at the desktop itself
#if defined(__APPLE__)
  if (getenv ("TEXMACS_WEB_PLATFORM") == NULL) env.push_back ("TEXMACS_WEB_PLATFORM=macos");
#elif defined(_WIN32)
  if (getenv ("TEXMACS_WEB_PLATFORM") == NULL) env.push_back ("TEXMACS_WEB_PLATFORM=windows");
#endif
  extern char** environ;
  for (char** e= environ; *e != NULL; e++)
    if (strncmp (*e, "TAU_FD=", 7) && strncmp (*e, "TAU_DESKTOP=", 12))
      env.push_back (*e);
  std::vector<char*> envp, args;
  for (std::string& e : env) envp.push_back ((char*) e.c_str ());
  envp.push_back (NULL);
  args.push_back ((char*) prog.c_str ());
  for (int i= 1; i < argc; i++) args.push_back (argv[i]);
  args.push_back (NULL);
  core_pid= fork ();
  if (core_pid < 0) {
    close (in_pipe[0]); close (in_pipe[1]);
    close (out_pipe[0]); close (out_pipe[1]);
    return false;
  }
  if (core_pid == 0) {
    // (a group of its own: Control-C in the terminal is for the shell,
    // which asks the core to quit; the core is not killed with it)
    setpgid (0, 0);
    dup2 (in_pipe[0], 0);
    if (in_pipe[0] != 0) close (in_pipe[0]);
    close (in_pipe[1]); close (out_pipe[0]);
    execve (prog.c_str (), args.data (), envp.data ());
    _exit (127);
  }
  close (in_pipe[0]); close (out_pipe[1]);
  core_in= in_pipe[1];
  frame_event= SDL_RegisterEvents (1);
  std::thread (core_reader, out_pipe[0]).detach ();
  std::thread (core_writer, core_in).detach ();
  return true;
}

bool
core_alive (int& status, bool& known) {
  known= false;
  if (core_pid <= 0) return false;
  pid_t r= waitpid (core_pid, &status, WNOHANG);
  if (r == core_pid) { known= true; core_pid= 0; return false; }
  return r == 0;
}

void
core_kill () {
  if (core_pid > 0) { kill (core_pid, SIGKILL); waitpid (core_pid, NULL, 0); }
}

static std::string shell_path; // (the shell, to start it again)
static char**      shell_argv= NULL;

void
shell_remember (char** argv) {
  shell_argv= argv;
  // (the shell as the system knows it: argv[0] may be a name which was
  // looked up in PATH)
  char self[4096];
  self[0]= 0;
#ifdef __APPLE__
  uint32_t size= sizeof (self);
  if (_NSGetExecutablePath (self, &size) != 0) self[0]= 0;
#else
  ssize_t n= readlink ("/proc/self/exe", self, sizeof (self) - 1);
  self[n > 0? n: 0]= 0;
#endif
  char* real= realpath (self[0] != 0? self: argv[0], NULL);
  if (real != NULL) { shell_path= real; free (real); }
}

// The core ended. Quitting (with the menu, or when the window was closed)
// it ends well, and so does the shell; otherwise the user is told, and may
// start Tau again. A core which is wrong (another version) is not used.
void
core_ended (int status, bool known, bool hello) {
  std::string why= core_wrong ();
  if (why != "") {
    if (core_pid > 0 && hello) {
      // A core which spoke as it should and then went wrong may have
      // documents which are not saved: it is asked to end (it saves them
      // aside first) and only killed if it does not
      kill (core_pid, SIGTERM);
      for (int i= 0; i < 1000 && waitpid (core_pid, NULL, WNOHANG) == 0; i++)
        usleep (10000);
    }
    if (core_pid > 0 && waitpid (core_pid, NULL, WNOHANG) == 0) {
      kill (core_pid, SIGKILL); waitpid (core_pid, NULL, 0); }
    std::string text= "The core of Tau (" + std::string (getenv ("TAU_CORE") == NULL?
      "tau_core": getenv ("TAU_CORE")) + ") cannot be used: " + why + ".";
    fprintf (stderr, "tau_shell] %s\n", text.c_str ());
    SDL_ShowSimpleMessageBox (SDL_MESSAGEBOX_ERROR, "Tau", text.c_str (), NULL);
    shell_exit (1);
  }
  if (known && WIFEXITED (status) && WEXITSTATUS (status) == 0) {
    printf ("tau_shell] the core stopped\n");
    shell_exit (0);
  }
  // (3: asked to end by a signal, it saved the documents aside first)
  bool asked= known && WIFEXITED (status) && WEXITSTATUS (status) == 3;
  std::string how= !known? std::string ("for a reason which is not known"):
    asked? std::string ("it was asked to end"):
    WIFSIGNALED (status)? "on the signal " + std::to_string (WTERMSIG (status)):
    "with the status " + std::to_string (WEXITSTATUS (status));
  std::string text= asked?
    "The core of Tau was asked to end.\n\n"
    "The documents which were not saved were saved aside: those with a "
    "name are proposed when they are opened again, those without one are "
    "opened again at the next start.":
    "The core of Tau stopped unexpectedly (" + how + ").\n\n"
    "The documents which were auto-saved are proposed when they are opened "
    "again; what was changed since may be lost.";
  fprintf (stderr, "tau_shell] the core stopped %s\n", how.c_str ());
  const SDL_MessageBoxButtonData buttons[]= {
    { SDL_MESSAGEBOX_BUTTON_ESCAPEKEY_DEFAULT, 0, "Quit" },
    { SDL_MESSAGEBOX_BUTTON_RETURNKEY_DEFAULT, 1, "Start again" } };
  SDL_MessageBoxData box;
  SDL_zero (box);
  box.flags= SDL_MESSAGEBOX_ERROR;
  box.title= "Tau";
  box.message= text.c_str ();
  box.numbuttons= 2;
  box.buttons= buttons;
  int chosen= 0;
  if (SDL_ShowMessageBox (&box, &chosen) && chosen == 1 &&
      shell_path != "" && shell_argv != NULL) {
    // (the descriptors of the shell are closed in the new one: its ends of
    // the pipes are, the windows go with the program, and so are the
    // others: the new program has its own)
    for (int fd= 3; fd < 1024; fd++) fcntl (fd, F_SETFD, FD_CLOEXEC);
    execv (shell_path.c_str (), shell_argv);
    fprintf (stderr, "tau_shell] cannot start again\n");
  }
  shell_exit (1);
}

#endif // TAU_SHELL
