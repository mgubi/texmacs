
/******************************************************************************
* MODULE     : pipe_link.cpp
* DESCRIPTION: TeXmacs links by pipes
* COPYRIGHT  : (C) 2000  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "basic.hpp"

#if !(defined (QTTEXMACS) && (defined (OS_MINGW) || defined (QTPIPES)))

#include "tm_link.hpp"
#include "socket_notifier.hpp"
#include "sys_utils.hpp"
#include "hashset.hpp"
#include "iterator.hpp"
#include "array.hpp"
#include "tm_timer.hpp"
#include "analyze.hpp"
#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#ifndef OS_MINGW
#include <unistd.h>
#include <signal.h>
#include <sys/wait.h>
#include <errno.h>
#include <fcntl.h>
#else
#include "windows_process.hpp"
#endif
#if !defined(__APPLE__) && !defined(__FreeBSD__)
#include <malloc.h>
#endif

hashset<pointer> pipe_link_set;
void pipe_callback (void *obj, void *info);
extern char **environ;
void close_all_cmdlines ();
void process_all_cmdlines ();

// the links of the requests (request_link.cpp: the application's), which
// are processed and closed with the pipes once one was made
static void (*process_requests) ()= NULL;
static void (*close_requests) ()= NULL;

void
set_request_links (void (*process) (), void (*close) ()) {
  process_requests= process;
  close_requests= close;
}

#define STDIN 0
#define STDOUT 1
#define STDERR 2
#define IN 0
#define OUT 1
#define TERMCHAR '\1'

/******************************************************************************
* The pipe_link class
******************************************************************************/

struct pipe_link_rep: tm_link_rep {
  string cmd;           // command for launching the pipe
  int    pid;           // process identifier of the child
  int    pp_in [2];     // for data going to the child
  int    pp_out[2];     // for data coming from the child
  int    pp_err[2];     // for error messages coming from the child
  int    in;            // file descriptor for data going to the child
  int    out;           // file descriptor for data coming from the child
  int    err;           // file descriptor for errors coming from the child

  string outbuf;        // pending output from plugin
  string errbuf;        // pending errors from plugin
  bool   blocking;      // write waits until all is written (the default)
  string inbuf;         // input not taken by the child yet (not blocking)
  int    inpos;         // from inbuf [inpos]

  socket_notifier snout, snerr;
#ifdef OS_MINGW
  // On Windows (the builds without Qt), the child is a windows_process,
  // as for cmdline_link: its output and errors are read by threads in the
  // background, which the main loop polls (poll_pipe_links), there being
  // no notifiers for pipes
  windows_process proc;
#endif
  
public:
  pipe_link_rep (string cmd);
  ~pipe_link_rep ();

  string  start ();
  void    write (string s, int channel);
  string& watch (int channel);
  string  read (int channel);
  void    listen (int msecs);
  void    interrupt ();
  void    stop ();
  void    set_blocking_write (bool b);
  bool    pending_write ();

  void    feed (int channel);
  void    flush_input (int msecs);
  void    close_fds ();
  void    close_pipes ();
  void    close_err ();
};

pipe_link_rep::pipe_link_rep (string cmd2): cmd (cmd2) {
  pipe_link_set->insert ((pointer) this);
  in     = pp_in [0]= pp_in [1]= -1;
  out    = pp_out[0]= pp_out[1]= -1;
  err    = pp_err[0]= pp_err[1]= -1;
  outbuf = "";
  errbuf = "";
  blocking= true;
  inbuf  = "";
  inpos  = 0;
  alive  = false;
  pid    = -1;  // no process yet: terminate_child does nothing
}

pipe_link_rep::~pipe_link_rep () {
  stop ();
  pipe_link_set->remove ((pointer) this);
}

tm_link
make_pipe_link (string cmd) {
  return tm_new<pipe_link_rep> (cmd);
}

#ifndef OS_MINGW
// The children which were asked to terminate and have not ended yet: they
// are killed when their time is up (see reap_ending_children)
static array<int>    ending_pid;
static array<bool>   ending_reaped;
static array<time_t> ending_kill_at;

static bool
child_ended (int pid, bool& reaped) {
  // The whole group is waited for, not only the child: a wrapper script
  // often runs the program as a child of its own (without exec), and stops
  // at once on SIGTERM while the program still cleans up
  if (!reaped && waitpid (pid, NULL, WNOHANG) != 0) reaped= true;
  return reaped && killpg (pid, 0) == -1;
}

static void
kill_child (int pid, bool reaped) {
  // (the group may have ended during the last pause: its number may then
  // be another group's, unless the child is not reaped yet; EPERM: a
  // member which we may not signal)
  if (killpg (pid, 0) == 0 || errno == EPERM) killpg (pid, SIGKILL);
  if (!reaped) waitpid (pid, NULL, 0);
}

static pid_t ending_owner= 0;  // the process of TeXmacs (not a fork of it)

static void
kill_ending_children () {
  // at an exit which skips close_all_pipes (exit from Scheme): what is left
  // is killed at once, without waiting until its time is up
  if (getpid () != ending_owner) return;
  for (int i=0; i<N(ending_pid); i++) {
    bool reaped= ending_reaped[i];
    if (!child_ended (ending_pid[i], reaped))
      kill_child (ending_pid[i], reaped);
  }
  ending_pid    = array<int> ();
  ending_reaped = array<bool> ();
  ending_kill_at= array<time_t> ();
}

static void
terminate_child (int pid) {
  // no process (fork failed, or none was made): killpg (-1, ...) fails, and
  // kill (-1, SIGKILL) below would kill every process of the user
  if (pid <= 0) return;
  // Ask the process group of the child to terminate, give it up to 2 s to
  // do so, and kill what is left of it otherwise. Only the first 50 ms are
  // waited for here: a program which takes longer (or ignores SIGTERM) is
  // killed and reaped later by reap_ending_children, so that the interface
  // is not blocked meanwhile
  if (-1 != killpg (pid, SIGTERM)) {
    bool reaped= false;
    int  polls = 5;
    for (int i=0; i<polls; i++) {
      if (child_ended (pid, reaped)) return;
      usleep (10000);
    }
    if (ending_owner == 0) {
      ending_owner= getpid ();
      atexit (kill_ending_children);
    }
    ending_pid     << pid;
    ending_reaped  << reaped;
    ending_kill_at << (texmacs_time () + 2000 - 10 * polls);
  }
  else {
    kill (pid, SIGKILL);
    waitpid (pid, NULL, 0);
  }
}

static void
reap_ending_children (bool wait) {
  // the children of terminate_child which have ended are reaped, those whose
  // time is up are killed; @wait: wait for them all (at the exit)
  array<int>    pids;
  array<bool>   reapeds;
  array<time_t> kill_ats;
  for (int i=0; i<N(ending_pid); i++) {
    int  pid   = ending_pid[i];
    bool reaped= ending_reaped[i];
    if (wait)
      while (!child_ended (pid, reaped) &&
             texmacs_time () - ending_kill_at[i] < 0)
        usleep (10000);
    if (child_ended (pid, reaped)) continue;
    if (wait || texmacs_time () - ending_kill_at[i] >= 0)
      kill_child (pid, reaped);
    else {
      pids     << pid;
      reapeds  << reaped;
      kill_ats << ending_kill_at[i];
    }
  }
  ending_pid    = pids;
  ending_reaped = reapeds;
  ending_kill_at= kill_ats;
}
#endif

void
pipe_link_rep::close_fds () {
#ifndef OS_MINGW
  if (in  != -1) { close (in ); in = -1; }
  if (out != -1) { close (out); out= -1; }
  if (err != -1) { close (err); err= -1; }
#endif
}

void
pipe_link_rep::close_pipes () {
  // the descriptors of the pipes which start has not handed over yet
#ifndef OS_MINGW
  int* fds[3]= { pp_in, pp_out, pp_err };
  for (int i= 0; i < 3; i++)
    for (int j= 0; j < 2; j++)
      if (fds[i][j] >= 0) { close (fds[i][j]); fds[i][j]= -1; }
#endif
}

void
pipe_link_rep::close_err () {
  // the end of the errors of a live child, which may close its stderr and
  // go on (exec 2>/dev/null): only that pipe is closed
#ifndef OS_MINGW
  remove_notifier (snerr);
  if (err != -1) { close (err); err= -1; }
#endif
}

void
close_all_pipes () {
#ifndef OS_MINGW
  iterator<pointer> it= iterate (pipe_link_set);
  while (it->busy()) {
    pipe_link_rep* con= (pipe_link_rep*) it->next();
    if (con->alive) {
      // (all are asked to terminate first, then waited for together: at
      // most about 2 s in all, not 2 s for each)
      terminate_child (con->pid);
      con->alive= false;
      remove_notifier (con->snout);
      remove_notifier (con->snerr);
      con->close_fds ();
    }
  }
  reap_ending_children (true);
#else
  iterator<pointer> it= iterate (pipe_link_set);
  while (it->busy()) {
    pipe_link_rep* con= (pipe_link_rep*) it->next();
    if (con->alive) {
      con->proc.terminate (0);
      con->alive= false;
    }
  }
#endif
  close_all_cmdlines ();
  if (close_requests != NULL) close_requests ();
}

#ifdef OS_MINGW
static void
poll_pipe_links () {
  // what the threads of the live children have read, as pipe_callback does
  // on Unix when perform_select finds a pipe readable: it is taken, and
  // the data processor of the link is called
  iterator<pointer> it= iterate (pipe_link_set);
  while (it->busy()) {
    pipe_link_rep* con= (pipe_link_rep*) it->next();
    if (!con->alive || !con->proc.wait (0)) continue;
    int nout= N(con->outbuf), nerr= N(con->errbuf);
    con->feed (LINK_OUT);
    // (the end of the child is news too, without data: the connection
    // then sees that the link is dead, as after pipe_callback on Unix)
    bool news= N(con->outbuf) != nout || N(con->errbuf) != nerr ||
               !con->alive;
    if (news && !is_nil (con->feed_cmd)) con->feed_cmd->apply ();
  }
}
#endif

void
reap_pipe_children () {
  // (called at each turn of the main loop of the builds without Qt)
#ifndef OS_MINGW
  if (N(ending_pid) > 0) reap_ending_children (false);
#else
  poll_pipe_links ();
#endif
}

void
process_all_pipes () {
  reap_pipe_children ();
  iterator<pointer> it= iterate (pipe_link_set);
  while (it->busy()) {
    pipe_link_rep* con= (pipe_link_rep*) it->next();
    if (con->alive) con->apply_command ();
  }
  process_all_cmdlines ();
  if (process_requests != NULL) process_requests ();
}

/******************************************************************************
* Routines for pipe_links
******************************************************************************/


string
pipe_link_rep::start () {
#ifndef OS_MINGW
  reap_pipe_children ();
  if (alive) return "busy";
  if (DEBUG_AUTO) debug_io << "Launching '" << cmd << "'\n";
#ifdef __EMSCRIPTEN__
  // a page has no processes: fork fails, and the pipes, taken for those of
  // a live program, were read again and again (the page froze)
  return "Error: the programs of the plugins do not run in the browser";
#else
  if (!pipe_program_found (cmd)) {
    if (DEBUG_IO) debug_io << "Error: cannot start '" << cmd << "'\n";
    return "Error: cannot start application";
  }

  int* fds[3]= { pp_in, pp_out, pp_err };
  for (int i= 0; i < 3; i++)
    if (pipe (fds[i]) != 0) {
      fds[i][0]= fds[i][1]= -1;
      close_pipes ();
      return "Error: cannot start '" * cmd * "' (no pipes)";
    }
  // the ends of TeXmacs are closed in the programs which it starts later
  // (other plugins, which would otherwise keep these pipes open)
  fcntl (pp_in [OUT], F_SETFD, FD_CLOEXEC);
  fcntl (pp_out[IN ], F_SETFD, FD_CLOEXEC);
  fcntl (pp_err[IN ], F_SETFD, FD_CLOEXEC);
  // the command for sh, made before fork: the child of a process with
  // threads may only call async-signal-safe functions (no allocation)
  c_string _cmd (cmd);
  char* argv[4];
  argv[0]= const_cast<char*> ("sh");
  argv[1]= const_cast<char*> ("-c");
  argv[2]= _cmd;
  argv[3]= NULL;
  pid= fork ();
  if (pid < 0) { // no process: not a live program
    close_pipes ();
    return "Error: cannot start '" * cmd * "'";
  }
  if (pid==0) { // the child
    setsid();
    // an interrupt is not ignored in the plugin (a TeXmacs started with
    // SIGINT ignored, as by `sh ... &', would pass that on)
    signal (SIGINT, SIG_DFL);
    signal (SIGQUIT, SIG_DFL);
    close (pp_in  [OUT]);
    close (pp_out [IN ]);
    close (pp_err [IN ]);
    dup2  (pp_in  [IN ], STDIN );
    close (pp_in  [IN ]);
    dup2  (pp_out [OUT], STDOUT);
    close (pp_out [OUT]);
    dup2  (pp_err [OUT], STDERR);
    close (pp_err [OUT]);
    execve ("/bin/sh", argv, environ);
    _exit (127);
  }
  else { // the main process
    in = pp_in  [OUT];
    close (pp_in [IN]);
    out= pp_out [IN ];
    close (pp_out [OUT]);
    err= pp_err [IN ];
    close (pp_err [OUT]);
    // (handed over: the numbers are not kept, so never closed again)
    pp_in[0]= pp_in[1]= pp_out[0]= pp_out[1]= pp_err[0]= pp_err[1]= -1;

    alive= true;
    if (!blocking) set_blocking_write (false);
    snout = socket_notifier (out, &pipe_callback, this, NULL);
    snerr = socket_notifier (err, &pipe_callback, this, NULL);
    add_notifier (snout);
    add_notifier (snerr);
    
    if (/* !banner */ true) return "ok";
    else {
      int r;
      char outbuf[1024];
      r= ::read (out, outbuf, 1024);
      if (r == 1 && outbuf[0] == TERMCHAR) return "ok";
      alive= false;
      terminate_child (pid);
      remove_notifier (snout);
      remove_notifier (snerr);
      close_fds ();
      if (r == -1) return "Error: the application does not reply";
      else
        return "Error: the application did not send its usual startup banner";
    }
  }
#endif
#else
  if (alive) return "busy";
  if (DEBUG_AUTO) debug_io << "Launching '" << cmd << "'\n";
  // the command is that of a program and its arguments, in the conventions
  // of Windows, as the Qt pipes (QTMPipeLink::launchCmd) take it; the
  // process and all it starts are in a job of their own, which stop ends
  if (!proc.start (std::string (&cmd[0], N(cmd)), false, true)) {
    if (DEBUG_IO)
      debug_io << "Error: cannot start '" << cmd << "': "
               << string (proc.error ().c_str ()) << "\n";
    return "Error: cannot start application";
  }
  outbuf= ""; errbuf= ""; inbuf= ""; inpos= 0;
  alive= true;
  return "ok";
#endif
}

static string
debug_io_string (string s) {
  int i, n= N(s);
  string r;
  for (i=0; i<n; i++) {
    unsigned char c= (unsigned char) s[i];
    if (c == DATA_BEGIN) r << "[BEGIN]";
    else if (c == DATA_END) r << "[END]";
    else if (c == DATA_ABORT) r << "[ABORT]";
    else if (c == DATA_COMMAND) r << "[COMMAND]";
    else if (c == DATA_ESCAPE) r << "[ESCAPE]";
    else r << s[i];
  }
  return r;
}

void
pipe_link_rep::write (string s, int channel) {
#ifndef OS_MINGW
  if ((!alive) || (channel != LINK_IN)) return;
  if (DEBUG_IO) debug_io << "[INPUT]" << debug_io_string (s);
  if (!blocking) {
    // (what the child does not take at once is written at the next turns
    // of the loop: see pending_write; a child which reads no more costs
    // no wait at each write)
    inbuf << s;
    flush_input (0);
    return;
  }
  // (a write may take a part only, or be interrupted by a signal)
  c_string _s (s);
  const char* p= _s;
  int n= N(s), done= 0;
  while (done < n) {
    ssize_t r= ::write (in, p + done, n - done);
    if (r > 0) done += r;
    else if (r < 0 && errno == EINTR) continue;
    else {
      io_error << "Write failed for '" << cmd << "'\n";
      break;
    }
  }
#else
  if ((!alive) || (channel != LINK_IN)) return;
  if (DEBUG_IO) debug_io << "[INPUT]" << debug_io_string (s);
  // (blocks while the pipe is full, until the child reads: the writes
  // which do not block are not done on Windows, see set_blocking_write)
  if (N(s) > 0 && !proc.write (std::string (&s[0], N(s))))
    io_error << "Write failed for '" << cmd << "'\n";
#endif
}

void
pipe_link_rep::set_blocking_write (bool b) {
#ifndef OS_MINGW
  blocking= b;
  if (alive && in != -1) {
    int fl= fcntl (in, F_GETFL);
    fcntl (in, F_SETFL, b? (fl & ~O_NONBLOCK): (fl | O_NONBLOCK));
  }
#else
  (void) b;
#endif
}

void
pipe_link_rep::flush_input (int msecs) {
  // writes what the child takes of inbuf, waiting at most msecs for it to
  // take more; its output is read meanwhile (a child which waits until it
  // can write would otherwise never read)
#ifndef OS_MINGW
  time_t wait_until= texmacs_time () + msecs;
  while (alive && inpos < N(inbuf)) {
    ssize_t r= ::write (in, &(inbuf[inpos]), N(inbuf) - inpos);
    if (r > 0) { inpos += r; continue; }
    if (r < 0 && errno == EINTR) continue;
    if (r < 0 && errno != EAGAIN && errno != EWOULDBLOCK) {
      io_error << "Write failed for '" << cmd << "'\n";
      inpos= N(inbuf);
      break;
    }
    time_t left= wait_until - texmacs_time ();
    if (left <= 0) break;
    fd_set rfds, wfds;
    FD_ZERO (&rfds);
    FD_ZERO (&wfds);
    FD_SET (out, &rfds);
    if (err != -1) FD_SET (err, &rfds);
    FD_SET (in, &wfds);
    struct timeval tv;
    tv.tv_sec  = left / 1000;
    tv.tv_usec = 1000 * (left % 1000);
    int nr= select (max (in, max (out, err)) + 1, &rfds, &wfds, NULL, &tv);
    if (nr > 0 && FD_ISSET (out, &rfds)) feed (LINK_OUT);
    if (alive && nr > 0 && err != -1 && FD_ISSET (err, &rfds))
      feed (LINK_ERR);
  }
  if (inpos >= N(inbuf)) { inbuf= ""; inpos= 0; }
  else if (inpos >= 65536) { inbuf= inbuf (inpos, N(inbuf)); inpos= 0; }
#else
  (void) msecs;
#endif
}

bool
pipe_link_rep::pending_write () {
  return alive && inpos < N(inbuf);
}

void
pipe_link_rep::feed (int channel) {
#ifndef OS_MINGW
  if ((!alive) || ((channel != LINK_OUT) && (channel != LINK_ERR))) return;
  int r;
  char tempout[1024];
  if (channel == LINK_ERR && err == -1) return;
  if (channel == LINK_OUT) r = ::read (out, tempout, 1024);
  else r = ::read (err, tempout, 1024);
  // NOTE: an interrupted read is tried again later; after any other
  // failure, the pipe is closed as at its end, since it would otherwise
  // be reported readable again and again
  if (r == -1 && (errno == EINTR || errno == EAGAIN)) return;
  if (r == -1) io_error << "Read failed for '" << cmd << "'\n";
  // the end of stderr alone: the child goes on as long as its output
  if (r <= 0 && channel == LINK_ERR) close_err ();
  else if (r <= 0) {
    terminate_child (pid);
    alive= false;
    remove_notifier (snout);      
    remove_notifier (snerr);      
    close_fds ();
  }
  else if (r > 0) {
    if (DEBUG_IO) debug_io << debug_io_string (string (tempout, r));
    if (channel == LINK_OUT) outbuf << string (tempout, r);
    else errbuf << string (tempout, r);
  }
#else
  // what the threads of proc have read, from both pipes; the end is that
  // of the output (the child then ends: it is given 2 s, as after SIGTERM
  // on Unix, and what is left of it and of its children is ended)
  (void) channel;
  if (!alive) return;
  std::string o, e;
  bool end= proc.take (o, e);
  if (o.size () > 0) {
    string t (o.data (), (int) o.size ());
    if (DEBUG_IO) debug_io << debug_io_string (t);
    outbuf << t;
  }
  if (e.size () > 0) errbuf << string (e.data (), (int) e.size ());
  if (end) {
    proc.terminate (2000);
    alive= false;
    inbuf= ""; inpos= 0;
  }
#endif
}

string&
pipe_link_rep::watch (int channel) {
  static string empty_string= "";
  if (channel == LINK_OUT) return outbuf;
  else if (channel == LINK_ERR) return errbuf;
  else return empty_string;
}

string
pipe_link_rep::read (int channel) {
  // NOTE: as for Qt pipes, what is pending is read first, so that the
  // output arrives without the event loop (synchronous evaluations,
  // interruptions)
  if (alive && outbuf == "" && errbuf == "") listen (0);
  if (channel == LINK_OUT) {
    string r= outbuf;
    outbuf= "";
    return r;
  }
  else if (channel == LINK_ERR) {
    string r= errbuf;
    errbuf= "";
    return r;
  }
  else return string("");
}

void
pipe_link_rep::listen (int msecs) {
#ifdef OS_MINGW
  // the pipes are read by the threads of proc: wait for news of them, at
  // most msecs, and take them (listen (0) only looks)
  if (!alive) return;
  time_t wait_until= texmacs_time () + msecs;
  while (alive && (outbuf == "") && (errbuf == "")) {
    time_t left= wait_until - texmacs_time ();
    if (left < 0) left= 0;
    if (proc.wait ((int) left)) feed (LINK_OUT);
    if (msecs == 0 || texmacs_time () - wait_until >= 0) break;
  }
#else
  if (!alive) return;
  if (inpos < N(inbuf)) flush_input (0);
  time_t wait_until= texmacs_time () + msecs;
  while (alive && (outbuf == "") && (errbuf == "")) {
    fd_set rfds, wfds;
    FD_ZERO (&rfds);
    FD_ZERO (&wfds);
    FD_SET (out, &rfds);
    if (err != -1) FD_SET (err, &rfds);
    // (the input which is left is written while waiting)
    bool pending= (inpos < N(inbuf));
    if (pending) FD_SET (in, &wfds);
    // NOTE: only the time which is left is waited for, and listen (0)
    // checks the pipes once (it is called by each read)
    time_t left= max ((time_t) 0, wait_until - texmacs_time ());
    struct timeval tv;
    tv.tv_sec  = left / 1000;
    tv.tv_usec = 1000 * (left % 1000);
    int nr= select (max (in, max (out, err)) + 1, &rfds,
                    pending? &wfds: NULL, NULL, &tv);
    if (nr > 0 && pending && FD_ISSET (in, &wfds)) flush_input (0);
    if (alive && nr > 0 && FD_ISSET (out, &rfds)) feed (LINK_OUT);
    if (alive && nr > 0 && err != -1 && FD_ISSET (err, &rfds))
      feed (LINK_ERR);
    if (msecs == 0 || texmacs_time () - wait_until >= 0) break;
  }
#endif
}

void
pipe_link_rep::interrupt () {
#ifndef OS_MINGW
  if (!alive) return;
  killpg (pid, SIGINT);
#else
  // Windows has no SIGINT for a process without a console, and ending it
  // (as cmdline_link does) would end the session: nothing is done, as with
  // the Qt pipes (qt_pipe_link_rep::interrupt)
  if (alive) io_error << "Interrupt not implemented on Windows\n";
#endif
}

void
pipe_link_rep::stop () {
#ifndef OS_MINGW
  reap_pipe_children ();
  if (!alive) return;
  terminate_child (pid);
  alive= false;
  inbuf= ""; inpos= 0;

  remove_notifier (snout);
  remove_notifier (snerr);
  close_fds ();
#else
  if (!alive) return;
  // a program of the console cannot be asked to end: the process and all
  // it started (its job) are ended at once, as cmdline_link does
  proc.terminate (0);
  alive= false;
  inbuf= ""; inpos= 0;
#endif
}

/******************************************************************************
* Call back for new information on pipe
******************************************************************************/

void pipe_callback (void *obj, void *info) {
#ifndef OS_MINGW
  (void) info;
  pipe_link_rep* con= (pipe_link_rep*) obj;  
  bool busy= true;
  bool news= false;
  while (busy && con->alive) {
    fd_set rfds;
    FD_ZERO (&rfds);
    int max_fd= max (con->err, con->out) + 1;
    FD_SET (con->out, &rfds);
    if (con->err != -1) FD_SET (con->err, &rfds);
  
    struct timeval tv;
    tv.tv_sec  = 0;
    tv.tv_usec = 0;
    int nr= select (max_fd, &rfds, NULL, NULL, &tv);
    if (nr < 0 && errno == EINTR) continue;
    // (after an error, the set is unspecified: nothing is read)
    if (nr <= 0) break;

    busy= false;
    if (con->alive && FD_ISSET (con->out, &rfds)) {
      //cout << "pipe_callback OUT" << LF;
      con->feed (LINK_OUT);
      busy= news= true;
    }
    if (con->alive && con->err != -1 && FD_ISSET (con->err, &rfds)) {
      //cout << "pipe_callback ERR" << LF;
      con->feed (LINK_ERR);
      busy= news= true;
    }
  }
  /* FIXME: find out the appropriate place to call the callback
     Currently, the callback is called in tm_server_rep::interpose_handler */
  if (!is_nil (con->feed_cmd) && news) {
    //cout << "pipe_callback APPLY" << LF;
    if (!is_nil (con->feed_cmd))
      con->feed_cmd->apply (); // call the data processor
  }
#endif
}

#endif // !(defined (QTTEXMACS) && defined (OS_MINGW))

/******************************************************************************
* Can the program of a command be started? (also used by the pipes of Qt)
******************************************************************************/

#if !defined (OS_MINGW) && !defined (__EMSCRIPTEN__)
#include "analyze.hpp"
#include <stdlib.h>
#include <unistd.h>

// the first words of commands which the shell runs itself
static const char* shell_words[]= {
  // reserved words
  "!", "{", "}", "[[", "]]", "case", "do", "done", "elif", "else", "esac",
  "fi", "for", "function", "if", "in", "select", "then", "time", "until",
  "while",
  "coproc",
  // builtins (of POSIX sh, bash, dash and zsh)
  ".", ":", "[", "alias", "bg", "bind", "break", "builtin", "caller", "cd",
  "command", "compgen", "complete", "compopt", "continue", "declare", "dirs",
  "disown", "echo", "enable", "eval", "exec", "exit", "export", "false",
  "fc", "fg", "getopts", "hash", "help", "history", "jobs", "kill", "let",
  "local", "logout", "mapfile", "popd", "printf", "pushd", "pwd", "read",
  "readarray", "readonly", "return", "set", "setopt", "shift", "shopt",
  "source", "suspend", "test", "times", "trap", "true", "type", "typeset",
  "ulimit", "umask", "unalias", "unset", "unsetopt", "wait",
  NULL };

bool
pipe_program_found (string cmd) {
  // Can the program which @cmd runs be started? As for Qt pipes, which
  // start the program themselves, a program which is not found is an error;
  // a command which is not a plain call of a program is left to the shell
  int i= 0, n= N(cmd);
  while (i < n && (cmd[i] == ' ' || cmd[i] == '\t')) i++;
  int start= i;
  while (i < n && cmd[i] != ' ' && cmd[i] != '\t') i++;
  string prog= cmd (start, i);
  if (prog == "") return true;
  for (int j= 0; j < N(prog); j++)
    if (!is_alpha (prog[j]) && !is_digit (prog[j]) &&
        prog[j] != '.' && prog[j] != '_' && prog[j] != '-' &&
        prog[j] != '+' && prog[j] != '/')
      return true;
  for (int j= 0; shell_words[j] != NULL; j++)
    if (prog == shell_words[j]) return true;
  if (search_forwards ("/", prog) >= 0) {
    c_string p (prog);
    return access (p, X_OK) == 0;
  }
  // (when PATH is not set, sh looks in the default path of the system; an
  // empty PATH is the current directory)
  const char* env_path= getenv ("PATH");
  string path;
  if (env_path != NULL) path= string (env_path);
  else {
    char buf[1024];
    size_t l= confstr (_CS_PATH, buf, sizeof (buf));
    path= (l > 0 && l <= sizeof (buf))? string (buf): string ("/usr/bin:/bin");
  }
  int k= 0;
  while (k <= N(path)) {
    int e= search_forwards (":", k, path);
    if (e < 0) e= N(path);
    string dir= path (k, e);
    c_string p ((dir == ""? string ("."): dir) * "/" * prog);
    if (access (p, X_OK) == 0) return true;
    k= e + 1;
  }
  return false;
}
#endif
