
/******************************************************************************
* MODULE     : tau_link.hpp
* DESCRIPTION: The core of Tau seen from the desktop shell: a process, what
*              it is told and what it says
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* The shell (tau_shell_main.cpp) starts the core (tau_core) as a child, with
* a pipe for the lines it is told and one for the frames it says
* (tau_native.cpp has both). A thread reads the frames, another writes the
* lines; the loop of Vue is woken by an event of SDL when frames came, and
* takes them with core_take_frames. Nothing of TeXmacs is used here: only
* the system, SDL and the standard library.
******************************************************************************/

#ifndef TAU_LINK_H
#define TAU_LINK_H

#include <SDL3/SDL.h>
#include <stdint.h>
#include <string>
#include <vector>
#include <deque>

// the version of the messages which the shell speaks (tau_native.cpp)
#define TAU_PROTOCOL 3

// the numbers which begin a paint (tau_native.cpp): 16 integers
#define PANT_HEAD 64

struct core_frame {
  char tag[5];
  std::vector<unsigned char> body;
};

// The core, the program prog with the arguments of the shell (argv[1..]):
// false if it could not be started
bool core_start (std::string prog, int argc, char** argv);

// A line for the core (see tau_native.cpp); what would cut it is not sent
void core_say (std::string line);

// An argument of a line, with its newlines and backslashes escaped
std::string core_escaped (std::string s);

// The frames which came, with those which were put aside meanwhile; gone:
// the core said its last one
void core_take_frames (std::deque<core_frame>& got, bool& gone);

// The JSON of the contents of the submenu number, waited for wait_ms at
// most: the frames which come meanwhile are put aside, and an answer for
// the same submenu which is not the last one asked is dropped. False when
// it did not come in time
bool core_wait_contents (int number, int wait_ms, std::string& json);

// Whether the JSON of the contents of the submenu number which came is the
// answer to the last request for it (core_wait_contents counts them)
bool core_contents_answer (int number);

// The parts of a JSON frame: its kind, its part and its JSON (false: not one)
bool core_json_parts (const core_frame& f, std::string& kind,
                      std::string& part, const char*& json, size_t& n);

// The core said something which is not a frame of Tau, or another version
// of the messages: why, or ""
std::string core_wrong ();
void core_set_wrong (std::string why);

// The core is gone (its pipe is closed)
bool core_is_gone ();

// When something was last told the core (in ticks of SDL)
Uint64 core_said_at ();

// The event of SDL which wakes the loop when frames came
Uint32 core_frame_event ();

// The process: alive, or ended with status (known: it was waited for)
bool core_alive (int& status, bool& known);

// The core ended, or is wrong: the shell tells the user and ends, or
// starts again (hello: the core said which messages it speaks)
void core_ended (int status, bool known, bool hello);

// The core is ended as it is (it does not answer, and the user quits)
void core_kill ();

// The end of the shell: at once, without the destructors of what is
// static, which the thread of the reader may be using
void shell_exit (int code);

// The shell as it was started, to start it again (core_ended)
void shell_remember (char** argv);

#endif // TAU_LINK_H
