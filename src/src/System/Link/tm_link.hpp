
/******************************************************************************
* MODULE     : tm_link.hpp
* DESCRIPTION: Links between TeXmacs and extern programs
* COPYRIGHT  : (C) 2000  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TM_LINK_H
#define TM_LINK_H
#include "tree.hpp"
#include "command.hpp"
#include "socket_contact.hpp"

#define CONNECTION_DEAD    0
#define CONNECTION_DYING   1
#define WAITING_FOR_INPUT  2
#define WAITING_FOR_OUTPUT 3

#define DATA_ABORT   ((char) 1)
#define DATA_BEGIN   ((char) 2)
#define DATA_END     ((char) 5)
#define DATA_COMMAND ((char) 16)
#define DATA_ESCAPE  ((char) 27)

#define LINK_IN   0
#define LINK_OUT  0
#define LINK_ERR  1

/******************************************************************************
* The tm_link class
******************************************************************************/

struct tm_link_rep: abstract_struct {
  bool   alive;   // link is alive
  string secret;  // empty string or secret key for encrypted connections
  command feed_cmd; // called when async data available
  
public:
  inline tm_link_rep () {}
  inline virtual ~tm_link_rep () {}

  virtual string  start () = 0;
  virtual void    write (string s, int channel) = 0;
  virtual string& watch (int channel) = 0;
  virtual string  read (int channel) = 0;
  virtual void    listen (int msecs) = 0;
  virtual void    interrupt () = 0;
  virtual void    stop () = 0;
  // what is shown of an answer which is not complete yet ("" when the link
  // gives none: see request_link.cpp), on the channel "progress"
  virtual tree    partial () { return ""; }
  // with false, write returns at once: what the program does not take yet
  // is kept and written later, when the link is written to or listened to
  // (a language server which does not read its input then cannot freeze
  // the editor); the default, true, waits until all is written
  virtual void    set_blocking_write (bool b) { (void) b; }
  // some input is not written yet (see set_blocking_write): listen (0)
  // writes what the program takes of it
  virtual bool    pending_write () { return false; }

  void write_packet (string s, int channel);
  bool complete_packet (int channel);
  string read_packet (int channel, int timeout, bool& success);
  void secure_server (string cmd);
  void secure_client ();

  void set_command (command _cmd) { feed_cmd = _cmd; }
  void apply_command () { if (!is_nil (feed_cmd)) feed_cmd->apply (); }
  
  friend class tm_link;
};

class tm_link {
public:
  ABSTRACT_NULL(tm_link);
  inline bool operator == (tm_link l);
  inline bool operator != (tm_link l);
};

ABSTRACT_NULL_CODE(tm_link);
inline bool tm_link::operator == (tm_link l) { return rep == l.rep; }
inline bool tm_link::operator != (tm_link l) { return rep != l.rep; }

tm_link make_cmdline_link (string name, string session= "default");
tm_link make_request_link (string name, string session= "default");
tm_link make_pipe_link (string cmd);
bool    pipe_program_found (string cmd); // (not on Windows)
tm_link make_dynamic_link (string lib, string symb, string init, string ses);
tm_link make_worker_link (string url);
void process_all_workers ();
tm_link make_socket_server (int port);
tm_link find_socket_link (int fd);

void close_all_pipes ();
void process_all_pipes ();
// the links of the requests (request_link.cpp), processed with the pipes
void set_request_links (void (*process) (), void (*close) ());
void reap_pipe_children ();
// the processing of the messages of a kind of links which is not part of
// all builds (the language servers, see src/docs/code-features.md): it registers
// itself when it is used, the server calls it at each turn of its loop
void add_link_processor (void (*process) ());
void process_all_link_processors ();
void process_all_requests ();
void close_all_sockets ();
void close_all_servers ();
int  number_of_servers ();

#endif // TM_LINK_H
