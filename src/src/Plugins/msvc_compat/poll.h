/******************************************************************************
* MODULE     : poll.h   (MSVC compatibility shim)
* DESCRIPTION: poll on the MSVC CRT
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*
* NOTE: this header deliberately does NOT include <winsock2.h>: see the note
* in sys/time.h.  The pollfd structure is declared here and the Windows
* platform layer polls its sockets with select (System/Misc/sys_utils.cpp,
* the #else branch of tm_poll), so no call of poll is ever made.
******************************************************************************/

#ifndef TEXMACS_MSVC_POLL_H
#define TEXMACS_MSVC_POLL_H

#ifdef _MSC_VER

#ifndef POLLIN
#define POLLIN 0x0001
#endif
#ifndef POLLPRI
#define POLLPRI 0x0002
#endif
#ifndef POLLOUT
#define POLLOUT 0x0004
#endif
#ifndef POLLERR
#define POLLERR 0x0008
#endif
#ifndef POLLHUP
#define POLLHUP 0x0010
#endif
#ifndef POLLNVAL
#define POLLNVAL 0x0020
#endif

#ifndef TEXMACS_POLLFD_DECLARED
#define TEXMACS_POLLFD_DECLARED
struct pollfd {
  int   fd;
  short events;
  short revents;
};
typedef unsigned long nfds_t;
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_POLL_H */
