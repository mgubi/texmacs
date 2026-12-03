/******************************************************************************
* MODULE     : sys/time.h   (MSVC compatibility shim)
* DESCRIPTION: gettimeofday on the MSVC CRT
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*
* NOTE: this header deliberately does NOT include <winsock2.h> for its
* timeval: System/Link/tm_sockets.hpp includes winsock2.h inside namespace
* wsoc (so that its types do not clash with the <sys/socket.h> names of
* POSIX), and a winsock2.h included here first would leave that namespace
* empty.  timeval is declared here instead, with the same layout.
******************************************************************************/

#ifndef TEXMACS_MSVC_SYS_TIME_H
#define TEXMACS_MSVC_SYS_TIME_H

#ifdef _MSC_VER

#include <time.h>
#include <windows.h>   /* FILETIME, GetSystemTimeAsFileTime */

#ifndef _TIMEVAL_DEFINED_TEXMACS
#define _TIMEVAL_DEFINED_TEXMACS
/* the layout of the timeval of Winsock, declared without its header */
struct timeval {
  /* NOTE: 64 bits, and not long: on Windows a long is 32 bits (the LLP64
   * model), and texmacs_time (System/Classes/tm_timer.cpp) computes
   * tv_sec * 1000, which overflows a 32-bit long (1.76e9 * 1000 is 1.76e12)
   * and comes out negative -- the time then goes backwards at every call,
   * and the caches which compare times are never up to date, which is a
   * loop of loading in init-s7.scm. */
  __int64 tv_sec;
  __int64 tv_usec;
};
#endif

/* 100ns intervals between 1601-01-01 (the FILETIME epoch) and 1970-01-01 */
#define TEXMACS_EPOCH_DIFF 116444736000000000ULL

#ifdef __cplusplus
extern "C" {
#endif

static __inline int
gettimeofday (struct timeval* tp, void* tzp) {
  FILETIME ft;
  unsigned __int64 t;
  (void) tzp;
  if (tp == NULL) return 0;
  GetSystemTimeAsFileTime (&ft);
  t = ((unsigned __int64) ft.dwHighDateTime << 32) | ft.dwLowDateTime;
  t -= TEXMACS_EPOCH_DIFF;
  tp->tv_sec = (__int64) (t / 10000000ULL);
  tp->tv_usec = (__int64) ((t % 10000000ULL) / 10ULL);
  return 0;
}

#ifdef __cplusplus
}
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_SYS_TIME_H */
