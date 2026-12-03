/******************************************************************************
* MODULE     : sys/wait.h   (MSVC compatibility shim)
* DESCRIPTION: the wait status macros of a Windows process exit code
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_SYS_WAIT_H
#define TEXMACS_MSVC_SYS_WAIT_H

#ifdef _MSC_VER

#include <process.h>
#include <windows.h>

#ifndef _SSIZE_T_DEFINED
typedef __int64 ssize_t;
#define _SSIZE_T_DEFINED
#endif

#ifndef pid_t
typedef int pid_t;
#endif

#ifndef WNOHANG
#define WNOHANG 1
#endif

/* A Windows exit code takes the place of a wait status: the low 8 bits of
 * a status written by exit (code << 8) are those of the exit code, which is
 * what WEXITSTATUS reads back. */
#ifndef WIFEXITED
#define WIFEXITED(s) (1)
#endif
#ifndef WEXITSTATUS
#define WEXITSTATUS(s) ((s) & 0xff)
#endif
#ifndef WIFSIGNALED
#define WIFSIGNALED(s) (0)
#endif
#ifndef WTERMSIG
#define WTERMSIG(s) (0)
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* waitpid: the CRT has no such call.  Only the handles of processes started
 * by TeXmacs itself are waited for, which the platform layer already does
 * (see Plugins/Windows64/windows64_system.cpp): the MSVC build reaches this
 * only through the POSIX-only sources, which are not compiled on Windows. */
static __inline pid_t
waitpid (pid_t pid, int* status, int options) {
  (void) pid; (void) status; (void) options;
  return -1;
}

#ifdef __cplusplus
}
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_SYS_WAIT_H */
