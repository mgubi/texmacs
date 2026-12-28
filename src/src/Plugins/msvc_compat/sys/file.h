/******************************************************************************
* MODULE     : sys/file.h   (MSVC compatibility shim)
* DESCRIPTION: <sys/file.h> is POSIX only: the MSVC build locks files through
*              the platform layer (texmacs_lock_file in Plugins/Windows64)
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_SYS_FILE_H
#define TEXMACS_MSVC_SYS_FILE_H

#ifdef _MSC_VER

#include <fcntl.h>

/* The POSIX locks: those of the sources under !OS_MINGW, which the MSVC
 * build does not compile.  Windows locks through texmacs_lock_file. */
#ifndef LOCK_SH
#define LOCK_SH 1
#endif
#ifndef LOCK_EX
#define LOCK_EX 2
#endif
#ifndef LOCK_NB
#define LOCK_NB 4
#endif
#ifndef LOCK_UN
#define LOCK_UN 8
#endif

#ifdef __cplusplus
extern "C" {
#endif

static __inline int
flock (int fd, int operation) {
  (void) fd; (void) operation;
  return 0;
}

#ifdef __cplusplus
}
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_SYS_FILE_H */
