/******************************************************************************
* MODULE     : unistd.h   (MSVC compatibility shim)
* DESCRIPTION: the parts of <unistd.h> which TeXmacs uses, on the MSVC CRT
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

/* Only for MSVC: MinGW has its own <unistd.h>, and must keep using it. */
#ifndef TEXMACS_MSVC_UNISTD_H
#define TEXMACS_MSVC_UNISTD_H

#ifdef _MSC_VER

#include <io.h>
#include <process.h>
#include <direct.h>
#include <stdlib.h>
#include <string.h>
#include <fcntl.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <stdio.h>

/* ---------------------------------------------------------------------
 * ssize_t: MSVC's <sys/types.h> does not define it.
 * ---------------------------------------------------------------------*/
#ifndef _SSIZE_T_DEFINED
typedef __int64 ssize_t;
#define _SSIZE_T_DEFINED
#endif
#ifndef pid_t
typedef int pid_t;
#endif

/* ---------------------------------------------------------------------
 * The standard descriptors
 * ---------------------------------------------------------------------*/
#ifndef STDIN_FILENO
#define STDIN_FILENO 0
#define STDOUT_FILENO 1
#define STDERR_FILENO 2
#endif

/* ---------------------------------------------------------------------
 * The functions: the CRT's, under the POSIX names
 * ---------------------------------------------------------------------*/
#ifndef access
#define access _access
#endif
#ifndef close
#define close _close
#endif
#ifndef dup
#define dup _dup
#endif
#ifndef dup2
#define dup2 _dup2
#endif
#ifndef eof
#define eof _eof
#endif
#ifndef fsync
#define fsync _commit
#endif
#ifndef getpid
#define getpid _getpid
#endif
#ifndef isatty
#define isatty _isatty
#endif
#ifndef lseek
#define lseek _lseeki64
#endif
#ifndef read
#define read _read
#endif
#ifndef unlink
#define unlink _unlink
#endif
#ifndef write
#define write _write
#endif
#ifndef chdir
#define chdir _chdir
#endif
#ifndef getcwd
#define getcwd _getcwd
#endif

/* NOTE: mkdir and rmdir are NOT mapped here: TeXmacs has its own mkdir (url)
 * and goes through texmacs_mkdir / texmacs_rmdir of the platform layer.
 * The POSIX names are provided below as functions for the POSIX-only
 * sources, which the Windows build does not compile. */
#ifndef usleep
#define usleep(usec) Sleep ((DWORD) ((usec) / 1000))
#endif
#ifndef sleep
#define sleep(sec) Sleep ((DWORD) ((sec) * 1000))
#endif

/* NOTE: no truncate, mkdir or rmdir here.  TeXmacs has functions of those
 * two names of its own (mkdir (url) in System/Files/file.cpp, and
 * truncate (curve, ...) in Graphics/Types/curve.cpp), and a macro of either
 * would replace them: the file system calls go through texmacs_mkdir,
 * texmacs_rmdir and the CRT's functions, in the platform layer. */

/* F_OK, R_OK, W_OK, X_OK: the CRT's <io.h> has the _A_* flags of access() */
#ifndef F_OK
#define F_OK 0
#endif
#ifndef X_OK
#define X_OK 1
#endif
#ifndef W_OK
#define W_OK 2
#endif
#ifndef R_OK
#define R_OK 4
#endif

/* getopt: TeXmacs does not use it, so nothing to provide */

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_UNISTD_H */
