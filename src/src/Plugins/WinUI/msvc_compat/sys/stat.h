/******************************************************************************
* MODULE     : sys/stat.h   (MSVC compatibility shim)
* DESCRIPTION: the S_IS* and S_I** of POSIX on the _stat64 of the MSVC CRT
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_SYS_STAT_H
#define TEXMACS_MSVC_SYS_STAT_H

#ifdef _MSC_VER

/* The CRT's own <sys/stat.h>: this directory comes before it on the path */
#include <../ucrt/sys/stat.h>

/* _wstat64 fills st_mode with the _S_IF* bits of the CRT; the POSIX tests
 * read those.  Windows has no execute bit: every file is readable and
 * writable, as the platform layer reports. */
#ifndef S_IFMT
#define S_IFMT _S_IFMT
#define S_IFDIR _S_IFDIR
#define S_IFCHR _S_IFCHR
#define S_IFIFO _S_IFIFO
#define S_IFREG _S_IFREG
#endif

#ifndef S_ISREG
#define S_ISREG(m) (((m) & S_IFMT) == S_IFREG)
#endif
#ifndef S_ISDIR
#define S_ISDIR(m) (((m) & S_IFMT) == S_IFDIR)
#endif
#ifndef S_ISCHR
#define S_ISCHR(m) (((m) & S_IFMT) == S_IFCHR)
#endif
#ifndef S_ISFIFO
#define S_ISFIFO(m) (((m) & S_IFMT) == S_IFIFO)
#endif
#ifndef S_ISLNK
#define S_ISLNK(m) (0)
#endif
#ifndef S_ISSOCK
#define S_ISSOCK(m) (0)
#endif

/* The permission bits: the CRT has the _S_IREAD/_S_IWRITE of the owner only,
 * so every file has the read and write of its owner set, and no other. */
#ifndef S_IRUSR
#define S_IRUSR _S_IREAD
#define S_IWUSR _S_IWRITE
#define S_IXUSR 0
#define S_IRGRP 0
#define S_IWGRP 0
#define S_IXGRP 0
#define S_IROTH 0
#define S_IWOTH 0
#define S_IXOTH 0
#endif
#ifndef S_IRWXU
#define S_IRWXU (S_IRUSR | S_IWUSR | S_IXUSR)
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_SYS_STAT_H */
