/******************************************************************************
* MODULE     : sys/types.h   (MSVC compatibility shim)
* DESCRIPTION: ssize_t and pid_t on the MSVC CRT
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_SYS_TYPES_H
#define TEXMACS_MSVC_SYS_TYPES_H

#ifdef _MSC_VER

/* The CRT's own <sys/types.h> (time_t, off_t, ...): the shim directory is
 * on the include path before it, so it is reached by its absolute place. */
#include <../ucrt/sys/types.h>

#ifndef _SSIZE_T_DEFINED
typedef __int64 ssize_t;
#define _SSIZE_T_DEFINED
#endif

#ifndef pid_t
typedef int pid_t;
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_SYS_TYPES_H */
