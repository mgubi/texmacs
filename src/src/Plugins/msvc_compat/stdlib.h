/******************************************************************************
* MODULE     : stdlib.h   (MSVC compatibility shim)
* DESCRIPTION: srandom and random of POSIX on the rand of the MSVC CRT
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_STDLIB_H
#define TEXMACS_MSVC_STDLIB_H

#ifdef _MSC_VER

#include <../ucrt/stdlib.h>

#ifdef __cplusplus
extern "C" {
#endif

static __inline void
srandom (unsigned int seed) {
  srand (seed);
}

static __inline long
random (void) {
  return (long) (((unsigned long) rand () << 15) ^ (unsigned long) rand ());
}

#ifdef __cplusplus
}
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_STDLIB_H */
