/******************************************************************************
* MODULE     : strings.h   (MSVC compatibility shim)
* DESCRIPTION: the POSIX string functions which <string.h> already has on
*              Windows (strcasecmp and friends have the _stricmp names)
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_STRINGS_H
#define TEXMACS_MSVC_STRINGS_H

#ifdef _MSC_VER

#include <string.h>

#ifndef strcasecmp
#define strcasecmp _stricmp
#endif
#ifndef strncasecmp
#define strncasecmp _strnicmp
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_STRINGS_H */
