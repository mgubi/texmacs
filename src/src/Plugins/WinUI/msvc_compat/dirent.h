/******************************************************************************
* MODULE     : dirent.h   (MSVC compatibility shim)
* DESCRIPTION: <dirent.h> is POSIX only; the MSVC build lists directories
*              through TEXMACS_DIR (Plugins/Windows64/windows64_system.hpp)
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_DIRENT_H
#define TEXMACS_MSVC_DIRENT_H

#ifdef _MSC_VER

/* The POSIX directory calls (opendir, readdir, closedir) appear only in the
 * sources guarded by !OS_MINGW, which the MSVC build does not compile.  What
 * the portable sources need is the TEXMACS_DIR abstraction, which the
 * Windows platform layer provides: see System/Files/file.cpp. */

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_DIRENT_H */
