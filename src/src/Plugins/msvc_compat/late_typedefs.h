/******************************************************************************
* MODULE     : late_typedefs.h
* DESCRIPTION: the POSIX type names which the MSVC CRT lacks, defined after
*              the CRT headers which use _off_t / _ssize_t internally
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
******************************************************************************/

#ifndef TEXMACS_MSVC_LATE_TYPEDEFS_H
#define TEXMACS_MSVC_LATE_TYPEDEFS_H

#ifdef _MSC_VER

/* The CRT's <sys/types.h> is forced here first: it declares _off_t and
 * _ssize_t (and the structures of <sys/stat.h> use them under their
 * _OFF_T_DEFINED guard).  Only then is the POSIX name added. */
#include <sys/types.h>

#ifndef off_t
typedef long off_t;
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_LATE_TYPEDEFS_H */
