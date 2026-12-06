/******************************************************************************
* MODULE     : sys/param.h   (MSVC compatibility shim)
* DESCRIPTION: <sys/param.h> is POSIX.  The portable endian.h of the vendored
*              tree-sitter tests it for its byte order macros, which Windows
*              has none of: the Win32 build is little endian, and endian.h
*              falls back to that when the macros are absent.
******************************************************************************/

#ifndef TEXMACS_MSVC_SYS_PARAM_H
#define TEXMACS_MSVC_SYS_PARAM_H

#ifdef _MSC_VER
/* deliberately empty: see the note above */
#endif

#endif /* TEXMACS_MSVC_SYS_PARAM_H */
