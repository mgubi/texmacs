/******************************************************************************
* MODULE     : iconv.h   (MSVC compatibility shim)
* DESCRIPTION: iconv is not part of the MSVC CRT.  TeXmacs converts with
*              iconv in Data/String/converter.cpp when USE_ICONV is set; the
*              MSVC build sets it (the conversion table of Windows, MultiByte,
*              serves the same encodings), so the declarations are here and
*              the implementation is msvc_compat_iconv.cpp.
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
******************************************************************************/

#ifndef TEXMACS_MSVC_ICONV_H
#define TEXMACS_MSVC_ICONV_H

#ifdef _MSC_VER

#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef void*  iconv_t;
typedef char** iconv_string_t_ptr;

/* the errors of POSIX iconv, as errno values */
#define TEXMACS_EILSEQ 84
#define TEXMACS_EINVAL 22

iconv_t iconv_open (const char* tocode, const char* fromcode);
size_t  iconv (iconv_t cd, char** inbuf, size_t* inbytesleft,
               char** outbuf, size_t* outbytesleft);
int     iconv_close (iconv_t cd);

#ifdef __cplusplus
}
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_ICONV_H */
