/******************************************************************************
* MODULE     : msvc_compat_iconv.cpp
* DESCRIPTION: iconv on the conversion routines of Windows
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*
* The MSVC CRT has no iconv, which TeXmacs uses in Data/String/converter.cpp
* (USE_ICONV).  Windows converts with MultiByteToWideChar and
* WideCharToMultiByte, which know the code pages of Windows.  This file
* fills in the POSIX iconv the sources call.
*
* On E2BIG, the input cursor stays at the first character whose output did
* not fit.  The caller supplies that input again with a fresh output buffer.
******************************************************************************/

#include "config.h"

#if defined (_MSC_VER) && defined (USE_ICONV)

#include "iconv.h"

#include "basic.hpp"
#include "string.hpp"

#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>

/******************************************************************************
* The code pages of the iconv encoding names
******************************************************************************/

static string
compact (string s) {
  // lower case, with the separators of the names removed
  string r;
  for (int i= 0; i < N (s); i++) {
    char c= s[i];
    if (c >= 'A' && c <= 'Z') c= (char) (c - 'A' + 'a');
    if (c == '-' || c == '_' || c == ' ' || c == '.') continue;
    r << c;
  }
  return r;
}

static bool
all_digits (string s, int from) {
  if (from >= N (s)) return false;
  for (int i= from; i < N (s); i++)
    if (s[i] < '0' || s[i] > '9') return false;
  return true;
}

/* the code page of an iconv encoding name, or 0 */
static UINT
code_page (string name) {
  string c= compact (name);
  if (c == "") return 0;
  if (c == "utf8" || c == "utf") return CP_UTF8;
  if (c == "utf16" || c == "utf16le" || c == "unicode" || c == "ucs2" ||
      c == "ucs2le")
    return 1200;
  if (c == "ascii" || c == "usascii" || c == "iso646us" || c == "ansix3.4")
    return 20127;
  if (c == "latin1" || c == "iso88591" || c == "88591" || c == "cp819" ||
      c == "l1" || c == "iso885911987")
    return 28591;
  if (c == "latin2" || c == "iso88592") return 28592;
  if (c == "latin3" || c == "iso88593") return 28593;
  if (c == "latin4" || c == "iso88594") return 28594;
  if (c == "iso88595") return 28595;
  if (c == "iso88596") return 28596;
  if (c == "iso88597") return 28597;
  if (c == "iso88598") return 28598;
  if (c == "iso88599") return 28599;
  if (c == "iso885910") return 28600;
  if (c == "iso885913") return 28603;
  if (c == "iso885914") return 28604;
  if (c == "iso885915" || c == "latin9") return 28605;
  if (c == "koi8r" || c == "koi8") return 20866;
  if (c == "koi8u") return 21866;
  if (c == "macroman" || c == "macintosh") return 10000;
  if (c == "gbk" || c == "gb2312" || c == "euc_cn" || c == "euccn")
    return 936;
  if (c == "gb18030") return 54936;
  if (c == "big5" || c == "big5hkscs") return 950;
  if (c == "sjis" || c == "shiftjis" || c == "euc_jp" || c == "eucjp")
    return 932;
  if (c == "euckr" || c == "ksc5601") return 949;
  // Windows code pages: cp1252, windows1252, 1252
  {
    c_string cs (c);
    const char* p= (const char*) cs;
    if (N (c) > 2 && c[0] == 'c' && c[1] == 'p' && all_digits (c, 2))
      return (UINT) strtoul (p + 2, NULL, 10);
    if (N (c) > 7 && strncmp (p, "windows", 7) == 0 && all_digits (c, 7))
      return (UINT) strtoul (p + 7, NULL, 10);
    if (all_digits (c, 0)) return (UINT) strtoul (p, NULL, 10);
  }
  return 0;
}

/******************************************************************************
* The conversion descriptor
******************************************************************************/

struct texmacs_iconv_t {
  UINT   from;
  UINT   to;
  bool   valid;
};

static texmacs_iconv_t*
descriptor (iconv_t cd) {
  return (texmacs_iconv_t*) cd;
}

/* the source bytes of one character at the start of s, in its code page;
 * 0 for incomplete input and -1 for a malformed surrogate pair */
static int
char_length (UINT code_page, const char* s, size_t n) {
  if (n == 0) return 0;
  if (code_page == CP_UTF8) {
    unsigned char c= (unsigned char) s[0];
    int k;
    if (c < 0x80) k= 1;
    else if ((c & 0xE0) == 0xC0) k= 2;
    else if ((c & 0xF0) == 0xE0) k= 3;
    else if ((c & 0xF8) == 0xF0) k= 4;
    else return 1;
    return ((size_t) k <= n? k: 0);
  }
  if (code_page == 1200) {
    if (n < 2) return 0;
    unsigned char hi= (unsigned char) s[1];   // high byte of the LE code unit
    if (hi >= 0xdc && hi <= 0xdf) return -1;  // unexpected low surrogate
    if (hi < 0xd8 || hi > 0xdb) return 2;
    if (n < 4) return 0;
    hi= (unsigned char) s[3];
    return (hi >= 0xdc && hi <= 0xdf)? 4: -1;
  }
  /* the Double Byte Character Sets: a lead byte and a trail byte */
  if (code_page == 932 || code_page == 936 || code_page == 949 ||
      code_page == 950 || code_page == 54936 || code_page == 1361) {
    unsigned char c= (unsigned char) s[0];
    bool lead= ((code_page == 932 && ((c >= 0x81 && c <= 0x9F) ||
                                      (c >= 0xE0 && c <= 0xFC))) ||
                (code_page == 936 && c >= 0x81 && c <= 0xFE) ||
                (code_page == 949 && c >= 0x81 && c <= 0xFE) ||
                (code_page == 950 && c >= 0x81 && c <= 0xFE) ||
                (code_page == 54936 && c >= 0x81 && c <= 0xFE));
    if (lead) return (n >= 2? 2: 0);
    return 1;
  }
  return 1;
}

/* convert n bytes of the source into at most out_n bytes; written gets the
 * bytes written, and the result is 0, E2BIG (the output buffer is too
 * small) or EILSEQ (the source is not in the source encoding) */
static int
convert (texmacs_iconv_t* cd, const char* in, size_t in_n,
         char* out, size_t out_n, size_t* written) {
  WCHAR* w= NULL;
  int    wlen= 0;
  int    olen, err= 0;
  *written= 0;
  if (in_n == 0) return 0;

  if (cd->from == 1200) {
    /* the source already is UTF-16: its code units, as they are */
    wlen= (int) (in_n / 2);
    if (wlen == 0) return EINVAL;
    w= (WCHAR*) malloc ((size_t) (wlen + 1) * sizeof (WCHAR));
    if (w == NULL) return ENOMEM;
    memcpy (w, in, (size_t) wlen * 2);
  }
  else {
    wlen= MultiByteToWideChar (cd->from, MB_ERR_INVALID_CHARS, in, (int) in_n,
                               NULL, 0);
    if (wlen <= 0) return EILSEQ;
    w= (WCHAR*) malloc ((size_t) (wlen + 1) * sizeof (WCHAR));
    if (w == NULL) return ENOMEM;
    if (MultiByteToWideChar (cd->from, MB_ERR_INVALID_CHARS, in, (int) in_n,
                             w, wlen) <= 0) {
      free (w);
      return EILSEQ;
    }
  }

  if (cd->to == 1200) {
    size_t bytes= wlen * sizeof (WCHAR);
    if (bytes > out_n) err= E2BIG;
    else {
      memcpy (out, w, bytes);
      *written= bytes;
    }
  }
  else {
    olen= WideCharToMultiByte (cd->to, 0, w, wlen, NULL, 0, NULL, NULL);
    if (olen <= 0) err= EILSEQ;
    else if ((size_t) olen > out_n) err= E2BIG;
    else if (WideCharToMultiByte (cd->to, 0, w, wlen, out, olen, NULL, NULL)
             <= 0) err= EILSEQ;
    else *written= (size_t) olen;
  }
  free (w);
  return err;
}

/******************************************************************************
* The POSIX functions
******************************************************************************/

iconv_t
iconv_open (const char* tocode, const char* fromcode) {
  UINT from= code_page (string (fromcode));
  UINT to  = code_page (string (tocode));
  texmacs_iconv_t* cd;
  if (from == 0 || to == 0) {
    errno= EINVAL;
    return (iconv_t) -1;
  }
  cd= (texmacs_iconv_t*) calloc (1, sizeof (texmacs_iconv_t));
  if (cd == NULL) {
    errno= ENOMEM;
    return (iconv_t) -1;
  }
  cd->from= from;
  cd->to  = to;
  cd->valid= true;
  return (iconv_t) cd;
}

size_t
iconv (iconv_t cdp, char** inbuf, size_t* inbytesleft,
       char** outbuf, size_t* outbytesleft) {
  texmacs_iconv_t* cd= descriptor (cdp);
  char*  in;
  size_t in_n;
  char*  out;
  size_t out_n;
  size_t consumed= 0, written= 0;
  int    err= 0;

  if (cd == NULL || !cd->valid) {
    errno= EBADF;
    return (size_t) -1;
  }

  if (inbuf == NULL || *inbuf == NULL) return 0;

  in   = *inbuf;
  in_n = (inbytesleft? *inbytesleft: 0);
  out  = (outbuf? *outbuf: NULL);
  out_n= (outbytesleft? *outbytesleft: 0);

  while (consumed < in_n) {
    int k= char_length (cd->from, in + consumed, in_n - consumed);
    if (k <= 0) { err= k == 0? EINVAL: EILSEQ; break; }
    size_t w= 0;
    err= convert (cd, in + consumed, k, out + written, out_n - written, &w);
    if (err != 0) break;
    written += w;
    consumed += k;
  }

  if (inbytesleft) *inbytesleft= in_n - consumed;
  if (inbuf) *inbuf= in + consumed;
  if (outbuf) *outbuf= out + written;
  if (outbytesleft) *outbytesleft= out_n - written;
  if (err != 0) {
    errno= err;
    return (size_t) -1;
  }
  return written;
}

int
iconv_close (iconv_t cdp) {
  texmacs_iconv_t* cd= descriptor (cdp);
  if (cd == NULL) {
    errno= EBADF;
    return -1;
  }
  cd->valid= false;
  free (cd);
  return 0;
}

#endif /* _MSC_VER && USE_ICONV */
