/******************************************************************************
* MODULE     : sys/resource.h   (MSVC compatibility shim)
* DESCRIPTION: rlimit on Windows: there is no such limit, the calls are no-ops
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_SYS_RESOURCE_H
#define TEXMACS_MSVC_SYS_RESOURCE_H

#ifdef _MSC_VER

#include <limits.h>

/* Windows has no per-process resource limits; the MSVC build never defines
 * STACK_SIZE nor the OS_MACOS hacks which ask for them, so these are here
 * only to let the sources which include the header compile. */
typedef unsigned long long rlim_t;

#define RLIM_INFINITY (~0ULL)
#define RLIMIT_STACK 3
#define RLIMIT_NOFILE 4
#define RLIMIT_AS 5

struct rlimit {
  rlim_t rlim_cur;
  rlim_t rlim_max;
};

#ifdef __cplusplus
extern "C" {
#endif

static __inline int
getrlimit (int resource, struct rlimit* rlp) {
  (void) resource;
  if (rlp) { rlp->rlim_cur = RLIM_INFINITY; rlp->rlim_max = RLIM_INFINITY; }
  return 0;
}

static __inline int
setrlimit (int resource, const struct rlimit* rlp) {
  (void) resource; (void) rlp;
  return 0;
}

#ifdef __cplusplus
}
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_SYS_RESOURCE_H */
