/******************************************************************************
* MODULE     : pthread.h   (MSVC compatibility shim)
* DESCRIPTION: the mutexes of POSIX on the synchronization primitives of
*              Windows (SRWLOCK), which is all that TeXmacs uses on Windows
*              (the platform layer starts its threads with CreateThread)
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef TEXMACS_MSVC_PTHREAD_H
#define TEXMACS_MSVC_PTHREAD_H

#ifdef _MSC_VER

#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <process.h>
#include <stdlib.h>

typedef HANDLE pthread_t;
typedef int    pthread_attr_t;

/* A mutex is an SRWLOCK: its static initializer is itself */
typedef SRWLOCK pthread_mutex_t;
typedef int     pthread_mutexattr_t;

#define PTHREAD_MUTEX_INITIALIZER SRWLOCK_INIT

#ifdef __cplusplus
extern "C" {
#endif

static __inline int
pthread_mutex_init (pthread_mutex_t* m, const void* attr) {
  (void) attr;
  InitializeSRWLock (m);
  return 0;
}

static __inline int
pthread_mutex_destroy (pthread_mutex_t* m) {
  (void) m;   /* SRW locks have nothing to release */
  return 0;
}

static __inline int
pthread_mutex_lock (pthread_mutex_t* m) {
  AcquireSRWLockExclusive (m);
  return 0;
}

static __inline int
pthread_mutex_unlock (pthread_mutex_t* m) {
  ReleaseSRWLockExclusive (m);
  return 0;
}

/* the threads: the CRT's _beginthreadex, as the platform layer uses */
typedef void* (*tm_pthread_fn) (void*);   /* the POSIX prototype */

struct tm_pthread_start {
  tm_pthread_fn fn;
  void*         arg;
};

static __inline unsigned __stdcall
tm_pthread_trampoline (void* p) {
  struct tm_pthread_start s = *((struct tm_pthread_start*) p);
  free (p);
  s.fn (s.arg);
  return 0;
}

static __inline int
pthread_create (pthread_t* t, const void* attr, tm_pthread_fn fn, void* arg) {
  struct tm_pthread_start* s =
    (struct tm_pthread_start*) malloc (sizeof (struct tm_pthread_start));
  (void) attr;
  if (s == NULL) return -1;
  s->fn = fn;
  s->arg = arg;
  *t = (HANDLE) _beginthreadex (NULL, 0, tm_pthread_trampoline, s, 0, NULL);
  if (*t == 0) { free (s); return -1; }
  return 0;
}

static __inline int
pthread_detach (pthread_t t) {
  CloseHandle (t);
  return 0;
}

static __inline int
pthread_join (pthread_t t, void** retval) {
  (void) retval;
  WaitForSingleObject (t, INFINITE);
  CloseHandle (t);
  return 0;
}

#ifdef __cplusplus
}
#endif

#endif /* _MSC_VER */

#endif /* TEXMACS_MSVC_PTHREAD_H */
