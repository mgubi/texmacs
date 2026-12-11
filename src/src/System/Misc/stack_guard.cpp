/******************************************************************************
* MODULE     : stack_guard.cpp
* DESCRIPTION: How much of the stack of the thread is left
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "stack_guard.hpp"
#include "config.h"
#include <stdint.h>
#include <stddef.h>
#include <unordered_map>
#include <unordered_set>
#include <vector>

char* (*scheme_stack_low) () = NULL;

namespace {
struct macro_work_count {
  long done;   // the recursive applications counted here
  long depth;  // those of them under way (nested in one another)
  bool spent;  // has it spent the budget?
  bool again;  // started again, within a recursion, by the same application
};
}
// for each macro being applied, the counts of its applications which are
// not recursive, the innermost last (a recursive application belongs to the
// innermost one: the applications nest in time)
static thread_local
  std::unordered_map<const void*, std::vector<macro_work_count> >*
  macro_active= NULL;

// the recursive applications under way, of all the counts (the sum of their
// depths); the applications which started a count while a recursion was
// under way; and the work of the counts started again by one of them (#1084:
// in <l|<l|a>> with <assign|l|<macro|x|<concat|<arg|x>|<l|<arg|x>>>>>, or
// <l|<m|a>> with another such macro m, the same application <l|a> starts a
// count, with a budget of its own, at each level of the recursion of the
// first l; they are bounded together, until no recursion is under way)
static thread_local long macro_under_way= 0;
static thread_local std::unordered_set<const void*>* macro_started= NULL;
static thread_local double macro_nested= 0;

bool
macro_work_enter (const void* key, const void* site, int weight,
                  bool& recursive, int& count, bool& deep) {
  if (macro_active == NULL)
    macro_active=
      new std::unordered_map<const void*, std::vector<macro_work_count> > ();
  std::vector<macro_work_count>& v= (*macro_active)[key];
  if (!recursive || v.empty ()) {
    recursive= false; // (it has a count of its own)
    // (an application which starts a count again within a recursion: the
    // site is the tree of the application, compared by pointer)
    bool again= false;
    if (macro_under_way > 0 && site != nullptr) {
      if (macro_started == NULL)
        macro_started= new std::unordered_set<const void*> ();
      again= !macro_started->insert (site).second;
    }
    v.push_back (macro_work_count {0, 0, false, again});
    count= (int) v.size () - 1;
    return false;
  }
  count= (int) v.size () - 1;
  macro_work_count& c= v.back ();
  c.done += weight;
  c.depth += weight;
  macro_under_way += weight;
  // (in a count started again, an application counts as its depth in its
  // count: its arguments may be looked for through as many frames, at each
  // level)
  if (c.again) macro_nested += (double) weight * c.depth;
  // (past MACRO_NESTED_BUDGET, this count and each one which recurses after
  // it, until no recursion is under way, are spent; their applications
  // give the error, the first application of the other counts too)
  if (macro_nested > MACRO_NESTED_BUDGET) {
    c.spent= true;
    return true;
  }
  if (c.done <= MACRO_WORK_BUDGET) return false;
  // (past the budget, while no application of the count has ended: a chain
  // of applications nested in one another, a macro which calls itself once,
  // too deep rather than too large; the application makes no other, and
  // the budget is not spent: a macro which calls itself several times
  // spends it in its next branch, as an application of its first one ends)
  if (c.depth == c.done) { deep= true; return false; }
  c.spent= true;
  return true;
}

bool
macro_work_is_spent (const void* key, int count) {
  auto it= macro_active->find (key);
  return it != macro_active->end () && count < (int) it->second.size () &&
         it->second[count].spent;
}

void
macro_work_leave (const void* key, int weight, bool recursive) {
  auto it= macro_active->find (key);
  if (it == macro_active->end ()) return;
  // (a recursive application belongs to the innermost count, the last one:
  // those made after it, within, are gone)
  if (recursive && !it->second.empty ()) {
    it->second.back ().depth -= weight;
    macro_under_way -= weight;
    if (macro_under_way <= 0) {
      macro_under_way= 0;
      macro_nested= 0;
      if (macro_started != NULL) macro_started->clear ();
    }
  }
  // (the count of an application which is not recursive goes with it)
  if (!recursive && !it->second.empty ()) it->second.pop_back ();
  if (it->second.empty ()) macro_active->erase (it);
}

static inline long
scheme_remaining (char* here, long n) {
  // the bytes left before the limit of the Scheme interpreter, if it is
  // nearer than @n (or @n is unknown, -1)
  char* s= scheme_stack_low == NULL ? (char*) NULL : scheme_stack_low ();
  if (s == NULL) return n;
  long m= here > s ? (long) (here - s) : 0L;
  return (n < 0 || m < n) ? m : n;
}

#if defined (__EMSCRIPTEN__)
#  include <emscripten/stack.h>
long
stack_remaining () {
  return (long) emscripten_stack_get_free ();
}
#elif defined (OS_MINGW)
#  include <windows.h>
long
stack_remaining () {
  static thread_local char* low= NULL;
  static thread_local bool  init= false;
  char here;
  if (!init) {
    init= true;
    // (the function exists from Windows 8 on, and the headers declare it only
    // for _WIN32_WINNT >= 0x0602: it is looked for at run time; without it, the
    // depth of the stack is not known)
    typedef void (WINAPI *limits_fn) (PULONG_PTR, PULONG_PTR);
    HMODULE k= GetModuleHandleA ("kernel32.dll");
    limits_fn f= k == NULL ? NULL : (limits_fn) GetProcAddress (k, "GetCurrentThreadStackLimits");
    if (f != NULL) {
      ULONG_PTR l= 0, h= 0;
      f (&l, &h);
      low= (char*) l;
    }
  }
  return scheme_remaining (&here, low == NULL ? -1L : (long) (&here - low));
}
#else
#  include <pthread.h>
#  include <sys/resource.h>
#  if defined (__FreeBSD__) || defined (__DragonFly__) || defined (__OpenBSD__)
#    include <pthread_np.h>
#  endif
#  if defined (__OpenBSD__)
#    include <signal.h>
#  endif
long
stack_remaining () {
  // (the low end of the stack of the thread is asked once for each thread)
  static thread_local char* low= NULL;
  static thread_local bool  init= false;
  char here;
  if (!init) {
    init= true;
#  if defined (__APPLE__)
    pthread_t t= pthread_self ();
    char* high= (char*) pthread_get_stackaddr_np (t);
    size_t size= pthread_get_stacksize_np (t);
    // (for the main thread, the system says 64 MB, the hard limit; the stack
    // is as large as the soft limit, 8 MB by default)
    if (pthread_main_np () != 0) {
      struct rlimit rl;
      if (getrlimit (RLIMIT_STACK, &rl) == 0 && rl.rlim_cur != RLIM_INFINITY &&
          (size_t) rl.rlim_cur < size)
        size= (size_t) rl.rlim_cur;
    }
    low= high - size;
#  elif defined (__linux__) || defined (__NetBSD__) || defined (__GLIBC__)
    pthread_attr_t a;
    if (pthread_getattr_np (pthread_self (), &a) == 0) {
      void* addr= NULL; size_t size= 0;
      if (pthread_attr_getstack (&a, &addr, &size) == 0) low= (char*) addr;
      pthread_attr_destroy (&a);
    }
#  elif defined (__FreeBSD__) || defined (__DragonFly__)
    pthread_attr_t a;
    pthread_attr_init (&a);
    if (pthread_attr_get_np (pthread_self (), &a) == 0) {
      void* addr= NULL; size_t size= 0;
      if (pthread_attr_getstack (&a, &addr, &size) == 0) low= (char*) addr;
    }
    pthread_attr_destroy (&a);
#  elif defined (__OpenBSD__)
    stack_t ss;
    if (pthread_stackseg_np (pthread_self (), &ss) == 0)
      low= (char*) ss.ss_sp - ss.ss_size;
#  endif
    // (on other systems the depth of the stack is not known: no check)
  }
  return scheme_remaining (&here, low == NULL ? -1L : (long) (&here - low));
}
#endif

int
tree_max_depth () {
  long left= stack_remaining ();
  if (left < 0) left= 8L * 1024L * 1024L;
  int n= (int) (left / 4096);
  return n < TREE_DEPTH_FLOOR? TREE_DEPTH_FLOOR: n;
}
