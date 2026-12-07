
/******************************************************************************
 * MODULE     : chez_tm.cpp
 * DESCRIPTION: Interface to the Chez Scheme kernel (C API)
 * COPYRIGHT  : (C) 2026
 *******************************************************************************
 * This software falls under the GNU general public license version 3 or later.
 * It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
 * in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
 ******************************************************************************/

#include "chez_tm.hpp"
#include "blackbox.hpp"
#include "file.hpp"
#include "converter.hpp"
#include "basic.hpp"
#include "../Scheme/glue.hpp"
#include "convert.hpp" // tree_to_texmacs, for printing blackboxes

#include <string.h>
#include <cstdio>
#include <cstdlib>  /* getenv, _fullpath/_MAX_PATH on Windows */
#include <exception>

/* ------------------------------------------------------------------------
 * Global engine state
 * ---------------------------------------------------------------------- */

tmscm tm_null= 0;
tmscm tm_blackbox_rtd= 0;
tmscm tm_make_blackbox= 0;
tmscm tm_eval_string_proc= 0;
tmscm tm_load_file_proc= 0;
tmscm tm_call_0_proc= 0;
tmscm tm_call_1_proc= 0;
tmscm tm_call_2_proc= 0;
tmscm tm_call_3_proc= 0;
tmscm tm_call_4_proc= 0;
tmscm tm_call_n_proc= 0;
tmscm tm_equal_pred= 0;
tmscm tm_string_to_symbol= 0;
tmscm object_stack= 0;

/* ------------------------------------------------------------------------
 * Shadow root stack for GC-safe C++ -> Scheme conversions
 * ---------------------------------------------------------------------- */

tmscm chez_root_stack_vec= 0;
iptr  chez_root_stack_top= 0;
iptr  chez_root_stack_cap= 0;

static const iptr CHEZ_ROOT_STACK_INIT_CAP= 512;

void
chez_root_stack_grow () {
  iptr new_cap= (chez_root_stack_cap == 0)
                ? CHEZ_ROOT_STACK_INIT_CAP
                : (chez_root_stack_cap * 2);
  tmscm old_vec= chez_root_stack_vec;
  tmscm new_vec= Smake_vector (new_cap, Sfixnum (0));
  /* Smake_vector is a pure C allocation and never synchronously runs GC.
     Lock new_vec before swapping so every live root stays pinned. */
  Slock_object (new_vec);
  for (iptr i= 0; i < chez_root_stack_top; i++)
    Svector_set (new_vec, i, Svector_ref (old_vec, i));
  chez_root_stack_vec= new_vec;
  chez_root_stack_cap= new_cap;
  if (old_vec != 0)
    Sunlock_object (old_vec);
}

extern "C" iptr
chez_root_stack_depth () {
  return chez_root_stack_top;
}

extern "C" iptr
chez_root_stack_capacity () {
  return chez_root_stack_cap;
}

/* ------------------------------------------------------------------------
 * Chez Scheme Threading & Concurrency Model
 *
 * TeXmacs runs single-threaded on the main GUI thread. The Scheme engine
 * is initialized and activated once at boot time by Sscheme_init() in
 * start_scheme(). It remains permanently active for the lifetime of the
 * process, avoiding per-call TLS activation/deactivation churn.
 *
 * TeXmacs C++ document trees (tree_rep, buffer) are strictly single-threaded
 * and non-reentrant; synchronization is handled at the Qt event loop level.
 * Therefore, the shims of the glue (glue_chez.cpp) and call_scheme take
 * no lock.
 * ---------------------------------------------------------------------- */

/* ------------------------------------------------------------------------
 * Basic list/equality predicates
 * ---------------------------------------------------------------------- */

bool
tmscm_is_list (tmscm obj) {
  /* Fast C-level cycle-detecting walk using Spairp/Scdr.
     Do NOT call Scheme (list?) here: C++ traversal functions
     like tmscm_to_scheme_tree call tmscm_is_list while holding unpinned tmscm
     pointers on the C++ stack; entering Scheme can trigger a copying GC which
     relocates the tree and causes a crash. */
  tmscm slow= obj, fast= obj;
  for (int i= 0; i < 1000000; i++) {
    if (Snullp (fast)) return true;
    if (!Spairp (fast)) return false;
    fast= Scdr (fast);
    if (Snullp (fast)) return true;
    if (!Spairp (fast)) return false;
    fast= Scdr (fast);
    slow= Scdr (slow);
    if (fast == slow) return false; /* cycle */
  }
  return false;
}

void
tmscm_wrong_type_arg (tmscm arg, int pos, const char* subr) {
  (void) arg;
  // a Scheme error, as with s7 and Guile: thrown without the crash report
  // and backtrace of tm_throw (0.2 s each); the shim of the glue returns it
  // to tm-glue-check, which raises wrong-type-arg
  throw string ("Wrong type argument in ") * string (subr ? subr : "unknown")
        * " at position " * as_string (pos);
}

bool
tmscm_is_equal (tmscm o1, tmscm o2) {
  /* Fast path: when comparing two top-level blackboxes from C++, unwrap and
     compare directly without crossing into Scheme.  Nested blackboxes inside
     pairs, vectors, or records are handled by Chez's native equal? via
     record-type-equal-procedure on tm-blackbox-rtd. */
  if (tmscm_is_blackbox (o1) && tmscm_is_blackbox (o2))
    return tmscm_to_blackbox (o1) == tmscm_to_blackbox (o2);
  return Sboolean_value (Scall2 (tm_equal_pred, o1, o2));
}

/* ------------------------------------------------------------------------
 * String and symbol conversions
 *
 * NOTE [String Encoding Duality & Raw Byte Invariant]:
 * TeXmacs C++ assumes the Scheme <-> C++ string bridge operates on raw 8-bit
 * bytes (1 Scheme character = 1 C++ byte), preserving exact byte fidelity for
 * binary assets (e.g. PNG images loaded via string-load / tmfs-load) as well
 * as Cork and raw UTF-8 byte streams.
 *
 * Do NOT use decode_from_utf8 / encode_as_utf8 here: treating raw binary bytes
 * >= 128 as UTF-8 expands them into multi-byte sequences (e.g. PNG magic 0x89
 * -> 0xC2 0x89), inflating and corrupting image data (see TODO_CHEZ.md).
 *
 * A Scheme string crosses as it is, one char per byte: no bytevector, and
 * nothing converted on the Scheme side (#947).  A character above 0xFF (only
 * integer->char makes one) reaches C++ in UTF-8, as string->cork-bytes
 * writes it.
 * ---------------------------------------------------------------------- */

tmscm
string_to_tmscm (string s) {
  return chez_bytes_to_string (N (s) == 0 ? "" : &s[0], (iptr) N (s));
}

string
tmscm_to_string (tmscm s) {
  if (Sstringp (s)) {
    iptr n= Sstring_length (s);
    string r ((int) n);
    for (iptr i= 0; i < n; i++) {
      unsigned int c= (unsigned int) Sstring_ref (s, i);
      if (c < 256) r[(int) i]= (char) c;
      else {
        // a character above 255: the rest goes through the UTF-8 path
        string t= r (0, (int) i);
        for (iptr j= i; j < n; j++) {
          unsigned int d= (unsigned int) Sstring_ref (s, j);
          if (d < 256) t << (char) d;
          else t << encode_as_utf8 (d);
        }
        return t;
      }
    }
    return r;
  }
  FAILED ("string expected in tmscm_to_string");
  return "";
}

static int caught_errors= 0;

int
scheme_caught_errors () {
  // the number of errors caught so far at the calls from C++ to Scheme
  // (tm-handle-call-error, tm-eval-string in boot-chez.scm), which then give
  // the error as their result: a caller can tell that an empty result comes
  // from an error (#705)
  return caught_errors;
}

extern "C" void
chez_count_caught_error () {
  caught_errors++;
}

/* A Scheme string of the bytes of s, one char per byte (boot-chez.scm).
   Not Sstring_of_length: it reads a (signed) char, and a byte >= 0x80 would
   become an invalid char (0xFFFFC3 for 0xC3). */
tmscm
chez_bytes_to_string (const char* s, iptr n) {
  tmscm r= Smake_string (n, 0);
  for (iptr i= 0; i < n; i++)
    Sstring_set (r, i, (unsigned char) s[i]);
  return r;
}

tmscm
symbol_to_tmscm (string s) {
  c_string _s (s);
  int i, n= N(s);
  for (i=0; i<n; i++)
    if (((unsigned char) s[i]) >= 0x80) break;
  if (i == n) return Sstring_to_symbol (_s);
  // Sstring_to_symbol reads signed chars too: the name has to be made first
  return Scall1 (tm_string_to_symbol, chez_bytes_to_string (_s, (iptr) n));
}

string
tmscm_to_symbol (tmscm s) {
  tmscm str= Ssymbol_to_string (s);
  iptr n= Sstring_length (str);
  string r;
  for (iptr i= 0; i < n; i++) {
    // byte strings (boot-chez.scm); a character above 255 in UTF-8
    unsigned int c= (unsigned int) Sstring_ref (str, i);
    if (c < 256) r << (char) c;
    else r << encode_as_utf8 (c);
  }
  return r;
}

/* ------------------------------------------------------------------------
 * Blackboxes
 * ---------------------------------------------------------------------- */

bool
tmscm_is_blackbox (tmscm t) {
  return Srecordp (t)
      && (Srecord_type (t) == tm_blackbox_rtd)
      && tmscm_is_int (Srecord_uniform_ref (t, 0))
      /* ptr is zeroed when reaped by the guardian; reject dead wrappers. */
      && (Sinteger_value (Srecord_uniform_ref (t, 0)) != 0);
}

tmscm
blackbox_to_tmscm (blackbox b) {
  blackbox* p= tm_new<blackbox> (b);
  return Scall1 (tm_make_blackbox, Sinteger ((iptr) p));
}

blackbox
tmscm_to_blackbox (tmscm t) {
  void* p= (void*) Sinteger_value (Srecord_uniform_ref (t, 0));
  if (!p) return blackbox ();
  return *((blackbox*) p);
}

extern "C" void
tmscm_delete_blackbox (void* p) {
  if (p) tm_delete ((blackbox*) p);
}

/* How a blackbox prints (record-writer of tm-blackbox, boot-chez.scm), as
   with Guile and s7: "<tree ...>", "<url a/b>"... */
extern "C" tmscm
tmscm_blackbox_to_string (uptr p) {
  string s= "<blackbox>";
  if (p) {
    blackbox b= *((blackbox*) p);
    int t= type_box (b);
    if (t == type_helper<tree>::id)
      s= "<tree " * tree_to_texmacs (open_box<tree> (b)) * ">";
    else if (t == type_helper<url>::id)
      s= "<url " * as_string (open_box<url> (b)) * ">";
    else if (t == type_helper<observer>::id) s= "<observer>";
    else if (t == type_helper<widget>::id) s= "<widget>";
    else if (t == type_helper<promise<widget> >::id) s= "<promise-widget>";
    else if (t == type_helper<command>::id) s= "<command>";
    else if (t == type_helper<modification>::id) s= "<modification>";
    else if (t == type_helper<patch>::id) s= "<patch>";
  }
  return string_to_tmscm (s);
}

extern "C" bool
tmscm_blackbox_equal (uptr p1, uptr p2) {
  if (p1 == p2) return true;
  if (!p1 || !p2) return false;
  return *((blackbox*) p1) == *((blackbox*) p2);
}

extern "C" iptr
tmscm_blackbox_hash (uptr p) {
  if (!p) return 0;
  blackbox* bb= (blackbox*) p;
  if (type_box (*bb) == type_helper<tree>::id) {
    return (iptr) hash (open_box<tree> (*bb));
  }
  return (iptr) type_box (*bb);
}

const char* current_glue_proc = NULL;

/* ------------------------------------------------------------------------
 * Scheme bootstrap
 *
 * No Scheme source lives in this file.  Everything the kernel needs on the
 * Scheme side -- tm-call-0..4/n, tm-load-file, tm-eval-string, the blackbox
 * guardian, the glue routines -- is defined in
 * TeXmacs/progs/kernel/boot/boot-chez.scm, which is in texmacs.boot, or
 * which initialize_scheme() loads with Chez's primitive `load'.
 *
 * The only Scheme knowledge retained here is the *names* of the bindings the
 * kernel caches, because Stop_level_value() has to look them up by symbol.
 * ---------------------------------------------------------------------- */

/* FAILED() takes a C string; the messages here are assembled at run time. */
static void
boot_failed (string msg) {
  c_string _msg (msg);
  fprintf (stderr, "ERROR: %s\n", (const char*) _msg);
  fflush (stderr);
  tm_throw ((const char*) _msg);
}

/* Path of the Scheme bootstrap.  init_texmacs() has already exported
   TEXMACS_PATH by the time the kernel starts, and a packaged .app sets it
   relative to the executable, so getenv is authoritative; the url() fallback
   covers a tree booted without the variable, where the path system still
   knows where the data directory is. */
static string
boot_scheme_path () {
  const char* env= getenv ("TEXMACS_PATH");
  if (env != NULL && env[0] != '\0')
    return string (env) * "/progs/kernel/boot/boot-chez.scm";
  return as_string (url ("$TEXMACS_PATH/progs/kernel/boot/boot-chez.scm"));
}

/* Evaluate a file in the interaction environment.  Chez's `load' is what we
   need here: the engine's guarded per-form loader (tm-load-file) is itself
   defined by the file being loaded. */
static void
load_scheme_file (string file) {
  ptr load_proc= Stop_level_value (Sstring_to_symbol ("load"));
  if (!Sprocedurep (load_proc))
    boot_failed ("Chez Scheme: 'load' is not bound, cannot load " * file);
  c_string _file (file);
  ptr str= Sstring_utf8 (_file, (iptr) N (file)); // a path for the system
  Slock_object (str);
  Scall1 (load_proc, str);
  Sunlock_object (str);
}

/* ------------------------------------------------------------------------
 * Evaluation and calls
 * ---------------------------------------------------------------------- */

tmscm
eval_scheme_file (string file) {
  // a path for the system: Chez encodes path strings in UTF-8
  c_string _file (file);
  return Scall1 (tm_load_file_proc, Sstring_utf8 (_file, (iptr) N (file)));
}

tmscm
eval_scheme (string s) {
  // Scheme strings are byte strings (boot-chez.scm): one char per byte
  c_string _s (s);
  return Scall1 (tm_eval_string_proc, chez_bytes_to_string (_s, (iptr) N (s)));
}

/* ------------------------------------------------------------------------
 * Procedure calls
 *
 * The arguments and results cross as they are (string_to_tmscm);
 * tm-call-0..4 / tm-call-n (boot-chez.scm) contain the errors.
 * ---------------------------------------------------------------------- */

static inline ptr
scall4 (ptr proc, ptr a1, ptr a2, ptr a3, ptr a4) {
  Sinitframe (4);
  Sput_arg (1, a1);
  Sput_arg (2, a2);
  Sput_arg (3, a3);
  Sput_arg (4, a4);
  return Scall (proc, 4);
}

static inline ptr
scall5 (ptr proc, ptr a1, ptr a2, ptr a3, ptr a4, ptr a5) {
  Sinitframe (5);
  Sput_arg (1, a1);
  Sput_arg (2, a2);
  Sput_arg (3, a3);
  Sput_arg (4, a4);
  Sput_arg (5, a5);
  return Scall (proc, 5);
}

tmscm
call_scheme (tmscm fun) {
  return Scall1 (tm_call_0_proc, fun);
}

tmscm
call_scheme (tmscm fun, tmscm a1) {
  return Scall2 (tm_call_1_proc, fun, a1);
}

tmscm
call_scheme (tmscm fun, tmscm a1, tmscm a2) {
  return Scall3 (tm_call_2_proc, fun, a1, a2);
}

tmscm
call_scheme (tmscm fun, tmscm a1, tmscm a2, tmscm a3) {
  return scall4 (tm_call_3_proc, fun, a1, a2, a3);
}

tmscm
call_scheme (tmscm fun, tmscm a1, tmscm a2, tmscm a3, tmscm a4) {
  return scall5 (tm_call_4_proc, fun, a1, a2, a3, a4);
}

tmscm
call_scheme (tmscm fun, array<tmscm> a) {
  int n= N (a);
  if (n == 0)
    return Scall2 (tm_call_n_proc, fun, tmscm_null ());
  ChezRoot r_fun (fun);
  ChezRoot r_list (tmscm_null ());
  for (int i= n - 1; i >= 0; i--)
    r_list.set (Scons (a[i], r_list.get ()));
  return Scall2 (tm_call_n_proc, r_fun.get (), r_list.get ());
}

extern "C" tmscm
chez_call_scheme_1 (tmscm fun, tmscm a1) {
  return call_scheme (fun, a1);
}

/* ------------------------------------------------------------------------
 * Routines of C++ outside the glue (chez_install_procedure, chez_tm.hpp)
 * ---------------------------------------------------------------------- */

struct chez_installed_procedure {
  const char* name;
  void*       func;
  int         args;
};

static array<chez_installed_procedure> chez_installed;
static int  chez_installed_defined= 0; // those of chez_installed defined
static bool chez_heap_ready= false;    // set by chez_cache_runtime_procedures

// (tm-glue-error message), as the shims of glue_chez.cpp make it; a wrong
// argument (TMSCM_ASSERT, tmscm_to_int) is an ordinary Scheme error, not
// reported on stderr
static tmscm
chez_installed_error (const char* name, const char* msg, iptr n) {
  string m (msg, (int) n);
  if (!starts (m, "Wrong type argument") && !starts (m, "Value out of range") &&
      !starts (m, "Wrong number of arguments"))
    fprintf (stderr, "[GLUE EXCEPTION in %s]: %s\n", name, msg);
  return Scons (Sstring_to_symbol ("tm-glue-error"),
                Scons (chez_bytes_to_string (msg, n),
                       (tm_null != NULL) ? tm_null : Snil));
}

/* the routine i applied to the list of arguments l; its errors are returned
   as (tm-glue-error message), which tm-glue-check raises */
extern "C" tmscm
chez_call_installed (int i, tmscm l) {
  typedef tmscm (*f0) ();
  typedef tmscm (*f1) (tmscm);
  typedef tmscm (*f2) (tmscm, tmscm);
  typedef tmscm (*f3) (tmscm, tmscm, tmscm);
  typedef tmscm (*f4) (tmscm, tmscm, tmscm, tmscm);
  if (i < 0 || i >= N (chez_installed)) return Svoid;
  const chez_installed_procedure& p= chez_installed[i];
  tmscm a[4];
  int n= 0;
  for (; n < 4 && Spairp (l); n++, l= Scdr (l)) a[n]= Scar (l);
  if (n != p.args || Spairp (l)) {
    // (tm-glue-raise gives the key wrong-number-of-args)
    string msg= string ("Wrong number of arguments to ") * p.name;
    c_string m (msg);
    return chez_installed_error (p.name, m, N (msg));
  }
  current_glue_proc= p.name;
  try {
    switch (p.args) {
    case 0: return ((f0) p.func) ();
    case 1: return ((f1) p.func) (a[0]);
    case 2: return ((f2) p.func) (a[0], a[1]);
    case 3: return ((f3) p.func) (a[0], a[1], a[2]);
    default: return ((f4) p.func) (a[0], a[1], a[2], a[3]);
    }
  }
  catch (const string& e) {
    c_string m (e);
    return chez_installed_error (p.name, m, N (e));
  }
  catch (const std::string& e) {
    return chez_installed_error (p.name, e.c_str (), (iptr) e.size ());
  }
  catch (const std::exception& e) {
    return chez_installed_error (p.name, e.what (), strlen (e.what ()));
  }
  catch (...) {
    return chez_installed_error (p.name, "<exception>", 11);
  }
}

// each routine queued by chez_install_procedure defined by
// tm-define-installed! (boot-chez.scm), not by eval: while texmacs.boot is
// loaded, an eval (which compiles) broke the bindings of the modules loaded
// after it
static void
chez_define_installed () {
  if (!chez_heap_ready) return;
  tmscm def= Stop_level_value (Sstring_to_symbol ("tm-define-installed!"));
  if (!Sprocedurep (def)) return;
  for (; chez_installed_defined < N (chez_installed); chez_installed_defined++) {
    int i= chez_installed_defined;
    Scall2 (def, Sstring_to_symbol (chez_installed[i].name), Sfixnum (i));
  }
}

void
chez_install_procedure (const char* name, void* func, int args) {
  chez_installed_procedure p= { name, func, args };
  chez_installed << p;
  if (chez_heap_ready) chez_define_installed ();
}

/* ------------------------------------------------------------------------
 * Dialect and initialization
 * ---------------------------------------------------------------------- */

string
scheme_dialect () {
  return "chez";
}

static bool s_chez_heap_built = false;

static bool
chez_heap_built () {
  return s_chez_heap_built;
}

static void
register_foreign_symbols () {
  Sforeign_symbol ("chez_heap_built", (void*) chez_heap_built);
  Sforeign_symbol ("chez_cache_runtime_procedures", (void*) chez_cache_runtime_procedures);
  Sforeign_symbol ("tmscm_delete_blackbox", (void*) tmscm_delete_blackbox);
  Sforeign_symbol ("tmscm_blackbox_equal", (void*) tmscm_blackbox_equal);
  Sforeign_symbol ("tmscm_blackbox_hash", (void*) tmscm_blackbox_hash);
  Sforeign_symbol ("tmscm_blackbox_to_string", (void*) tmscm_blackbox_to_string);
  Sforeign_symbol ("chez_count_caught_error", (void*) chez_count_caught_error);
  Sforeign_symbol ("chez_root_stack_depth", (void*) chez_root_stack_depth);
  Sforeign_symbol ("chez_root_stack_capacity", (void*) chez_root_stack_capacity);
  Sforeign_symbol ("chez_call_scheme_1", (void*) chez_call_scheme_1);
  Sforeign_symbol ("chez_call_installed", (void*) chez_call_installed);
}

static void
custom_init (void) {
  /* called by Sbuild_heap before loading the boot files */
  s_chez_heap_built = false;
  register_foreign_symbols ();
  /* The table of the glue is registered here, not in initialize_scheme(),
     because Sforeign_symbol() only writes to a C table: it needs neither the
     heap nor a Scheme call, so it is legal this early.  Doing it here is what
     lets boot-chez.scm -- and therefore any boot file evaluated during heap
     construction -- define the glue.  See docs/chez/04-cpp-binding.md. */
  initialize_glue_chez ();
}

#ifndef CHEZ_BOOT_DIR
#define CHEZ_BOOT_DIR ""
#endif

// The heap images of Chez (petite.boot, scheme.boot): those of
// SCHEMEHEAPDIRS, else those of TEXMACS_BOOT_PATH when it has them (the
// browser build keeps its wasm32 images and modules there, apart from those
// of a native build of the same tree), else those of TeXmacs/boot, which
// make CHEZ_MODULES copies there and which the packages carry, else those of
// the installation of Chez which texmacs.bin was linked with
static string
boot_dir () {
  const char* env= getenv ("SCHEMEHEAPDIRS");
  if (env != NULL && env[0] != '\0') return env;
  const char* bp= getenv ("TEXMACS_BOOT_PATH");
  if (bp != NULL && bp[0] != '\0' &&
      exists (url_system (string (bp) * "/petite.boot")) &&
      exists (url_system (string (bp) * "/scheme.boot")))
    return bp;
  string tm_path= get_env ("TEXMACS_PATH");
  if (N (tm_path) > 0 &&
      exists (url_system (tm_path * "/boot/petite.boot")) &&
      exists (url_system (tm_path * "/boot/scheme.boot")))
    return tm_path * "/boot";
  return CHEZ_BOOT_DIR;
}

extern bool is_server_started ();

static bool s_has_texmacs_boot = false;
static int s_argc = 0;
static char** s_argv = NULL;
static bool s_scheme_initialized = false;
static bool s_compile_modules = false;

string
scheme_init_file () {
  // -compile-modules runs the compiler of TeXmacs/progs to Chez modules;
  // otherwise the modules of texmacs.boot are already in the heap, and
  // init-texmacs-boot-file.so only finishes the initialization; without
  // texmacs.boot (TEXMACS_NO_BOOT=1), the compiled modules are loaded one
  // by one by init-texmacs-chez.scm
  if (s_compile_modules) return "$TEXMACS_PATH/progs/init-chez-compile.scm";
  if (s_has_texmacs_boot) {
    // the file itself: the string of the url with the alternatives
    // ({a:b}/init-texmacs-boot-file.so) is not read back as one by the
    // caller, which then did not find it whenever TEXMACS_BOOT_PATH was set
    url u= resolve (url ("$TEXMACS_BOOT_PATH:$TEXMACS_PATH/boot") *
                    "init-texmacs-boot-file.so");
    if (!is_none (u)) return as_string (u);
    return as_string (url ("$TEXMACS_PATH/boot/init-texmacs-boot-file.so"));
  }
  return "$TEXMACS_PATH/progs/init-texmacs-chez.scm";
}

static void
build_chez_heap () {
  if (s_scheme_initialized) return;
  s_scheme_initialized = true;

  if (is_server_started ()) {
    fprintf (stderr, "Chez Scheme: initializing heap with active TeXmacs server\n");
  } else {
    fprintf (stderr, "Chez Scheme: WARNING - initializing heap before TeXmacs server started\n");
  }
  fflush (stderr);

  Sscheme_init (NULL);
  string dir= boot_dir ();
  if (N (dir) > 0 && dir[N (dir) - 1] != '/') dir= dir * "/";
  Sregister_boot_file (c_string (dir * "petite.boot"));
  Sregister_boot_file (c_string (dir * "scheme.boot"));

  bool& is_compile_modules = s_compile_modules;
  for (int i = 1; i < s_argc; i++) {
    if (strcmp (s_argv[i], "-compile-modules") == 0 ||
        strcmp (s_argv[i], "--compile-modules") == 0 ||
        strcmp (s_argv[i], "-recompile-modules") == 0 ||
        strcmp (s_argv[i], "--recompile-modules") == 0) {
      is_compile_modules = true;
      break;
    }
  }

  if (!is_compile_modules) {
    string texmacs_boot = "";
    const char* no_boot = getenv ("TEXMACS_NO_BOOT");
    bool skip_boot = (no_boot != NULL && (strcmp (no_boot, "1") == 0 || strcmp (no_boot, "true") == 0));
    if (!skip_boot) {
      const char* env_boot = getenv ("TEXMACS_BOOT_FILE");
      if (env_boot != NULL && env_boot[0] != '\0' && exists (url_system (env_boot))) {
        texmacs_boot = env_boot;
      } else {
        const char* boot_env = getenv ("TEXMACS_BOOT_PATH");
        string cand_dir = (boot_env != NULL && boot_env[0] != '\0') ? string (boot_env) : "";
        if (N (cand_dir) == 0) {
          string tm_p = get_env ("TEXMACS_PATH");
          if (N (tm_p) > 0 && exists (url_system (tm_p * "/boot"))) cand_dir = tm_p * "/boot";
        }
        if (N (cand_dir) > 0) {
          string cand_boot = cand_dir * "/texmacs.boot";
          if (exists (url_system (cand_boot))) texmacs_boot = cand_boot;
        }
      }

      if (N (texmacs_boot) > 0) {
#if defined(_WIN32)
        char resolved[_MAX_PATH];
        if (_fullpath (resolved, c_string (texmacs_boot), _MAX_PATH) != NULL) {
          texmacs_boot = string (resolved);
        }
#else
        char resolved[PATH_MAX];
        if (realpath (c_string (texmacs_boot), resolved) != NULL) {
          texmacs_boot = string (resolved);
        }
#endif
        s_has_texmacs_boot = true;
        fprintf (stderr, "Chez Scheme: booting from boot file %s\n", (char*) c_string (texmacs_boot));
        Sregister_boot_file (c_string (texmacs_boot));
      }
    }
  }

  const char* execpath = (s_argv != NULL && s_argv[0] != NULL) ? s_argv[0] : "texmacs";
  Sbuild_heap (execpath, custom_init);
  s_chez_heap_built = true;
}

void
start_scheme (int argc, char** argv, void (*call_back) (int, char**)) {
  s_argc = argc;
  s_argv = argv;
  if (call_back != NULL) call_back (argc, argv);
  if (s_scheme_initialized) Sscheme_deinit ();
}

/* ------------------------------------------------------------------------
 * Initialization
 * ---------------------------------------------------------------------- */

extern "C" void
chez_cache_runtime_procedures () {
  // Only run once, can be invoked from scheme or C++.
  if (object_stack != 0) return;
  tm_null= Stop_level_value (Sstring_to_symbol ("tmscm-null"));
  Slock_object (tm_null);
  tm_blackbox_rtd= Stop_level_value (Sstring_to_symbol ("tm-blackbox-rtd"));
  ASSERT (tm_blackbox_rtd != 0 && Srecordp (tm_blackbox_rtd),
          "tm-blackbox-rtd must be a record type descriptor");
  Slock_object (tm_blackbox_rtd);
  tm_make_blackbox= Stop_level_value (Sstring_to_symbol ("tm-make-blackbox"));
  ASSERT (tm_make_blackbox != 0 && Sprocedurep (tm_make_blackbox),
          "tm-make-blackbox must be a procedure");
  Slock_object (tm_make_blackbox);
  tm_eval_string_proc= Stop_level_value (Sstring_to_symbol ("tm-eval-string"));
  ASSERT (tm_eval_string_proc != 0 && Sprocedurep (tm_eval_string_proc),
          "tm-eval-string must be a procedure");
  Slock_object (tm_eval_string_proc);
  tm_load_file_proc= Stop_level_value (Sstring_to_symbol ("tm-load-file"));
  ASSERT (tm_load_file_proc != 0 && Sprocedurep (tm_load_file_proc),
          "tm-load-file must be a procedure");
  Slock_object (tm_load_file_proc);
  tm_call_0_proc= Stop_level_value (Sstring_to_symbol ("tm-call-0"));
  Slock_object (tm_call_0_proc);
  tm_call_1_proc= Stop_level_value (Sstring_to_symbol ("tm-call-1"));
  Slock_object (tm_call_1_proc);
  tm_call_2_proc= Stop_level_value (Sstring_to_symbol ("tm-call-2"));
  Slock_object (tm_call_2_proc);
  tm_call_3_proc= Stop_level_value (Sstring_to_symbol ("tm-call-3"));
  Slock_object (tm_call_3_proc);
  tm_call_4_proc= Stop_level_value (Sstring_to_symbol ("tm-call-4"));
  Slock_object (tm_call_4_proc);
  tm_call_n_proc= Stop_level_value (Sstring_to_symbol ("tm-call-n"));
  Slock_object (tm_call_n_proc);
  tm_equal_pred= Stop_level_value (Sstring_to_symbol ("equal?"));
  ASSERT (tm_equal_pred != 0 && Sprocedurep (tm_equal_pred),
          "equal? must be a procedure");
  Slock_object (tm_equal_pred);
  tm_string_to_symbol= Stop_level_value (Sstring_to_symbol ("string->symbol"));
  ASSERT (tm_string_to_symbol != 0 && Sprocedurep (tm_string_to_symbol),
          "string->symbol must be a procedure");
  Slock_object (tm_string_to_symbol);
  object_stack= Stop_level_value (Sstring_to_symbol ("object-stack"));
  Slock_object (object_stack);
  if (chez_root_stack_vec == 0)
    chez_root_stack_grow ();
  // the routines of C++ outside the glue (the page: web-files...), queued
  // by gui_open before the heap was built: defined now, before the modules
  // of texmacs.boot run, whose top-level forms may ask for them
  // (tm-server.scm: (defined? 'web-javascript))
  chez_heap_ready= true;
  chez_define_installed ();
}

void
initialize_scheme () {
  /* Build the Scheme heap now that the TeXmacs server (the_server) has started.
     This ensures custom_init() and any registered boot files (e.g. texmacs.boot)
     can safely interact with the server and glue procedures without hitting
     uninitialized server crashes. */
  build_chez_heap ();

  if (!s_has_texmacs_boot) {
    string boot= boot_scheme_path ();
    if (!exists (url_system (boot)))
      boot_failed ("Chez Scheme: bootstrap file not found: " * boot);
    fprintf (stderr, "Chez Scheme: loading %s\n", (char*) c_string (boot));
    fflush (stderr);
    load_scheme_file (boot);
  }

  // already done by the last form of boot-chez.scm; a no-op then
  chez_cache_runtime_procedures ();

  if (s_has_texmacs_boot) {
    eval_scheme ("(define *texmacs-boot-mode* 'boot)");
  }

  fprintf (stderr, "Chez Scheme: %d native glue procedures registered\n",
           chez_glue_procedure_count ());
  fflush (stderr);

  // (the routines of C++ outside the glue: done by
  // chez_cache_runtime_procedures above, a no-op here)
  chez_define_installed ();
}
