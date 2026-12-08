
/******************************************************************************
* MODULE     : glue.cpp
* DESCRIPTION: Glue for linking TeXmacs commands to scheme
* COPYRIGHT  : (C) 1999-2011  Joris van der Hoeven and Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "glue.hpp"
#include "build_revision.hpp"
#include "gui_test.hpp"

// the glue type uint (see build-glue): the C library of macOS declares it,
// that of the browser build does not (a typedef may be repeated in C++)
typedef unsigned int uint;

#include "promise.hpp"
#include "tree.hpp"
#include "drd_mode.hpp"
#include "tree_search.hpp"
#include "modification.hpp"
#include "patch.hpp"

#include "boxes.hpp"
#include "editor.hpp"
#include "server.hpp"
#include "typesetter.hpp" // get_typeset_check_mismatches
#include "universal.hpp"
#include "convert.hpp"
#include "stack_guard.hpp"
#include "file.hpp"
#ifdef USE_GS
#include "Ghostscript/gs_utilities.hpp"
#endif
#include "locale.hpp"
#include "iterator.hpp"
#include "Freetype/tt_tools.hpp"
#include "Database/database.hpp"
#include "Sqlite3/sqlite3.hpp"
#ifdef USE_TREE_SITTER
#include "TreeSitter/tree_sitter_glue.hpp"
#include "TreeSitter/syntax_region.hpp"
#include "TreeSitter/ts_highlight.hpp"
#endif
#include "Updater/tm_updater.hpp"

tmscm 
blackboxP (tmscm t) {
  bool b= tmscm_is_blackbox (t);
  return bool_to_tmscm (b);
}

#if 0
template<class T> tmscm box_to_tmscm (T o) {
  return blackbox_to_tmscm (close_box<T> (o)); }
template<class T> T tmscm_to_box (tmscm obj) { 
  return open_box<T>(tmscm_to_blackbox (obj));  }
template<class T> tmscm cmp_box (tmscm o1, tmscm o2) { 
  return bool_to_tmscm (tmscm_to_box<T> (o1) == tmscm_to_box<T> (o2)); }
template<class T> tmscm boxP (tmscm t) {
  bool b= tmscm_is_blackbox (t) && 
          (type_box (blackboxvalue(t)) == type_helper<T>::id);
  return bool_to_tmscm (b);
}
#endif

/******************************************************************************
* Miscellaneous routines for use by glue only
******************************************************************************/

string original_path;

string
get_original_path () {
  return original_path;
}

string
texmacs_version (string which) {
  if (which == "tgz") return TM_DEVEL;
  if (which == "rpm") return TM_DEVEL_RELEASE;
  if (which == "stgz") return TM_STABLE;
  if (which == "srpm") return TM_STABLE_RELEASE;
  if (which == "devel") return TM_DEVEL;
  if (which == "stable") return TM_STABLE;
  if (which == "devel-release") return TM_DEVEL_RELEASE;
  if (which == "stable-release") return TM_STABLE_RELEASE;
  if (which == "revision") return get_build_revision ();
  return TEXMACS_VERSION;
}

void
set_fast_environments (bool b) {
  enable_fastenv= b;
}

void
win32_display (string s) {
  cout << s;
  cout.flush ();
}

void
tm_output (string s) {
  cout << s;
  cout.flush ();
}

void
tm_errput (string s) {
  cerr << s;
  cerr.flush ();
}

void
cpp_error () {
  //char *np= 0; *np= 1;
  FAILED ("an error occurred");
}

array<int>
get_bounding_rectangle (tree t) {
  editor ed= get_current_editor ();
  rectangle wr= ed -> get_window_extents ();
  path p= reverse (obtain_ip (t));
  selection sel= ed->search_selection (p * start (t), p * end (t));
  SI sz= ed->get_pixel_size ();
  double sf= ((double) sz) / 256.0;
  rectangle r (0, 0, 0, 0);
  if (!is_nil (sel->rs)) {
    rectangle selr= least_upper_bound (sel->rs) / sf;
    r= translate (selr, wr->x1, wr->y2);
  }
  array<int> ret;
  ret << ((int) r->x1) << ((int) r->y1) << ((int) r->x2) << ((int) r->y2);
  //ret << (r->x1/PIXEL) << (r->y1/PIXEL) << (r->x2/PIXEL) << (r->y2/PIXEL);
  return ret;
}

bool use_mupdf_pdf (); // printer.cpp
bool use_pdf ();       // printer.cpp

bool
supports_native_pdf () {
#ifdef PDF_RENDERER
  return true;
#else
#ifdef MUPDF_RENDERER
  // The writer on MuPDF is a native PDF renderer too, when it is the one
  // chosen. Saying so keeps the Scheme side and the C++ side of the same
  // mind: printer-file-suffix would otherwise ask for PostScript while
  // use_pdf () was writing a PDF (see docs/pdf-output-with-mupdf.md).
  return use_mupdf_pdf ();
#else
  return false;
#endif
#endif
}

// Is a PDF target written by the MuPDF renderer? (as print_doc and printer
// decide; for pdf-encryption?, since only that renderer encrypts)
bool
mupdf_writes_pdf () {
  return use_pdf () && use_mupdf_pdf ();
}

bool
supports_ghostscript () {
#ifdef USE_GS
  return true;
#else
  return false;
#endif
}

string
get_gs_executable () {
#ifdef USE_GS
  return gs_executable ();
#else
  return "";
#endif
}

bool
is_busy_versioning () {
  return busy_versioning;
}

array<SI>
get_screen_size () {
  array<SI> r;
  SI w, h;
  gui_root_extents (w, h);
  r << w << h;
  return r;
}

/******************************************************************************
* Redirections
******************************************************************************/

void
cout_buffer () {
  cout.buffer ();
}

string
cout_unbuffer () {
  return cout.unbuffer ();
}

/******************************************************************************
* Basic assertions
******************************************************************************/

#define TMSCM_ASSERT_STRING(s,arg,rout) \
TMSCM_ASSERT (tmscm_is_string (s), s, arg, rout)
#define TMSCM_ASSERT_BOOL(flag,arg,rout) \
TMSCM_ASSERT (tmscm_is_bool (flag), flag, arg, rout)
#define TMSCM_ASSERT_INT(i,arg,rout) \
TMSCM_ASSERT (tmscm_is_int (i), i, arg, rout);
#define TMSCM_ASSERT_UINT(i,arg,rout) \
TMSCM_ASSERT (tmscm_is_int (i) && tmscm_to_int (i) >= 0, i, arg, rout);
#define TMSCM_ASSERT_DOUBLE(i,arg,rout) \
  TMSCM_ASSERT (tmscm_is_double (i), i, arg, rout);
//TMSCM_ASSERT (SCM_REALP (i), i, arg, rout);
#define TMSCM_ASSERT_URL(u,arg,rout) \
TMSCM_ASSERT (tmscm_is_url (u) || tmscm_is_string (u), u, arg, rout)
#define TMSCM_ASSERT_MODIFICATION(m,arg,rout) \
TMSCM_ASSERT (tmscm_is_modification (m), m, arg, rout)
#define TMSCM_ASSERT_PATCH(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_patch (p), p, arg, rout)
#define TMSCM_ASSERT_BLACKBOX(t,arg,rout) \
TMSCM_ASSERT (tmscm_is_blackbox (t), t, arg, rout)
#define TMSCM_ASSERT_SYMBOL(s,arg,rout) \
  TMSCM_ASSERT (tmscm_is_symbol (s), s, arg, rout)
//TMSCM_ASSERT (SCM_NFALSEP (tmscm_symbol_p (s)), s, arg, rout)

#define TMSCM_ASSERT_OBJECT(a,b,c)
// no check

// a function of Scheme given to the lower layers (services.hpp)
typedef blackbox service_callback;
#define TMSCM_ASSERT_SERVICE_CALLBACK(a,b,c)
// no check
static inline service_callback
tmscm_to_service_callback (tmscm f) {
  return callback_box (tmscm_to_object (f));
}

/******************************************************************************
* Tree labels
******************************************************************************/

#define TMSCM_ASSERT_TREE_LABEL(p,arg,rout) TMSCM_ASSERT_SYMBOL(p,arg,rout)

tmscm 
tree_label_to_tmscm (tree_label l) {
  string s= as_string (l);
  return symbol_to_tmscm (s);
}

tree_label
tmscm_to_tree_label (tmscm p) {
  string s= tmscm_to_symbol (p);
  return make_tree_label (s);
}

/******************************************************************************
* Trees
******************************************************************************/

#define TMSCM_ASSERT_TREE(t,arg,rout) TMSCM_ASSERT (tmscm_is_tree (t), t, arg, rout)


bool
tmscm_is_tree (tmscm u) {
  return (tmscm_is_blackbox (u) && 
         (type_box (tmscm_to_blackbox(u)) == type_helper<tree>::id));
}

tmscm 
tree_to_tmscm (tree o) {
  return blackbox_to_tmscm (close_box<tree> (o));
}

tree
tmscm_to_tree (tmscm obj) {
  return open_box<tree>(tmscm_to_blackbox (obj));
}

tmscm 
treeP (tmscm t) {
  bool b= tmscm_is_blackbox (t) && 
          (type_box (tmscm_to_blackbox(t)) == type_helper<tree>::id);
  return bool_to_tmscm (b);
}

tree
coerce_string_tree (string s) {
  return s;
}

string
coerce_tree_string (tree t) {
  return as_string (t);
}

tree
tree_ref (tree t, int i) {
  return t[i];
}

tree
tree_set (tree t, int i, tree u) {
  t[i]= u;
  return u;
}

tree
tree_range (tree t, int i, int j) {
  return t(i,j);
}

tree
tree_append (tree t1, tree t2) {
  return t1 * t2;
}

bool
tree_active (tree t) {
  path ip= obtain_ip (t);
  return is_nil (ip) || last_item (ip) != DETACHED;
}

// The children of a compound tree; an atomic tree has none, and A would
// read its string as an array of trees
array<tree>
tree_children (tree t) {
  TMSCM_ASSERT (is_compound (t), tree_to_tmscm (t), TMSCM_ARG1,
                "tree-children");
  return A (t);
}

tree
tree_child_insert (tree t, int pos, tree x) {
  //cout << "t= " << t << "\n";
  //cout << "x= " << x << "\n";
  TMSCM_ASSERT (is_compound (t) && pos >= 0 && pos <= N(t),
                tree_to_tmscm (t), TMSCM_ARG1, "tree-child-insert");
  int i, n= N(t);
  tree r (t, n+1);
  for (i=0; i<pos; i++) r[i]= t[i];
  r[pos]= x;
  for (i=pos; i<n; i++) r[i+1]= t[i];
  return r;
}

/******************************************************************************
* Document modification routines
******************************************************************************/

extern tree the_et;

// The edits below raise an error when they do not apply to the tree, as
// modification-applicable? would say; without the check, an edit at a
// wrong position or of the wrong kind of tree crashes TeXmacs
#define TREE_EDIT_ASSERT(ok, r, name) \
  TMSCM_ASSERT (ok, tree_to_tmscm (r), TMSCM_ARG1, name)

tree
tree_assign (tree r, tree t) {
  path ip= copy (obtain_ip (r));
  if (ip_attached (ip)) {
    assign (reverse (ip), copy (t));
    return subtree (the_et, reverse (ip));
  }
  else {
    assign (r, copy (t));
    return r;
  }
}

tree
tree_insert (tree r, int pos, tree t) {
  TREE_EDIT_ASSERT (is_applicable (r, mod_insert (path (), pos, t)), r,
                    "tree-var-insert");
  path ip= copy (obtain_ip (r));
  if (ip_attached (ip)) {
    insert (reverse (path (pos, ip)), copy (t));
    return subtree (the_et, reverse (ip));
  }
  else {
    insert (r, pos, copy (t));
    return r;
  }
}

tree
tree_remove (tree r, int pos, int nr) {
  TREE_EDIT_ASSERT (is_applicable (r, mod_remove (path (), pos, nr)), r,
                    "tree-remove");
  path ip= copy (obtain_ip (r));
  if (ip_attached (ip)) {
    remove (reverse (path (pos, ip)), nr);
    return subtree (the_et, reverse (ip));
  }
  else {
    remove (r, pos, nr);
    return r;
  }
}

tree
tree_split (tree r, int pos, int at) {
  TREE_EDIT_ASSERT (is_applicable (r, mod_split (path (), pos, at)), r,
                    "tree-split");
  path ip= copy (obtain_ip (r));
  if (ip_attached (ip)) {
    split (reverse (path (at, pos, ip)));
    return subtree (the_et, reverse (ip));
  }
  else {
    split (r, pos, at);
    return r;
  }
}

tree
tree_join (tree r, int pos) {
  TREE_EDIT_ASSERT (is_compound (r) &&
                    is_applicable (r, mod_join (path (), pos)), r,
                    "tree-join");
  path ip= copy (obtain_ip (r));
  if (ip_attached (ip)) {
    join (reverse (path (pos, ip)));
    return subtree (the_et, reverse (ip));
  }
  else {
    join (r, pos);
    return r;
  }
}

tree
tree_assign_node (tree r, tree_label op) {
  path ip= copy (obtain_ip (r));
  if (ip_attached (ip)) {
    assign_node (reverse (ip), op);
    return subtree (the_et, reverse (ip));
  }
  else {
    assign_node (r, op);
    return r;
  }
}

tree
tree_insert_node (tree r, int pos, tree t) {
  path ip= copy (obtain_ip (r));
  if (ip_attached (ip)) {
    insert_node (reverse (path (pos, ip)), copy (t));
    return subtree (the_et, reverse (ip));
  }
  else {
    insert_node (r, pos, copy (t));
    return r;
  }
}

tree
tree_remove_node (tree r, int pos) {
  path ip= copy (obtain_ip (r));
  if (ip_attached (ip)) {
    remove_node (reverse (path (pos, ip)));
    return subtree (the_et, reverse (ip));
  }
  else {
    remove_node (r, pos);
    return r;
  }
}

/******************************************************************************
* Scheme trees
******************************************************************************/

#define TMSCM_ASSERT_SCHEME_TREE(p,arg,rout)

#ifdef USE_CHEZ
/* Chez's copying GC does not scan the C stack: holding an unrooted tmscm tail
   pointer across allocating or Scheme-calling conversions (e.g. Scall1 in
   blackbox_to_tmscm) can lose or corrupt partially built lists.  Root the
   accumulator on the permanently-locked shadow root stack (ChezRoot) and
   build cons cells directly -- zero per-node locking, zero temporary
   vectors, and zero C-to-Scheme callbacks. */
template <typename Array, typename Conv>
static tmscm
chez_array_to_tmscm (Array& a, Conv conv) {
  iptr n= N(a);
  if (n == 0) return tmscm_null ();
  if (n == 1) return Scons (conv (a[0]), tmscm_null ());
  ChezRoot acc;
  tmscm tail= Scons (conv (a[(int) (n - 1)]), tmscm_null ());
  acc.set (tail);
  for (iptr i= n - 2; i >= 1; i--) {
    tmscm elem= conv (a[(int) i]);
    tail= Scons (elem, acc.get ());
    acc.set (tail);
  }
  tmscm first= conv (a[0]);
  return Scons (first, acc.get ());
}

template <typename List, typename Conv>
static tmscm
chez_list_to_tmscm (List l, Conv conv) {
  if (is_nil (l)) return tmscm_null ();
  tmscm first= Scons (conv (l->item), tmscm_null ());
  l= l->next;
  if (is_nil (l)) return first;
  ChezRoot head (first);
  ChezRoot tail (first);
  for (; !is_nil (l); l= l->next) {
    tmscm elem= conv (l->item);
    tmscm cell= Scons (elem, tmscm_null ());
    Sset_cdr (tail.get (), cell);
    if (!is_nil (l->next)) tail.set (cell);
  }
  return head.get ();
}

template <typename Map, typename KeyConv, typename ValConv>
static tmscm
chez_hashmap_to_tmscm (Map& t, KeyConv key_conv, ValConv val_conv) {
  auto it= iterate (t);
  if (!it->busy ()) return tmscm_null ();
  ChezRoot acc (tmscm_null ());
  ChezRoot key;
  while (it->busy ()) {
    auto s= it->next ();
    key.set (key_conv (s));
    tmscm val= val_conv (t[s]);
    tmscm entry= Scons (key.get (), val);
    acc.set (Scons (entry, acc.get ()));
  }
  return acc.get ();
}
#endif

tmscm 
scheme_tree_to_tmscm (scheme_tree t) {
  tmscm_builder building;
  if (is_atomic (t)) {
    string s= t->label;
    if (s == "#t") return tmscm_true ();
    if (s == "#f") return tmscm_false ();
    if (is_int (s)) return int_to_tmscm (as_int (s));
    if (is_double (s)) return double_to_tmscm (as_double (s));
    if (is_quoted (s))
      return string_to_tmscm (scm_unquote (s));
    //if ((N(s)>=2) && (s[0]=='\42') && (s[N(s)-1]=='\42'))
    //return string_to_tmscm (s (1, N(s)-1));
    if (N(s) >= 1 && s[0] == '\'') return symbol_to_tmscm (s (1, N(s)));
    return symbol_to_tmscm (s);
  }
  else {
#ifdef USE_CHEZ
    return chez_array_to_tmscm (t, scheme_tree_to_tmscm);
#else
    int i;
    tmscm p= tmscm_null ();
    for (i=N(t)-1; i>=0; i--)
      p= tmscm_cons (scheme_tree_to_tmscm (t[i]), p);
    return p;
#endif
  }
}

/******************************************************************************
* Lists of Scheme nested too deep
******************************************************************************/

// A list of Scheme made into a tree is cut at the depth which the editor can
// take (tree_max_depth, as the reader of .tm files does): deeper, the
// conversion itself, and then the recursions of C++ on the tree (the
// typesetter, the paths, the converters...), overflowed the stack, a crash
// under every Scheme (#813). What is deeper is an error "nesting too deep"
// (in a table, a cell with the error: texmacs_nesting_error); one warning
// for each conversion which cuts. The cuts are not counted with those of the
// reader (texmacs-skipped-nestings, which marks a buffer whose file was cut):
// a tree which the reader cut, converted to Scheme and back deeper in the
// stack, is cut again a few levels higher, also while another buffer loads

struct tmscm_depth_cap {
  int max;  // deeper lists are cut
  int cut;  // the number of lists cut
  int at;   // the least depth at which a list was cut
  tmscm_depth_cap (): max (tree_max_depth ()), cut (0), at (max) {}
  bool too_deep (int depth) {
    if (!tree_too_deep (depth, max)) return false;
    if (depth < at) at= depth;
    return true; }
  void done (const char* what) {
    if (cut == 0) return;
    convert_warning << "Scheme " << what << " nested deeper than "
                    << at << " levels cut" << LF; }
};

static scheme_tree
tmscm_to_scheme_tree (tmscm p, int depth, tmscm_depth_cap& cap) {
  if (tmscm_is_list (p)) {
    if (cap.too_deep (depth)) {
      cap.cut++;
      tmscm f= tmscm_is_pair (p)? tmscm_car (p): tmscm_null ();
      string name= tmscm_is_symbol (f)? tmscm_to_symbol (f): string ("");
      return tree_to_scheme_tree (texmacs_nesting_error (name));
    }
    tree t (TUPLE);
    while (!tmscm_is_null (p)) {
      t << tmscm_to_scheme_tree (tmscm_car (p), depth + 1, cap);
      p= tmscm_cdr (p);
    }
    return t;
  }
  if (tmscm_is_symbol (p)) return tmscm_to_symbol (p);
  if (tmscm_is_string (p)) return scm_quote (tmscm_to_string (p));
  //if (tmscm_is_string (p)) return "\"" * tmscm_to_string (p) * "\"";
  if (tmscm_is_int (p)) return as_string ((int) tmscm_to_int (p));
  if (tmscm_is_double (p)) return as_string (tmscm_to_double (p));
  if (tmscm_is_bool (p)) return (tmscm_to_bool (p)? string ("#t"): string ("#f"));
  if (tmscm_is_tree (p)) return tree_to_scheme_tree (tmscm_to_tree (p));
  return "?";
}

scheme_tree
tmscm_to_scheme_tree (tmscm p) {
  tmscm_depth_cap cap;
  scheme_tree t= tmscm_to_scheme_tree (p, 0, cap);
  cap.done ("list");
  return t;
}

/******************************************************************************
* Content
******************************************************************************/

static bool
tmscm_is_content (tmscm p, int depth, tmscm_depth_cap& cap) {
  if (tmscm_is_string (p) || tmscm_is_tree (p)) return true;
  else if (!tmscm_is_pair (p) || !tmscm_is_symbol (tmscm_car (p))) return false;
  // (what is deeper is not looked at: the conversion cuts it)
  else if (cap.too_deep (depth)) return true;
  else {
    for (p= tmscm_cdr (p); tmscm_is_pair (p); p= tmscm_cdr (p))
      if (!tmscm_is_content (tmscm_car (p), depth + 1, cap)) return false;
    return tmscm_is_null (p);
  }
}

bool
tmscm_is_content (tmscm p) {
  tmscm_depth_cap cap;
  return tmscm_is_content (p, 0, cap);
}

#define content tree
#define TMSCM_ASSERT_CONTENT(p,arg,rout) \
   TMSCM_ASSERT (tmscm_is_content (p), p, arg, rout)
#define content_to_tmscm tree_to_tmscm

static tree
tmscm_to_content (tmscm p, int depth, tmscm_depth_cap& cap) {
  if (tmscm_is_string (p)) return tmscm_to_string (p);
  if (tmscm_is_tree (p)) return tmscm_to_tree (p);
  if (tmscm_is_pair (p)) {
    if (!tmscm_is_symbol (tmscm_car (p))) return "?";
    if (cap.too_deep (depth)) {
      cap.cut++;
      return texmacs_nesting_error (tmscm_to_symbol (tmscm_car (p)));
    }
    tree t (make_tree_label (tmscm_to_symbol (tmscm_car (p))));
    p= tmscm_cdr (p);
    while (!tmscm_is_null (p)) {
      t << tmscm_to_content (tmscm_car (p), depth + 1, cap);
      p= tmscm_cdr (p);
    }
    return t;
  }
  return "?";
}

tree
tmscm_to_content (tmscm p) {
  tmscm_depth_cap cap;
  tree t= tmscm_to_content (p, 0, cap);
  cap.done ("content");
  return t;
}

tmscm 
contentP (tmscm t) {
  bool b= tmscm_is_content (t);
  return bool_to_tmscm (b);
}

/******************************************************************************
* Paths
******************************************************************************/

bool
tmscm_is_path (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_int (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_PATH(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_path (p), p, arg, rout)

tmscm 
path_to_tmscm (path p) {
#ifdef USE_CHEZ
  return chez_list_to_tmscm (p, int_to_tmscm);
#else
  tmscm_builder building;
  if (is_nil (p)) return tmscm_null ();
  else return tmscm_cons (int_to_tmscm (p->item), path_to_tmscm (p->next));
#endif
}

path
tmscm_to_path (tmscm p) {
  // (a loop: a recursion along the list overflowed the stack for long ones)
  array<int> a;
  for (; !tmscm_is_null (p); p= tmscm_cdr (p)) {
#ifdef USE_CHEZ
    // Chez's tmscm_car does not check its argument
    if (!tmscm_is_pair (p) || !tmscm_is_int (tmscm_car (p))) return path ();
#endif
    a << (int) tmscm_to_int (tmscm_car (p));
  }
  path r;
  for (int i= N(a) - 1; i >= 0; i--) r= path (a[i], r);
  return r;
}


/******************************************************************************
* Observers
******************************************************************************/

#define TMSCM_ASSERT_OBSERVER(o,arg,rout) \
TMSCM_ASSERT (tmscm_is_observer (o), o, arg, rout)


bool
tmscm_is_observer (tmscm o) {
  return (tmscm_is_blackbox (o) &&
         (type_box (tmscm_to_blackbox(o)) == type_helper<observer>::id));
}

tmscm 
observer_to_tmscm (observer o) {
  return blackbox_to_tmscm (close_box<observer> (o));
}

static observer
tmscm_to_observer (tmscm obj) {
  return open_box<observer>(tmscm_to_blackbox (obj));
}

tmscm 
observerP (tmscm t) {
  bool b= tmscm_is_blackbox (t) && 
  (type_box (tmscm_to_blackbox(t)) == type_helper<observer>::id);
  return bool_to_tmscm (b);
}


/******************************************************************************
* Widgets
******************************************************************************/

#define TMSCM_ASSERT_WIDGET(o,arg,rout) \
TMSCM_ASSERT (tmscm_is_widget (o), o, arg, rout)

bool
tmscm_is_widget (tmscm u) {
  return (tmscm_is_blackbox (u) &&
         (type_box (tmscm_to_blackbox(u)) == type_helper<widget>::id));
}


static tmscm 
widget_to_tmscm (widget o) {
  return blackbox_to_tmscm (close_box<widget> (o));
}

widget
tmscm_to_widget (tmscm o) {
  return open_box<widget> (tmscm_to_blackbox (o));
}

/******************************************************************************
* Commands
******************************************************************************/

#define TMSCM_ASSERT_COMMAND(o,arg,rout) \
TMSCM_ASSERT (tmscm_is_command (o), o, arg, rout)

bool
tmscm_is_command (tmscm u) {
  return (tmscm_is_blackbox (u) && 
      (type_box (tmscm_to_blackbox(u)) == type_helper<command>::id));
}

static tmscm 
command_to_tmscm (command o) {
  return blackbox_to_tmscm (close_box<command> (o));
}

command
tmscm_to_command (tmscm o) {
  return open_box<command> (tmscm_to_blackbox (o));
}

// a command as a value of Scheme, which command-eval runs (scheme.hpp)
object
command_object (command c) {
  return tmscm_to_object (command_to_tmscm (c));
}

/******************************************************************************
*  Widget Factory
******************************************************************************/

typedef promise<widget> promise_widget;

#define TMSCM_ASSERT_PROMISE_WIDGET(o,arg,rout) \
TMSCM_ASSERT (tmscm_is_promise_widget (o), o, arg, rout)

bool
tmscm_is_promise_widget (tmscm u) {
  return (tmscm_is_blackbox (u) && 
         (type_box (tmscm_to_blackbox(u)) == type_helper<promise_widget>::id));
}

static tmscm 
promise_widget_to_tmscm (promise_widget o) {
  return blackbox_to_tmscm (close_box<promise_widget> (o));
}

static promise_widget
tmscm_to_promise_widget (tmscm o) {
  return open_box<promise_widget> (tmscm_to_blackbox (o));
}

/******************************************************************************
* Urls
******************************************************************************/

bool
tmscm_is_url (tmscm u) {
  return (tmscm_is_blackbox (u)
              && (type_box (tmscm_to_blackbox(u)) == type_helper<url>::id))
         || (tmscm_is_string(u));
}

tmscm 
url_to_tmscm (url u) {
  return blackbox_to_tmscm (close_box<url> (u));
}

url
tmscm_to_url (tmscm obj) {
  if (tmscm_is_string (obj))
#ifdef OS_MINGW
    return url_system (tmscm_to_string (obj));
#else
  return tmscm_to_string (obj);
#endif
#ifdef USE_CHEZ
  if (!tmscm_is_blackbox (obj) || (type_box (tmscm_to_blackbox (obj)) != type_helper<url>::id))
    return url_none ();
#endif
  return open_box<url> (tmscm_to_blackbox (obj));
}

tmscm 
urlP (tmscm t) {
  bool b= tmscm_is_url (t);
  return bool_to_tmscm (b);
}

url url_concat (url u1, url u2) { return u1 * u2; }
url url_or (url u1, url u2) { return u1 | u2; }
void string_save (string s, url u) { (void) save_string (u, s); }
string string_load (url u) {
  string s; (void) load_string (u, s, false); return s; }
void string_append_to_file (string s, url u) { (void) append_string (u, s); }
url url_ref (url u, int i) { return u[i]; }

/******************************************************************************
* Modification
******************************************************************************/

bool
tmscm_is_modification (tmscm m) {
  return (tmscm_is_blackbox (m) &&
	  (type_box (tmscm_to_blackbox(m)) == type_helper<modification>::id))
    || (tmscm_is_string (m));
}

tmscm 
modification_to_tmscm (modification m) {
  return blackbox_to_tmscm (close_box<modification> (m));
}

modification
tmscm_to_modification (tmscm obj) {
  return open_box<modification> (tmscm_to_blackbox (obj));
}

tmscm 
modificationP (tmscm t) {
  bool b= tmscm_is_modification (t);
  return bool_to_tmscm (b);
}

tree
var_apply (tree& t, modification m) {
  TMSCM_ASSERT (is_applicable (t, m), modification_to_tmscm (m), TMSCM_ARG2,
                "modification-inplace-apply");
  apply (t, copy (m));
  return t;
}

tree
var_clean_apply (tree& t, modification m) {
  TMSCM_ASSERT (is_applicable (t, m), modification_to_tmscm (m), TMSCM_ARG2,
                "modification-apply");
  return clean_apply (t, copy (m));
}

/******************************************************************************
* Patch
******************************************************************************/

bool
tmscm_is_patch (tmscm p) {
  return (tmscm_is_blackbox (p) &&
	  (type_box (tmscm_to_blackbox(p)) == type_helper<patch>::id))
    || (tmscm_is_string (p));
}

tmscm 
patch_to_tmscm (patch p) {
  return blackbox_to_tmscm (close_box<patch> (p));
}

patch
tmscm_to_patch (tmscm obj) {
  return open_box<patch> (tmscm_to_blackbox (obj));
}

tmscm 
patchP (tmscm t) {
  bool b= tmscm_is_patch (t);
  return bool_to_tmscm (b);
}

patch
branch_patch (array<patch> a) {
  return patch (true, a);
}

tree
var_clean_apply (tree t, patch p) {
  TMSCM_ASSERT (is_applicable (p, t), patch_to_tmscm (p), TMSCM_ARG2,
                "patch-apply");
  return clean_apply (copy (p), t);
}

tree
var_apply (tree& t, patch p) {
  TMSCM_ASSERT (is_applicable (p, t), patch_to_tmscm (p), TMSCM_ARG2,
                "patch-inplace-apply");
  apply (copy (p), t);
  return t;
}

/******************************************************************************
* Table types
******************************************************************************/

typedef hashmap<string,string> table_string_string;

bool
tmscm_is_table_string_string (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  for (; tmscm_is_pair (p); p= tmscm_cdr (p)) {
    tmscm f= tmscm_car (p);
    if (!(tmscm_is_pair (f) &&
          tmscm_is_string (tmscm_car (f)) &&
          tmscm_is_string (tmscm_cdr (f)))) return false;
  }
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_TABLE_STRING_STRING(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_table_string_string (p), p, arg, rout)

tmscm 
table_string_string_to_tmscm (hashmap<string,string> t) {
#ifdef USE_CHEZ
  return chez_hashmap_to_tmscm (t, string_to_tmscm, string_to_tmscm);
#else
  tmscm_builder building;
  tmscm p= tmscm_null ();
  iterator<string> it= iterate (t);
  while (it->busy ()) {
    string s= it->next ();
    tmscm n= tmscm_cons (string_to_tmscm (s), string_to_tmscm (t[s]));
    p= tmscm_cons (n, p);
  }
  return p;
#endif
}

hashmap<string,string>
tmscm_to_table_string_string (tmscm p) {
  hashmap<string,string> t;
  while (!tmscm_is_null (p)) {
    tmscm n= tmscm_car (p);
    t (tmscm_to_string (tmscm_car (n)))= tmscm_to_string (tmscm_cdr (n));
    p= tmscm_cdr (p);
  }
  return t;
}

#define tmscm_is_solution tmscm_is_table_string_string
#define TMSCM_ASSERT_SOLUTION(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_solution(p), p, arg, rout)
#define solution_to_tmscm table_string_string_to_tmscm
#define tmscm_to_solution tmscm_to_table_string_string

/******************************************************************************
* Several array types
******************************************************************************/

typedef array<int> array_int;
typedef array<SI> array_SI;
typedef array<string> array_string;
typedef array<tree> array_tree;
typedef array<url> array_url;
typedef array<patch> array_patch;
typedef array<path> array_path;
typedef array<widget> array_widget;
typedef array<double> array_double;
typedef array<array<double> > array_array_double;
typedef array<array<array<double> > > array_array_array_double;

static bool
tmscm_is_array_int (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_int (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_ARRAY_INT(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_int (p), p, arg, rout)

/* static */ tmscm 
array_int_to_tmscm (array<int> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, int_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (int_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<int>
tmscm_to_array_int (tmscm p) {
  array<int> a;
  while (!tmscm_is_null (p)) {
    a << ((int) tmscm_to_int (tmscm_car (p)));
    p= tmscm_cdr (p);
  }
  return a;
}

// FIXME: we also should introduce separate converters for SI
#define tmscm_is_SI tmscm_is_int
#define tmscm_to_SI tmscm_to_int
#define SI_to_tmscm int_to_tmscm

/* NOTE: not yet needed
static bool
tmscm_is_array_SI (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_SI (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_ARRAY_SI(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_SI (p), p, arg, rout)
*/

/* static */ tmscm 
array_SI_to_tmscm (array<SI> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, SI_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (SI_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<SI>
tmscm_to_array_SI (tmscm p) {
  array<SI> a;
  while (!tmscm_is_null (p)) {
    a << ((SI) tmscm_to_SI (tmscm_car (p)));
    p= tmscm_cdr (p);
  }
  return a;
}

/* static */ bool
tmscm_is_array_string (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_string (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}


/* static */ bool
tmscm_is_array_double (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_double (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_ARRAY_DOUBLE(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_double (p), p, arg, rout)

/* static */ tmscm 
array_double_to_tmscm (array<double> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, double_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null();
  for (i=n-1; i>=0; i--) p= tmscm_cons (double_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<double>
tmscm_to_array_double (tmscm p) {
  array<double> a;
  while (!tmscm_is_null (p)) {
    a << ((double) tmscm_to_double (tmscm_car (p)));
    p= tmscm_cdr (p);
  }
  return a;
}

static bool
tmscm_is_array_array_double (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_array_double (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_ARRAY_ARRAY_DOUBLE(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_array_double (p), p, arg, rout)

/* static */ tmscm 
array_array_double_to_tmscm (array<array_double> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, array_double_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (array_double_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<array_double>
tmscm_to_array_array_double (tmscm p) {
  array<array_double> a;
  while (!tmscm_is_null (p)) {
    a << ((array_double) tmscm_to_array_double (tmscm_car (p)));
    p= tmscm_cdr (p);
  }
  return a;
}

static bool
tmscm_is_array_array_array_double (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_array_array_double (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_ARRAY_ARRAY_ARRAY_DOUBLE(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_array_array_double (p), p, arg, rout)

/* static */ tmscm 
array_array_array_double_to_tmscm (array<array_array_double> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, array_array_double_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (array_array_double_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<array_array_double>
tmscm_to_array_array_array_double (tmscm p) {
  array<array_array_double> a;
  while (!tmscm_is_null (p)) {
    a << ((array_array_double) tmscm_to_array_array_double (tmscm_car (p)));
    p= tmscm_cdr (p);
  }
  return a;
}

void register_glyph (string s, array_array_array_double gl);
string recognize_glyph (array_array_array_double gl);



#define TMSCM_ASSERT_ARRAY_STRING(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_string (p), p, arg, rout)

/* static */ tmscm 
array_string_to_tmscm (array<string> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, string_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (string_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<string>
tmscm_to_array_string (tmscm p) {
  array<string> a;
  while (!tmscm_is_null (p)) {
    a << tmscm_to_string (tmscm_car (p));
    p= tmscm_cdr (p);
  }
  return a;
}

static bool
tmscm_is_array_tree (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_tree (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_ARRAY_TREE(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_tree (p), p, arg, rout)

/* static */ tmscm 
array_tree_to_tmscm (array<tree> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, tree_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (tree_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<tree>
tmscm_to_array_tree (tmscm p) {
  array<tree> a;
  while (!tmscm_is_null (p)) {
    a << tmscm_to_tree (tmscm_car (p));
    p= tmscm_cdr (p);
  }
  return a;
}

static bool
tmscm_is_array_widget (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_widget (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_ARRAY_WIDGET(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_widget (p), p, arg, rout)

/* static */ tmscm 
array_widget_to_tmscm (array<widget> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, widget_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (widget_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<widget>
tmscm_to_array_widget (tmscm p) {
  array<widget> a;
  while (!tmscm_is_null (p)) {
    a << tmscm_to_widget (tmscm_car (p));
    p= tmscm_cdr (p);
  }
  return a;
}

static bool
tmscm_is_array_url (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_url (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}


#define TMSCM_ASSERT_ARRAY_URL(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_url (p), p, arg, rout)

/* static */ tmscm 
array_url_to_tmscm (array<url> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, url_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (url_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<url>
tmscm_to_array_url (tmscm p) {
  array<url> a;
  while (!tmscm_is_null (p)) {
    a << tmscm_to_url (tmscm_car (p));
    p= tmscm_cdr (p);
  }
  return a;
}

static bool
tmscm_is_array_patch (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_patch (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}


#define TMSCM_ASSERT_ARRAY_PATCH(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_patch (p), p, arg, rout)

/* static */ tmscm 
array_patch_to_tmscm (array<patch> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, patch_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (patch_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<patch>
tmscm_to_array_patch (tmscm p) {
  array<patch> a;
  while (!tmscm_is_null (p)) {
    a << tmscm_to_patch (tmscm_car (p));
    p= tmscm_cdr (p);
  }
  return a;
}

static bool
tmscm_is_array_path (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_path (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_ARRAY_PATH(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_array_path (p), p, arg, rout)

/* static */ tmscm 
array_path_to_tmscm (array<path> a) {
#ifdef USE_CHEZ
  return chez_array_to_tmscm (a, path_to_tmscm);
#else
  tmscm_builder building;
  int i, n= N(a);
  tmscm p= tmscm_null ();
  for (i=n-1; i>=0; i--) p= tmscm_cons (path_to_tmscm (a[i]), p);
  return p;
#endif
}

/* static */ array<path>
tmscm_to_array_path (tmscm p) {
  array<path> a;
  while (!tmscm_is_null (p)) {
    a << tmscm_to_path (tmscm_car (p));
    p= tmscm_cdr (p);
  }
  return a;
}

/******************************************************************************
* List types
******************************************************************************/

typedef list<string> list_string;

bool
tmscm_is_list_string (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_string (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_LIST_STRING(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_list_string (p), p, arg, rout)

tmscm 
list_string_to_tmscm (list_string l) {
#ifdef USE_CHEZ
  return chez_list_to_tmscm (l, string_to_tmscm);
#else
  tmscm_builder building;
  if (is_nil (l)) return tmscm_null ();
  return tmscm_cons (string_to_tmscm (l->item),
           list_string_to_tmscm (l->next));
#endif
}

list_string
tmscm_to_list_string (tmscm p) {
  // (a loop: a recursion along the list overflowed the stack for long ones)
  array<string> a;
  for (; !tmscm_is_null (p); p= tmscm_cdr (p))
    a << tmscm_to_string (tmscm_car (p));
  list_string r;
  for (int i= N(a) - 1; i >= 0; i--) r= list_string (a[i], r);
  return r;
}

typedef list<tree> list_tree;

bool
tmscm_is_list_tree (tmscm p) {
  // (a loop: the tail call is not always a jump, guile_cpp in WebAssembly)
  while (tmscm_is_pair (p) && tmscm_is_tree (tmscm_car (p))) p= tmscm_cdr (p);
  return tmscm_is_null (p);
}

#define TMSCM_ASSERT_LIST_TREE(p,arg,rout) \
TMSCM_ASSERT (tmscm_is_list_tree (p), p, arg, rout)

tmscm 
list_tree_to_tmscm (list_tree l) {
#ifdef USE_CHEZ
  return chez_list_to_tmscm (l, tree_to_tmscm);
#else
  tmscm_builder building;
  if (is_nil (l)) return tmscm_null ();
  return tmscm_cons (tree_to_tmscm (l->item),
           list_tree_to_tmscm (l->next));
#endif
}

list_tree
tmscm_to_list_tree (tmscm p) {
  // (a loop: a recursion along the list overflowed the stack for long ones)
  array<tree> a;
  for (; !tmscm_is_null (p); p= tmscm_cdr (p))
    a << tmscm_to_tree (tmscm_car (p));
  list_tree r;
  for (int i= N(a) - 1; i >= 0; i--) r= list_tree (a[i], r);
  return r;
}

/******************************************************************************
* Gluing
******************************************************************************/

#include "server.hpp"
#include "tm_window.hpp"
#include "boot.hpp"
#include "connect.hpp"
#ifdef USE_LSP
#include "lsp_link.hpp"
#endif
#include "local_link.hpp"
#include "mcp_stdio.hpp"
#include "code_lines.hpp"
#include "code_regions.hpp"
#include "convert.hpp"
#include "file.hpp"
#include "image_files.hpp"
#include "web_files.hpp"
#include "zip_files.hpp"
#include "data_cache.hpp"
#include "sys_utils.hpp"
#include "client_server.hpp"
#include "analyze.hpp"
#include "wencoding.hpp"
#include "base64.hpp"
#include "tree_traverse.hpp"
#include "tree_analyze.hpp"
#include "tree_correct.hpp"
#include "tree_cache.hpp"
#include "tree_modify.hpp"
#include "tree_math_stats.hpp"
#include "tm_frame.hpp"
#include "Concat/concater.hpp"
#include "converter.hpp"
#include "tm_timer.hpp"
// Tau: there are no fonts of a TeX distribution. The old font menus still
// ask (url-exists-in-tex?), until they are reworked
static bool exists_in_tex (url u) { (void) u; return false; }
#include "Freetype/tt_file.hpp"
#include "Tex/latex_preview.hpp"
#include "Bibtex/bibtex.hpp"
#include "Bibtex/bibtex_functions.hpp"
#include "link.hpp"
#include "dictionary.hpp"
#include "patch.hpp"
#include "packrat.hpp"
#include "new_style.hpp"
// the menus of the styles and of the packages, from their source (which
// the styles give, new_style.cpp)
static object
style_menu (int kind) {
  return eval ("(menu-dynamic " * style_menu_source (kind) * ")"); }
static object get_style_menu () { return style_menu (0); }
static object get_add_package_menu () { return style_menu (1); }
static object get_remove_package_menu () { return style_menu (2); }
static object get_toggle_package_menu () { return style_menu (3); }
#include "persistent.hpp"

#include "MuPDF/pdf_extract_attachment.hpp"
#include "MuPDF/pdf_make_attachment.hpp"
#include "Html_math/html_math.hpp"

// (boxes.cpp: a picture of a symbol)
void make_symbol_image (url dest, string sym);

#include "packrat.hpp"
// the functions which give a value of the services, as objects
static object
packrat_context_object (string lan, string s, tree in, path in_pos) {
  return service_to_object (packrat_context (lan, s, in, in_pos));
}

#include "../Glue/glue_basic.cpp"
#include "../Glue/glue_editor.cpp"
#include "../Glue/glue_server.cpp"
// (the features of program code which a build may leave out, see
// src/docs/code-features.md and misc/m4/tm_code.m4)
#ifdef USE_TREE_SITTER
#include "../Glue/glue_treesit.cpp"
#endif
#ifdef USE_LSP
#include "../Glue/glue_lsp.cpp"
#endif

void
initialize_glue () {
  tmscm_install_procedure ("tree?", treeP, 1, 0, 0);
  tmscm_install_procedure ("tm?", contentP, 1, 0, 0);
  tmscm_install_procedure ("observer?", observerP, 1, 0, 0);
  tmscm_install_procedure ("url?", urlP, 1, 0, 0);
  tmscm_install_procedure ("modification?", modificationP, 1, 0, 0);
  tmscm_install_procedure ("patch?", patchP, 1, 0, 0);
  tmscm_install_procedure ("blackbox?", blackboxP, 1, 0, 0);
  
  initialize_glue_basic ();
  initialize_glue_editor ();
  initialize_glue_server ();
#ifdef USE_TREE_SITTER
  initialize_glue_treesit ();
#endif
#ifdef USE_LSP
  initialize_glue_lsp ();
#endif
}
