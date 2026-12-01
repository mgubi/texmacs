
/******************************************************************************
* MODULE     : archiver.cpp
* DESCRIPTION: manage undo/redo history
* COPYRIGHT  : (C) 2009  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "archiver.hpp"
#include "hashset.hpp"
#include "iterator.hpp"

extern tree the_et;
array<patch> singleton (patch p);
static patch make_compound (array<patch> a);
static patch make_branches (array<patch> a);
static hashset<double> genuine_authors;
static hashset<pointer> archs;
static hashset<pointer> pending_archs;

/******************************************************************************
* Constructors, destructors, printing and announcements
******************************************************************************/

archiver_rep::archiver_rep (double author, path rp2):
  archive (make_branches (0)),
  current (make_compound (0)),
  depth (0),
  last_save (0),
  last_autosave (0),
  the_author (author),
  the_owner (0),
  rp (rp2),
  undo_obs (undo_observer (this)),
  versioning (false),
  version (0)
{
  archs->insert ((pointer) this);
  attach_observer (subtree (the_et, rp), undo_obs);
  genuine_authors->insert (the_author);
}

archiver_rep::~archiver_rep () {
  genuine_authors->remove (the_author);
  detach_observer (subtree (the_et, rp), undo_obs);
  archs->remove ((pointer) this);
  pending_archs->remove ((pointer) this);
}

archiver::archiver (double author, path rp):
  rep (tm_new<archiver_rep> (author, rp)) {}

void
archiver_rep::clear () {
  // NOTE: a document in its saved state remains so without its history
  confirm ();
  bool saved= conform_save ();
  bool autosaved= conform_autosave ();
  archive= make_branches (0);
  version++;
  current= make_compound (0);
  the_owner= 0;
  depth= 0;
  last_save= (saved? 0: -1);
  last_autosave= (autosaved? 0: -1);
}

void
archiver_rep::show_all () {
  cout << HRULE << archive << LF << HRULE << LF;
}

////extern tree the_et;

void
archive_announce (archiver_rep* arch, modification mod) {
  //cout << "Archive " << mod << "\n";
  ////stretched_print (the_et, true);
  if (DEBUG_HISTORY) debug_history << "Archive " << mod << "\n";
  ASSERT (arch->rp <= mod->p, "invalid modification");
  if (!arch->versioning) {
    arch->add (mod);
    pending_archs->insert ((pointer) arch);
  }
}

void
global_clear_history () {
  iterator<pointer> it = iterate (archs);
  while (it->busy()) {
    archiver_rep* arch= (archiver_rep*) it->next();
    arch->clear ();
  }
}

void
global_confirm () {
  iterator<pointer> it = iterate (pending_archs);
  while (it->busy()) {
    archiver_rep* arch= (archiver_rep*) it->next();
    arch->confirm ();
    arch->simplify ();
  }
  pending_archs= hashset<pointer> ();
}

void
global_cancel () {
  iterator<pointer> it = iterate (pending_archs);
  while (it->busy()) {
    archiver_rep* arch= (archiver_rep*) it->next();
    arch->cancel ();
    arch->simplify ();
  }
  pending_archs= hashset<pointer> ();
}

void
global_forget_document (path rp) {
  // The document at rp has been deleted (its buffer was closed): the
  // archivers of its views must neither keep that deletion as a pending
  // change, which a later global_cancel would undo by writing the closed
  // document into a slot of the_et that a new buffer may use by then,
  // nor keep a history for a document which no longer exists.
  iterator<pointer> it = iterate (archs);
  while (it->busy()) {
    archiver_rep* arch= (archiver_rep*) it->next();
    if (rp <= arch->rp) {
      arch->clear ();
      pending_archs->remove ((pointer) arch);
    }
  }
}

/******************************************************************************
* Useful subroutines
******************************************************************************/

static patch
make_compound (array<patch> a) {
  if (N(a) == 1) return a[0];
  else return patch (false, a);
}

static patch
make_branches (array<patch> a) {
  if (N(a) == 1) return a[0];
  else return patch (true, a);
}

static patch
append_branches (patch p1, patch p2) {
  return make_branches (append (branches (p1), branches (p2)));
}

static patch
make_history (patch undo, patch redo) {
  array<patch> a;
  a << undo << branches (redo);
  return make_branches (a);
}

static int
nr_undo (patch p) {
  if (nr_branches (p) == 0 || nr_children (branch (p, 0)) != 2) return 0;
  return 1;
}

static int
nr_redo (patch p) {
  return max (0, nr_branches (p) - 1);
}

static patch
get_undo (patch p) {
  ASSERT (nr_branches (p) > 0, "undo part unavailable");
  return branch (p, 0);
}

static patch
get_redo (patch p) {
  if (nr_branches (p) == 0) return make_branches (array<patch> ());
  return make_branches (branches (p, 1, nr_branches (p)));
}

static patch
car (patch p) {
  ASSERT (nr_children (branch (p, 0)) == 2, "car unavailable")
  return child (p, 0);
}

static patch
cdr (patch p) {
  ASSERT (nr_children (branch (p, 0)) == 2, "cdr unavailable")
  return child (p, 1);
}

/******************************************************************************
* Internal subroutines
******************************************************************************/

static patch
copy_for_apply (patch p) {
  // the copy of the trees which a patch puts into the document (its
  // modifications; its inverses, which ::apply does not use, are shared),
  // with the numbers of the automatic labels of their tags: a tag which an
  // undo or a redo brings back gives its labels the names they had (see
  // copy_for_undo in commute.cpp)
  switch (get_type (p)) {
  case PATCH_MODIFICATION:
    return patch (copy_for_undo (get_modification (p)), get_inverse (p));
  case PATCH_COMPOUND:
  case PATCH_BRANCH:
    {
      int i, n= N(p);
      array<patch> r (n);
      for (i=0; i<n; i++) r[i]= copy_for_apply (p[i]);
      return patch (get_type (p) == PATCH_BRANCH, r);
    }
  case PATCH_BIRTH:
    return p;
  case PATCH_AUTHOR:
    return patch (get_author (p), copy_for_apply (p[0]));
  default:
    FAILED ("unsupported patch type");
  }
  return p;
}

static patch
apply_for_undo (patch p) {
  // apply the patch p of an undo to the document, as copy_for_apply, and
  // return its inverse, the patch of the redo. As invert (patch.cpp), but
  // each modification of the inverse is made from the document just before
  // the modification of p which it inverts is applied (invert in
  // commute.cpp), instead of being the one which add stored: it holds copies
  // of the trees which the undo removes, with the numbers of the automatic
  // labels of their tags, so that a tag which a redo puts back gives its
  // labels the names they had (the copies which add stores have none)
  switch (get_type (p)) {
  case PATCH_MODIFICATION:
    {
      modification m= get_modification (p);
      modification i= invert (m, the_et);
      ::apply (the_et, copy_for_undo (m));
      return patch (i, m);
    }
  case PATCH_BRANCH:
    ASSERT (N(p) <= 1, "ambiguous application");
  case PATCH_COMPOUND:
    {
      int i, n= N(p);
      array<patch> r (n);
      for (i=0; i<n; i++) r[n-1-i]= apply_for_undo (p[i]);
      return patch (get_type (p) == PATCH_BRANCH, r);
    }
  case PATCH_BIRTH:
    return patch (get_author (p), !get_birth (p));
  case PATCH_AUTHOR:
    return patch (get_author (p), apply_for_undo (p[0]));
  default:
    FAILED ("unsupported patch type");
  }
  return p;
}

void
archiver_rep::apply (patch p) {
  // apply a patch, while disabling versioning during the modifications
  // cout << "Apply " << p << "\n";
  ASSERT (is_applicable (p, the_et), "invalid history");
  bool old= versioning;
  bool global_old= busy_versioning;
  versioning= true;
  busy_versioning= true;
  // the trees of the patch become part of the document: apply a copy, or
  // later changes of the document in place would change the archive; the
  // copy keeps the numbers of the automatic labels
  ::apply (copy_for_apply (p), the_et);
  versioning= old;
  busy_versioning= global_old;
}

patch
archiver_rep::apply_undo (patch p) {
  // apply the patch of an undo, as apply, and return the patch of its redo
  // (see apply_for_undo)
  ASSERT (is_applicable (p, the_et), "invalid history");
  bool old= versioning;
  bool global_old= busy_versioning;
  versioning= true;
  busy_versioning= true;
  patch q= apply_for_undo (p);
  versioning= old;
  busy_versioning= global_old;
  return q;
}

void
archiver_rep::split (patch p1, patch p2, patch& re1, patch& re2) {
  //cout << "p1= " << p1 << "\n";
  //cout << "p2= " << p2 << "\n";
  array<patch> a= branches (p2);
  array<patch> a1;
  array<patch> a2;
  for (int i=0; i<N(a); i++) {
    patch q1= p1;
    patch q2= car (a[i]);
    if (get_author (q2) != the_author || !swap (q1, q2)) a1 << a[i];
    else a2 << patch (q1, make_future (q2, cdr (a[i])));
  }
  re1= make_branches (a1);
  re2= make_branches (a2);
  //cout << "re1= " << re1 << "\n";
  //cout << "re2= " << re2 << "\n";
}

patch
archiver_rep::make_future (patch p1, patch p2) {
  if (nr_branches (p2) == 0 || get_author (p1) == the_author)
    return patch (p1, p2);
  patch re1, re2;
  split (p1, p2, re1, re2);
  if (nr_branches (re1) != 0) re1= patch (p1, re1);
  return append_branches (re1, re2);
}

patch
archiver_rep::expose (patch archive) {
  if (nr_undo (archive) != 0 &&
      get_author (car (get_undo (archive))) != the_author &&
      nr_undo (cdr (get_undo (archive))) != 0)
    {
      patch nx1= expose (cdr (get_undo (archive)));
      if (get_author (car (get_undo (nx1))) != the_author) return archive;
      patch un1= car (get_undo (archive));
      patch un2= car (get_undo (nx1));
      patch re1= get_redo (archive);
      patch re2= get_redo (nx1);
      patch nx2= cdr (get_undo (nx1));
      patch fut= make_branches (0);
      if (nr_branches (re2) != 0) fut= make_future (un1, re2);
      if (!swap (un1, un2)) return archive;
      patch nx= make_history (patch (un2, nx2), make_branches (0));
      patch un= patch (un1, nx);
      patch re= append_branches (re1, fut);
      last_save= last_autosave= -1;
      return make_history (un, re);
    }
  else return archive;
}

void
archiver_rep::expose () {
  archive= expose (archive);
  version++;
}

void
archiver_rep::normalize () {
  if (nr_undo (archive) != 0 && nr_redo (cdr (get_undo (archive))) != 0) {
    patch un1= get_undo (archive);
    patch re1= get_redo (archive);
    patch p1 = car (un1);
    patch nx1= cdr (un1);
    patch un2= get_undo (nx1);
    patch re2= get_redo (nx1);
    patch Re1, Re2;
    if (get_author (p1) == the_author) return;
    split (p1, re2, Re1, Re2);
    patch ar2= make_history (un2, Re1);
    archive= make_history (patch (p1, ar2), append_branches (re1, Re2));
    version++;
    last_save= last_autosave= -1;
  }
}

/******************************************************************************
* Routines concerning the current modifications
******************************************************************************/

void
archiver_rep::add (modification m) {
  m= copy (m);
  if (the_owner != 0 && the_owner != get_author ()) {
    //cout << "Change " << the_owner << " -> " << get_author () << "\n";
    confirm ();
  }
  // also after a confirmation, which leaves no owner
  the_owner= get_author ();
  modification i= invert (m, the_et);
  patch q (i, m);
  //cout << "Add [" << the_owner << "] " << q << "\n";
  current= patch (q, current);
}

void
archiver_rep::start_slave (double a) {
  if (the_owner != 0 && the_owner != get_author ()) {
    //cout << "Change " << the_owner << " -> " << get_author () << "\n";
    confirm ();
  }
  // also after a confirmation, which leaves no owner
  the_owner= get_author ();
  patch q (a, false);
  //cout << "Add [" << the_owner << "] " << q << "\n";
  current= patch (q, current);
}

bool
archiver_rep::active () {
  return nr_children (current) != 0;
}

bool
archiver_rep::has_history () {
  return nr_undo (archive) == 1;
}

void
archiver_rep::cancel () {
  if (active ()) {
    //cout << "Cancel " << current << "\n";
    apply (current);
    current= make_compound (0);
    the_owner= 0;
  }
}

bool
archiver_rep::modifies () {
  // (not only cursor positions)
  return active () && nr_children (remove_set_cursor (current)) != 0;
}

void
archiver_rep::confirm () {
  if (active ()) {
    current= patch (the_owner, compactify (current));
    if (nr_children (remove_set_cursor (current)) == 0) {
      // only cursor positions: nothing to archive, and no owner either, or
      // the first change of the next step would be confirmed on its own,
      // as a change of this owner
      current= make_compound (0);
      the_owner= 0;
    }
    if (active ()) {
      //cout << "Confirm " << current << "\n";
      archive= patch (current, archive);
      version++;
      current= make_compound (0);
      the_owner= 0;
      depth++;
      if (depth <= last_save) last_save= -1;
      if (depth <= last_autosave) last_autosave= -1;
      normalize ();
      //show_all ();
    }
  }
}

bool
archiver_rep::retract () {
  if (!has_history ()) return false;
  if (the_owner != 0 && the_owner != the_author) return false;
  expose ();
  patch un= car (get_undo (archive));
  if (get_author (un) != the_author) return false;
  patch re= get_redo (archive);
  patch nx= cdr (get_undo (archive));
  //cout << "Retract " << un << "\n";
  if (active ()) current= compactify (patch (current, un));
  else current= un;
  the_owner= the_author;
  if (nr_branches (re) != 0) {
    patch q= invert (current, the_et);
    re= patch (q, re);
  }
  if (nr_branches (nx) != 0) nx= get_undo (nx);
  archive= make_history (nx, append_branches (re, get_redo (nx)));
  version++;
  depth--;
  //show_all ();
  return true;
}

bool
archiver_rep::forget () {
  cancel ();
  bool r= retract ();
  if (r) cancel ();
  return r;
}

void
archiver_rep::forget_cursor () {
  current= remove_set_cursor (current);
}

/******************************************************************************
* Simplification of the history
******************************************************************************/

void
archiver_rep::simplify () {
  if (has_history () &&
      nr_undo (cdr (get_undo (archive))) == 1 &&
      nr_redo (cdr (get_undo (archive))) == 0 &&
      depth != last_save + 1)
    {
      patch p1= car (get_undo (archive));
      patch p2= car (get_undo (cdr (get_undo (archive))));
      ////show_all ();
      ////stretched_print (the_et, true);
      //cout << "p1= " << p1 << "\n";
      //cout << "p2= " << p2 << "\n";
      bool r= join (p1, p2, the_et);
      //cout << "pr= " << p1 << "\n";
      if (r) {
        //cout << "\n\nSimplify\n";
        //show_all ();
        patch un= patch (p1, cdr (get_undo (cdr (get_undo (archive)))));
        patch re= get_redo (archive);
        archive= make_history (un, re);
        version++;
        //show_all ();
        //cout << "\n";
        if (depth == last_autosave + 1) last_autosave= -1;
        // the state which was saved is the one at the top: it stays there
        // (a document saved after a pending shortcut, whose marker is taken
        // away later, was held to be modified when its last two entries
        // were joined)
        if (depth == last_save) last_save--;
        if (depth == last_autosave) last_autosave--;
        depth--;
        simplify ();
      }
    }
}

/******************************************************************************
* Undo and redo
******************************************************************************/

int
archiver_rep::history_version () {
  return version;
}

int
archiver_rep::undo_possibilities () {
  return nr_undo (archive);
}

int
archiver_rep::redo_possibilities () {
  return nr_redo (archive);
}

path
archiver_rep::undo_one (int i) {
  if (active ()) return path ();
  if (undo_possibilities () != 0) {
    ASSERT (i == 0, "index out of range");
    patch p= car (get_undo (archive));
    ASSERT (is_applicable (p, the_et), "history corrupted");
    patch q= apply_undo (p);
    patch re1= patch (q, get_redo (archive));
    patch nx = cdr (get_undo (archive));
    patch re2= get_redo (nx);
    patch re = append_branches (re1, re2);
    patch un = (nr_branches (nx) == 0? nx: get_undo (nx));
    archive= make_history (un, re);
    version++;
    depth--;
    //show_all ();
    return cursor_hint (q, the_et);
  }
  return path ();
}

path
archiver_rep::redo_one (int i) {
  if (active ()) return path ();
  int n= redo_possibilities ();
  if (n != 0) {
    ASSERT (i >= 0 && i < n, "index out of range");
    patch un= get_undo (archive);
    patch re= get_redo (archive);
    patch p= car (branch (re, i));
    //cout << "p= " << p << "\n";
    ASSERT (is_applicable (p, the_et), "future corrupted");
    patch q= invert (p, the_et);
    //cout << "q= " << q << "\n";
    apply (p);
    patch other= make_branches (append (branches (re, 0, i),
                                        branches (re, i+1, n)));
    //cout << "other= " << other << "\n";
    patch nx= make_history (un, other);
    archive= make_history (patch (q, nx), cdr (branch (re, i)));
    version++;
    if (depth <= last_save && i != 0) last_save= -1;
    if (depth <= last_autosave && i != 0) last_autosave= -1;
    depth++;
    normalize ();
    //show_all ();
    return cursor_hint (q, the_et);
  }
  return path ();
}

path
archiver_rep::undo (int i) {
  if (active ()) return path ();
  path r;
  while (undo_possibilities () != 0) {
    ASSERT (i == 0, "index out of range");
    expose ();
    if (get_author (car (get_undo (archive))) == the_author)
      return undo_one (i);
    else {
      r= undo_one (i);
      i= 0;
    }
  }
  return r;
}

path
archiver_rep::redo (int i) {
  if (active ()) return path ();
  path r;
  bool first= true;
  while (redo_possibilities () != 0) {
    ASSERT (i >= 0 && i < redo_possibilities (), "index out of range");
    patch re= branch (get_redo (archive), i);
    bool done= (get_author (car (re)) == the_author);
    r= redo_one (i);
    if (done && !first) break;
    if (nr_redo (archive) != 1) break;
    i= 0;
    first= false;
    re= branch (get_redo (archive), i);
    if (get_author (car (re)) == the_author) break;
    if (done && genuine_authors->contains (get_author (car (re)))) break;
  }
  return r;
}

/******************************************************************************
* Marking blocks for grouped modifications or canceling
******************************************************************************/

static bool
is_marker (patch p, double m, bool birth) {
  if (get_type (p) == PATCH_AUTHOR)
    return is_marker (p[0], m, birth);
  else if (get_type (p) == PATCH_BIRTH)
    return get_author (p) == m && get_birth (p) == birth;
  else return false;
}

static patch
compress (patch archive1) {
  if (nr_undo (archive1) == 0) return archive1;
  patch un1= get_undo (archive1);
  patch re1= get_redo (archive1);
  if (!is_author (car (un1))) return archive1;
  if (is_birth (car (un1) [0])) return archive1;
  if (!is_branch (re1) || N(re1) != 0) return archive1;
  patch archive2= compress (cdr (un1));
  if (nr_undo (archive2) == 0) return archive1;
  patch un2= get_undo (archive2);
  patch re2= get_redo (archive2);
  if (!is_author (car (un2))) return archive1;
  if (is_birth (car (un2) [0])) return archive1;
  if (!is_branch (re2) || N(re2) != 0) return archive1;
  if (get_author (car (un1)) != get_author (car (un2))) return archive1;
  //cout << "cun1= " << car (un1) << LF;
  //cout << "cun2= " << car (un2) << LF;
  patch cun= compactify (patch (car (un1), car (un2)));
  //cout << "cun = " << cun << LF;
  //return archive1;
  return make_history (patch (cun, cdr (un2)), re2);
}

static bool
has_marker (patch archive, double m) {
  if (nr_undo (archive) == 0) return false;
  //if (is_marker (car (get_undo (archive)), m, false))
  //  return nr_redo (archive) == 0;
  if (is_marker (car (get_undo (archive)), m, false)) return true;
  return has_marker (cdr (get_undo (archive)), m);
}

static patch
remove_marker_bis (patch archive, double m, bool& ok) {
  ASSERT (nr_undo (archive) != 0, "marker not found");
  if (is_marker (car (get_undo (archive)), m, false)) {
#ifdef ADVANCED_DEVELOPER_MODE
    ASSERT (nr_redo (archive) == 0, "cannot remove marker");
#else
    if (nr_redo (archive) != 0) {
      // NOTE: temporary fix: turn fatal error into warning
      cout << "TeXmacs] warning, cannot remove marker\n";
      ok= false;
      return archive;
    }
#endif
    return cdr (get_undo (archive));
  }
  else {
    patch un= get_undo (archive);
    patch re= get_redo (archive);
    patch rem= remove_marker_bis (cdr (un), m, ok);
    return make_history (patch (car (un), rem), re);
  }
}

static patch
remove_marker (patch archive, double m) {
  if (!has_marker (archive, m)) {
    // NOTE: temporary fix of bug #60743: turn fatal error into warning
    cout << "TeXmacs] warning, marker not found\n";
    return archive;
  }
  // NOTE: the history remains as it is when the marker cannot be removed
  bool ok= true;
  patch removed= remove_marker_bis (compress (archive), m, ok);
  return ok? removed: archive;
}

static int
nr_steps (patch archive) {
  // the number of successive changes which can be undone
  int n= 0;
  while (nr_undo (archive) != 0) {
    n++;
    archive= cdr (get_undo (archive));
  }
  return n;
}

// the number of entries of the history above the marker m (-1: none)
static int
marker_height (patch archive, double m) {
  int i= 0;
  while (nr_undo (archive) != 0) {
    if (is_marker (car (get_undo (archive)), m, false)) return i;
    archive= cdr (get_undo (archive));
    i++;
  }
  return -1;
}

void
archiver_rep::forget_marker (double m) {
  // The marker m is taken out of the history. Besides the marker, the
  // changes which were made since the marker and which are compressed into
  // a single one no longer count in the depth. The states which were saved
  // above the marker move down with them: a document saved from a menu
  // while a shortcut was pending, and changed since, was otherwise held to
  // be the saved one when the marker went
  int h= marker_height (archive, m);
  int n= nr_steps (archive);
  archive= remove_marker (archive, m);
  version++;
  int k= n - nr_steps (archive); // the entries which are gone
  if (h >= 0 && k > 0) {
    int pos= depth - h; // the depth with the marker at the top
    if (last_save >= pos) last_save= moved_state (last_save, pos, k);
    if (last_autosave >= pos)
      last_autosave= moved_state (last_autosave, pos, k);
  }
  depth -= k;
}

int
archiver_rep::moved_state (int d, int pos, int k) {
  // where the state at the depth d >= pos is once k entries above the
  // depth pos - 1 are gone with the marker at pos: the states between
  // the marker and the top are no more when the changes were compressed
  if (k == 1) return d - 1;     // the marker only
  if (d == pos) return pos - 1; // (the marker changes nothing)
  if (d == depth) return depth - k;
  return -1;
}

void
archiver_rep::mark_start (double m) {
  //cout << "Mark start " << m << "\n";
  confirm ();
  start_slave (m);
  confirm ();
  //show_all ();
}

void
archiver_rep::mark_end (double m) {
  //cout << "Mark end " << m << "\n";
  if (active ()) {
    //if (does_modify (current))
    //  cout << "CONFIRM: " << current << "\n";
    confirm ();
  }
  forget_marker (m);
  simplify ();
  //show_all ();
}

bool
archiver_rep::mark_cancel (double m) {
  //cout << "Mark cancel " << m << "\n";
  if (!has_marker (archive, m)) return false;
  cancel ();
  while (nr_undo (archive) != 0) {
    expose ();
    if (is_marker (car (get_undo (archive)), m, false)) {
      forget_marker (m);
      simplify ();
      return true;
    }
    if (get_author (car (get_undo (archive))) != the_author) {
      forget_marker (m);
      return false;
    }
    retract ();
    cancel ();
  }
  return false;
}

/******************************************************************************
* Check changes since last save/autosave
******************************************************************************/

int
archiver_rep::corrected_depth () {
  // NOTE : fix depth due to presence of marker
  // FIXME: implement a more robust check for conformity with saved state
  if (nr_undo (archive) == 0) return depth;
  patch p= car (get_undo (archive));
  if (get_type (p) == PATCH_AUTHOR) p= p[0];
  if (get_type (p) == PATCH_BIRTH && get_birth (p) == false) return depth - 1;
  return depth;
}

void
archiver_rep::require_save () {
  last_save= -1;
}

void
archiver_rep::notify_save () {
  last_save= corrected_depth ();
}

bool
archiver_rep::conform_save () {
  return last_save == corrected_depth ();
}

void
archiver_rep::require_autosave () {
  last_autosave= -1;
}

void
archiver_rep::notify_autosave () {
  last_autosave= depth;
}

bool
archiver_rep::conform_autosave () {
  return last_autosave == depth;
}
