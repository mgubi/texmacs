
/******************************************************************************
* MODULE     : new_view.cpp
* DESCRIPTION: View management
* COPYRIGHT  : (C) 1999-2012  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "tm_data.hpp"
#include "convert.hpp"
#include "file.hpp"
#include "web_files.hpp"
#include "tm_link.hpp"
#include "message.hpp"
#include "canvas_widget.hpp"
#include "dictionary.hpp"
#include "new_document.hpp"
#include "drd_std.hpp"

#ifdef OS_MINGW
#define WINPATHS
#endif

/******************************************************************************
* The editors of the views of a buffer (editor_buffer.hpp)
******************************************************************************/

array<editor_rep*>
tm_buffer_rep::editors () {
  array<editor_rep*> r;
  for (int i=0; i<N(vws); i++)
    if (!is_nil (vws[i]->ed)) r << vws[i]->ed.operator-> ();
  return r;
}

/******************************************************************************
* Associating URLs to views
******************************************************************************/

static hashmap<tree,int> view_number_table (0);
static hashmap<tree,pointer> view_table (NULL);

static int
new_view_number (tm_buffer buf) {
  // a view keeps its number when its buffer is renamed, so that the numbers
  // of the new name may already be taken by the views of the buffer
  tree name= buf->buf->name->t;
  int nr= view_number_table [name] + 1;
  for (int i=0; i<N(buf->vws); i++)
    nr= max (nr, buf->vws[i]->nr + 1);
  view_number_table (name)= nr;
  return nr;
}

widget
editor_widget (editor ed) {
  if (is_nil (ed)) return widget ();
  return canvas_widget_of (ed.operator-> ());
}

tm_view_rep::tm_view_rep (tm_buffer buf2, editor ed2):
  buf (buf2), ed (ed2), cv (canvas_widget (ed2.operator-> ())),
  place (0), nr (new_view_number (buf2)) {}

static string
encode_url (url u) {
  if (!is_rooted (u)) return "here/" * as_string (u, URL_UNIX);
  if (get_root (u) == "default") return "default" * as_string (u, URL_UNIX);
  return get_root (u) * "/" * as_string (unroot (u), URL_UNIX);
}

static url
decode_url (string s) {
  int i= search_forwards ("/", 0, s);
  if (i < 0) return url_none ();
#ifdef WINPATHS
  // a relative name (encoded as "here/...") stays relative: rooting it
  // gave another name than the one of the buffer, whose views could then
  // no longer be found after a rename to a relative name (#432)
  if (s (0, i) == "here") return url (s (i+1, N(s)));
  int j= 0;
  if (s (0, i) == "default") j= i;
  if (j != 0) {
    if (s[j+1] == ':') return url (s (j, N(s)));
    else return url_root ("default") * url (s (j, N(s)));
  }
#else
  if (s (0, i) == "here") return url (s (i+1, N(s)));
  if (s (0, i) == "default") return url (s (i, N(s)));
#endif
  // a URL of the web is made again as its buffer was named: from
  // "http://host:8080/a.tm" url_general takes the host as it is, while
  // from "host:8080/a.tm" it took the ":" of the port for the separator of
  // a list of paths, and the view of the buffer was not found
  string root= s (0, i);
  if (root == "http" || root == "https" || root == "ftp")
    return url_general (root * "://" * s (i+1, N(s)), URL_CLEAN_UNIX);
  return url_root (root) * url_general (s (i+1, N(s)), URL_CLEAN_UNIX);
}

url
abstract_view (tm_view vw) {
  if (vw == NULL) return url_none ();
  string name= encode_url (vw->buf->buf->name);
  //cout << vw->buf->buf->name << " -> " << name << "\n";
  string nr  = as_string (vw->nr);
  return "tmfs://view/" * nr * "/" * name;
}

static tm_view
view_number (tm_buffer buf, int nr) {
  for (int i=0; i<N(buf->vws); i++)
    if (buf->vws[i]->nr == nr)
      return buf->vws[i];
  return NULL;
}

tm_view
concrete_view (url u) {
  if (is_none (u)) return NULL;
  string s= as_string (u);
  if (!starts (s, "tmfs://view/")) return NULL;
  s= s (N (string ("tmfs://view/")), N(s));
  int i= search_forwards ("/", 0, s);
  if (i < 0) return NULL;
  int nr= as_int (s (0, i));
  string enc= s (i+1, N(s));
  // The view names its buffer by encode_url, which is compared, not parsed
  // back: a parse can give the name of another buffer. A file with a star
  // (a*b.scm) gives a wildcard (#790), a path of the system taken as it is
  // (url_system_literal) gives a list for a:b.tm, and the name of another
  // file for a folder named ~ or $X, whose buffer may be open too (#905).
  // A buffer named with a wildcard (Save as a*.tm) and the buffer of the
  // file a*.tm have the same view names: the parsed name is tried first,
  // then the buffer which holds a view of this number.
  tm_buffer buf= concrete_buffer (decode_url (enc));
  if (!is_nil (buf) && encode_url (buf->buf->name) == enc) {
    tm_view vw= view_number (buf, nr);
    if (vw != NULL) return vw;
  }
  for (i=0; i<N(bufs); i++)
    if (encode_url (bufs[i]->buf->name) == enc) {
      tm_view vw= view_number (bufs[i], nr);
      if (vw != NULL) return vw;
    }
  return NULL;
}

/******************************************************************************
* Views associated to editor, window, or buffer
******************************************************************************/

tm_view the_view= NULL;

bool
has_current_view () {
  return the_view != NULL;
}

void
set_current_view (url u) {
  tm_view vw= concrete_view (u);
  //ASSERT (is_none (u) || starts (as_string (tail (u)), "no_name") || vw != NULL, "bad view");
  the_view= vw;
  if (vw != NULL) {
    the_drd = vw->ed->drd;
    vw->buf->buf->last_visit= texmacs_time ();
  }
}

// The view of each editor, for focus_on_editor, which each call of the
// editor's host makes (Texmacs/Server/tm_editor_host.cpp): kept when a view
// is made and when it goes
static hashmap<pointer,pointer> editor_view (NULL);

url
get_current_view () {
  ASSERT (the_view != NULL, "no active view");
  return abstract_view (the_view);
}

url
get_current_view_safe () {
  if (the_view == NULL) return url_none ();
  return abstract_view (the_view);
}

void notify_delete_view (url u);

editor
get_current_editor () {
  // (the current view itself: its name made, then parsed back to the same
  // view, was 28% of the time of the command search, whose menus ask the
  // environment of the editor again and again, get-env)
  if (the_view != NULL) return the_view->ed;
  url u= get_current_view();
  tm_view vw= concrete_view (u);
  if (vw == NULL) { // HACK: shouldn't happen!
    FAILED ("Current view is NULL");
    notify_delete_view (u);
    array<url> history = get_all_views();
    if (history == NULL || N(history) == 0)
      FAILED("View history is empty")
    return view_to_editor (history[N(history)-1]);
  }
  return vw->ed;
}

array<url>
buffer_to_views (url name) {
  tm_buffer buf= concrete_buffer (name);
  array<url> r;
  if (is_nil (buf)) return r;
  for (int i=0; i<N(buf->vws); i++)
    r << abstract_view (buf->vws[i]);
  return r;
}

url
view_to_buffer (url u) {
  tm_view vw= concrete_view (u);
  if (vw == NULL) return url_none ();
  return vw->buf->buf->name;
}

url
view_to_window (url u) {
  tm_view vw= concrete_view (u);
  if (vw == NULL) return url_none ();
  return place_url (vw->place);
}

editor
view_to_editor (url u) {
  tm_view vw= concrete_view (u);
  if (vw == NULL) {
    notify_delete_view (u); // HACK: returns to valid (?) state.
#ifdef ADVANCED_DEVELOPER_MODE
    failed_error << "View is " << u << "\n";
    FAILED ("View admits no editor");
#else
    return editor ();
#endif
  }
  return vw->ed;
}

/******************************************************************************
* Viewing history
******************************************************************************/

// (kept in Scheme, the last one first: kernel/texmacs/tm-registry.scm)

void
notify_set_view (url u) {
  call ("view-history-add", object (u));
}

void
notify_delete_view (url u) {
  call ("view-history-remove", object (u));
}

url
get_recent_view (url name, bool same, bool other, bool active, bool passive) {
  // Get most recent view with the following filters:
  //   If same, then the name of the buffer much be name
  //   If other, then the name of the buffer much be other than name
  //   If active, then the buffer must be active
  //   If passive, then the buffer must be passive
  array<object> args;
  args << object (name) << object (same) << object (other)
       << object (active) << object (passive);
  return as_url (call ("view-recent*", args));
}

array<url>
get_all_views () {
  array<url> r;
  array<object> a= as_array_object (call ("view-list"));
  for (int i=0; i<N(a); i++) r << as_url (a[i]);
  return r;
}

/******************************************************************************
* Creation of views on buffers
******************************************************************************/

url tm_init_buffer_file= url_none ();
url my_init_buffer_file= url_none ();

url
get_new_view (url name) {
  //cout << "Creating new view " << name << "\n";

  create_buffer (name, tree (DOCUMENT));
  tm_buffer buf= concrete_buffer (name);
  editor    ed = new_editor (buf);
  tm_view   vw = tm_new<tm_view_rep> (buf, ed);
  buf->vws << vw;
  editor_view ((pointer) ed.operator-> ())= (pointer) vw;
  ed->set_data (buf->data);

  url temp= get_current_view_safe ();
  set_current_view (abstract_view (vw));
  if (is_none (tm_init_buffer_file))
    tm_init_buffer_file= "$TEXMACS_PATH/progs/init-buffer.scm";
  if (is_none (my_init_buffer_file))
    my_init_buffer_file= "$TEXMACS_HOME_PATH/progs/my-init-buffer.scm";
  if (exists (tm_init_buffer_file)) exec_file (tm_init_buffer_file);
  if (exists (my_init_buffer_file)) exec_file (my_init_buffer_file);
  set_current_view (temp);

  //cout << "View created " << abstract_view (vw) << "\n";
  return abstract_view (vw);
}

url
get_passive_view (url name) {
  // a view on the buffer shown at no place, made if needed
  return as_url (call ("view-passive", object (name)));
}

// The font inspector and the font report ask the editor for its typeset
// boxes and the box path at the cursor or the mouse, and the boxes for the
// fonts they were typeset with (font_debug_boxes.cpp)
static tree
editor_font_debug_info (editor ed, bool at_mouse) {
  return box_font_debug_info (ed->get_box_root (),
                              ed->get_box_path_at (at_mouse), at_mouse);
}

// The glyph at the cursor (or at the last position of the mouse)
tree
font_debug_info (bool at_mouse) {
  return editor_font_debug_info (get_current_editor (), at_mouse);
}

// The same in another buffer: the font inspector keeps looking at the
// document it was opened on while another buffer, such as its font report,
// has the focus. Only a view shown in a window is asked; none is created.
tree
font_debug_info_of (url name, bool at_mouse) {
  array<url> vs= buffer_to_views (name);
  for (int i=0; i<N(vs); i++)
    if (!is_none (view_to_window (vs[i])))
      return editor_font_debug_info (view_to_editor (vs[i]), at_mouse);
  return tree (TUPLE);
}

// Every character of the typeset document, counted by the route its font took
tree
font_debug_report () {
  return box_font_debug_report (get_current_editor ()->get_box_root ());
}

url
get_recent_view (url name) {
  // the most recent view on the buffer, the current one or one shown first
  return as_url (call ("view-recent", object (name)));
}

/******************************************************************************
* Destroying a view
******************************************************************************/

// What takes the place of the view, and the new current view, are decided
// in Scheme (view-delete, kernel/texmacs/tm-registry.scm); here the view
// only goes

void
delete_view (url u) {
  call ("view-delete", object (u));
}

void
destroy_view (url u) {
  tm_view vw= concrete_view (u);
  if (vw == NULL) return;
  tm_buffer buf= vw->buf;
  int i, j, n= N(buf->vws);
  for (i=0; i<n; i++)
    if (buf->vws[i] == vw) {
      array<tm_view> a (n-1);
      for (j=0; j<n-1; j++)
        if (j<i) a[j]= buf->vws[j];
        else a[j]= buf->vws[j+1];
      buf->vws= a;
      break; // buf->vws is now shorter: do not read past its end
    }
  notify_delete_view (u);
  if (the_view == vw) the_view= NULL;
  editor_view->reset ((pointer) vw->ed.operator-> ());
  vw->ed->buf= NULL;
  tm_delete (vw);
}

void
notify_rename_before (url old_name) {
  array<url> vs= buffer_to_views (old_name);
  for (int i=0; i<N(vs); i++)
    notify_delete_view (vs[i]);
}

void
notify_rename_after (url new_name) {
  array<url> vs= buffer_to_views (new_name);
  for (int i=0; i<N(vs); i++)
    notify_set_view (vs[i]);
  // the views keep their numbers: the numbers of the new name go on after
  // them, also once these views are deleted
  tm_buffer buf= concrete_buffer (new_name);
  if (!is_nil (buf))
    for (int i=0; i<N(buf->vws); i++)
      if (buf->vws[i]->nr > view_number_table [new_name->t])
        view_number_table (new_name->t)= buf->vws[i]->nr;
}

/******************************************************************************
* Attaching and detaching views
******************************************************************************/

void tau_view_shown (editor_rep* ed, int place, bool shown); // Tau/tau_hooks.cpp

void
attach_view (url win_u, url u) {
  int     place= url_place (win_u);
  tm_view vw   = concrete_view (u);
  if (place == 0 || vw == NULL) return;
  vw->place= place;
  tau_view_shown (vw->ed.operator -> (), place, true);
  vw->ed->resume ();
  notify_set_view (u);
}

void
detach_view (url u) {
  tm_view vw = concrete_view (u);
  if (vw == NULL || vw->place == 0) return;
  int place= vw->place;
  vw->ed->suspend ();
  tau_view_shown (vw->ed.operator -> (), place, false);
  vw->place= 0;
}

/******************************************************************************
* Switching views
******************************************************************************/

// (the rules: place-set-view and switch-to-buffer, tm-registry.scm)

void
window_set_view (url win_u, url new_u, bool focus) {
  call ("place-set-view", object (win_u), object (new_u), object (focus));
}

void
switch_to_buffer (url name) {
  call ("switch-to-buffer", object (name));
}

// the drd of the current view, for what is computed for it; the one which
// was there is returned
drd_info
use_current_drd () {
  drd_info old= the_drd;
  tm_view vw= concrete_view (get_current_view_safe ());
  if (vw != NULL) the_drd= vw->ed->drd;
  return old;
}

void
set_current_drd (url name) {
  url u= get_passive_view (name);
  tm_view vw= concrete_view (u);
  if (vw != NULL) the_drd = vw->ed->drd;
}

void
focus_on_editor (editor ed) {
  pointer p= (pointer) ed.operator-> ();
  if (editor_view->contains (p)) {
    // (as set_current_view, without a name to find the view from)
    tm_view vw= (tm_view) editor_view [p];
    the_view= vw;
    the_drd = vw->ed->drd;
    vw->buf->buf->last_visit= texmacs_time ();
    return;
  }
  std_warning << "Warning: editor no longer exists, "
              << "may indicate synchronization error\n";
}

// The keyboard goes to the view @u, which becomes the current one (the view
// is chosen by buffer-focus*, tm-registry.scm)
void
take_view_focus (url u) {
  tm_view new_vw= concrete_view (u);
  if (new_vw == NULL) return;
  if (the_view != NULL) the_view->ed->suspend ();
  set_current_view (u);
  new_vw->ed->resume ();
  send_keyboard_focus (new_vw->cv);
}

// The view @new_u goes to the cursor of the view @old_u (clone-place)
void
copy_view_cursor (url old_u, url new_u) {
  tm_view old_vw= concrete_view (old_u);
  tm_view new_vw= concrete_view (new_u);
  if (old_vw == NULL || new_vw == NULL) return;
  new_vw->ed->go_to (old_vw->ed->the_path ());
}
