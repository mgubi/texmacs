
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
#include "dictionary.hpp"
#include "new_document.hpp"
#include "drd_std.hpp"

#ifdef OS_MINGW
#define WINPATHS
#endif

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

tm_view_rep::tm_view_rep (tm_buffer buf2, editor ed2):
  buf (buf2), ed (ed2), win (NULL), nr (new_view_number (buf2)) {}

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
  return abstract_window (vw->win);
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

array<url> view_history;

void
notify_set_view (url u) {
  int i;
  for (i=0; i<N(view_history); i++)
    if (view_history[i] == u) break;
  if (i >= N(view_history))
    view_history= append (u, view_history);
  else {
    int j;
    for (j=i; j>0; j--)
      view_history[j]= view_history[j-1];
    view_history[j]= u;
  }
}

void
notify_delete_view (url u) {
  for (int i=0; i<N(view_history); i++)
    if (view_history[i] == u) {
      view_history= append (range (view_history, 0, i),
			    range (view_history, i+1, N(view_history)));
      return;
    }
}

url
get_recent_view (url name, bool same, bool other, bool active, bool passive) {
  // Get most recent view with the following filters:
  //   If same, then the name of the buffer much be name
  //   If other, then the name of the buffer much be other than name
  //   If active, then the buffer must be active
  //   If passive, then the buffer must be passive
  int i;
  for (i= 0; i < N(view_history); i++) {
    tm_view vw= concrete_view (view_history[i]);
    if (vw != NULL) {
      if (same && vw->buf->buf->name != name) continue;
      if (other && vw->buf->buf->name == name) continue;
      if (active && vw->win == NULL) continue;
      if (passive && vw->win != NULL) continue;
      return view_history[i];
    }
  }
  return url_none ();
}

array<url>
get_all_views () {
  return view_history;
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
  editor    ed = new_editor (get_server () -> get_server (), buf);
  tm_view   vw = tm_new<tm_view_rep> (buf, ed);
  buf->vws << vw;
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
  // Get a view on a buffer, but not one which is attached to a window
  // Create a new view if no such view exists
  tm_buffer buf= concrete_buffer_insist (name);
  if (is_nil (buf)) return url_none ();
  array<url> vs= buffer_to_views (name);
  for (int i=0; i<N(vs); i++) {
    url win= view_to_window (vs[i]);
    if (is_none (win)) return vs[i];
  }
  return get_new_view (buf->buf->name);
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
  // Get (most) recent view on a buffer, with a preference for
  // the current buffer or another view attached to a window
  array<url> vs= buffer_to_views (name);
  if (N(vs) == 0) return get_new_view (name);
  url u= get_current_view ();
  if (view_to_buffer (u) == name) return u;
  url r= get_recent_view (name, true, false, true, false);
  if (!is_none (r)) return r;
  r= get_recent_view (name, true, false, false, false);
  if (!is_none (r)) return r;
  return vs[0];
}

/******************************************************************************
* Destroying a view
******************************************************************************/

void detach_view (url u);
void window_set_view (url win_u, url new_u, bool focus);

void
delete_view (url u) {
  tm_view vw= concrete_view (u);
  if (vw == NULL) return;
  // a window which shows the view, and the current view, must not keep it:
  // the window shows another view, of the same buffer if possible. The
  // window of an embedded editor (texmacs-input) is not in the window table
  // and is deleted with its buffer: it is left alone (its widget may be
  // detached already, as in the Cocoa port when the dialog closes)
  if (vw->win != NULL &&
      concrete_window (abstract_window (vw->win)) != NULL) {
    url name= vw->buf->buf->name;
    url other= get_recent_view (name, true, false, false, true);
    for (int k=0; is_none (other) && k<N(vw->buf->vws); k++)
      if (vw->buf->vws[k] != vw && vw->buf->vws[k]->win == NULL)
        other= abstract_view (vw->buf->vws[k]);
    if (is_none (other)) other= get_recent_view (name, false, true, false, true);
    if (is_none (other)) {
      // a new view of the most recent other buffer, as kill_buffer does
      url ob= view_to_buffer (get_recent_view (name, false, true, false, false));
      if (!is_none (ob)) other= get_passive_view (ob);
    }
    if (is_none (other)) detach_view (u);
    else window_set_view (abstract_window (vw->win), other,
                          the_view == vw || the_view == NULL);
  }
  else if (vw->win != NULL) {
    // The view of an embedded editor whose field did not end: TeXmacs ends
    // a field first (end_field clears the links below), so this is Scheme
    // code which closes the buffer of a field, or deletes its view, while
    // its widget exists (#663). The window and its widget stay, and are
    // deleted by close_embedded_command_rep, which finds no view then. The
    // widget keeps the editor, without a buffer: its handlers return at
    // once, and the end of the event in which this may run (a key whose
    // command closes the buffer) checks the buffer (end_editing). The
    // widget is not detached here: it would be destroyed under the handler
    // of that event. (vw->win is cleared for the code until the view is
    // freed below; the canvas, for the editor, which may outlive it.)
    vw->win= NULL;
    vw->ed->cvw= NULL;
  }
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
  if (the_view == vw) {
    the_view= NULL;
    url other= get_recent_view (url_none (), false, false, true, false);
    if (is_none (other))
      other= get_recent_view (url_none (), false, false, false, false);
    if (!is_none (other)) set_current_view (other);
  }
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

void
update_window_names (url name) {
  // the windows of a buffer shown in several windows (clone-window) are
  // numbered in their titles, as in the Windows list of the Go menu
  tm_buffer buf= concrete_buffer (name);
  if (is_nil (buf)) return;
  array<url> vs= buffer_to_views (name);
  int n= 0, k= 0;
  for (int i=0; i<N(vs); i++)
    if (concrete_window (view_to_window (vs[i])) != NULL) n++;
  for (int i=0; i<N(vs); i++) {
    tm_window win= concrete_window (view_to_window (vs[i]));
    if (win == NULL) continue;
    string title= buf->buf->title;
    // a new string: << would append to the title of the buffer itself
    if (n > 1) title= title * " (" * as_string (++k) * ")";
    win->set_window_name (title);
  }
}

void
attach_view (url win_u, url u) {
  tm_window win= concrete_window (win_u);
  tm_view   vw = concrete_view (u);
  if (win == NULL || vw == NULL) return;
  // cout << "Attach view " << vw->buf->buf->name << "\n";
  vw->win= win;
  widget wid= win->wid;
  set_scrollable (wid, vw->ed);
  vw->ed->cvw= wid.rep;
  ASSERT (is_attached (wid), "widget should be attached");
  vw->ed->resume ();
  win->set_window_url (vw->buf->buf->name);
  update_window_names (vw->buf->buf->name);
  notify_set_view (u);
  // cout << "View attached\n";
}

void
detach_view (url u) {
  tm_view vw = concrete_view (u);
  if (vw == NULL) return;
  tm_window win= vw->win;
  if (win == NULL) return;
  // cout << "Detach view " << vw->buf->buf->name << "\n";
  vw->win= NULL;
  widget wid= win->wid;
  ASSERT (is_attached (wid), "widget should be attached");
  vw->ed->suspend ();
  set_scrollable (wid, glue_widget ());
  win->set_window_name ("TeXmacs");
  win->set_window_url (url_none ());
  update_window_names (vw->buf->buf->name);
  // cout << "View detached\n";
}

/******************************************************************************
* Switching views
******************************************************************************/

void
window_set_view (url win_u, url new_u, bool focus) {
  //cout << "set view " << win_u << ", " << new_u << ", " << focus << "\n";
  tm_window win= concrete_window (win_u);
  if (win == NULL) return;
  //cout << "Found window\n";
  tm_view new_vw= concrete_view (new_u);
  if (new_vw == NULL || new_vw->win == win) return;
  //cout << "Found view\n";
  ASSERT (new_vw->win == NULL, "view attached to other window");
  url old_u= window_to_view (win_u);
  if (!is_none (old_u)) detach_view (old_u);
  attach_view (win_u, new_u);
  if (focus || get_current_view () == old_u)
    set_current_view (new_u);
}

void
switch_to_buffer (url name) {
  //cout << "Switching to buffer " << name << "\n";
  url u= get_passive_view (name);
  tm_view vw= concrete_view (u);
  if (vw == NULL || !has_current_window ()) return;
  window_set_view (get_current_window (), u, true);
  tm_window nwin= vw->win;
  if (nwin != NULL)
    nwin->set_window_zoom_factor (nwin->get_window_zoom_factor ());
  //cout << "Switched to buffer " << vw->buf->buf->name << "\n";
}

void
set_current_drd (url name) {
  url u= get_passive_view (name);
  tm_view vw= concrete_view (u);
  if (vw != NULL) the_drd = vw->ed->drd;
}

void
focus_on_editor (editor ed) {
  array<url> bufs= get_all_buffers ();
  for (int i=0; i<N(bufs); i++) {
    array<url> vs= buffer_to_views (bufs[i]);
    for (int j=0; j<N(vs); j++)
      if (concrete_view (vs[j]) != NULL && view_to_editor (vs[j]) == ed) {
        set_current_view (vs[j]);
        return;
      }
  }

  /* FIXME: directly using get_all_views produces synchronization error
  array<url> vs= get_all_views ();
  for (int i=0; i<N(vs); i++)
    if (view_to_editor (vs[i]) == ed) {
      cout << "Focus on " << vs[i] << "\n";
      set_current_view (vs[i]);
      return;
    }
  */

  std_warning << "Warning: editor no longer exists, "
              << "may indicate synchronization error\n";
  //failed_error << "Name of buffer: " << ed->buf->buf->name << "\n";
  //FAILED ("invalid situation");
}

bool
focus_on_buffer (url name) {
  // Focus on the most recent view on a buffer, preferably active in a window
  // Return false if no view exists for the buffer
  if (the_view != NULL && the_view->buf->buf->name == name) return true;
  url r= get_recent_view (name, true, false, true, false);
  if (is_none (r)) r= get_recent_view (name, true, false, false, false);
  if (is_none (r)) {
    array<url> vws= buffer_to_views (name);
    if (N(vws) > 0) r= vws[0];
  }
  if (is_none (r)) return false;
  set_current_view (r);
  return true;
}

bool
var_focus_on_buffer (url name) {
  if (the_view != NULL && the_view->buf->buf->name == name) return true;
  url r= get_recent_view (name, true, false, true, false);
  if (is_none (r)) r= get_recent_view (name, true, false, false, false);
  if (is_none (r)) {
    array<url> vws= buffer_to_views (name);
    if (N(vws) > 0) r= vws[0];
  }
  if (is_none (r)) return false;
  the_view->ed->suspend ();
  set_current_view (r);
  tm_view new_vw = concrete_view (r);
  new_vw->ed->resume ();
  send_keyboard_focus (new_vw->ed);
  return true;
}
