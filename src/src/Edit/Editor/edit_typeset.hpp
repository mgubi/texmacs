
/******************************************************************************
* MODULE     : edit_typeset.hpp
* DESCRIPTION: the typeset structure for the mathematical editor
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#ifndef EDIT_TYPESET_H
#define EDIT_TYPESET_H
#include "env.hpp"
#include "typesetter.hpp"
#include "editor.hpp"
#include "hashset.hpp"

class document_rep;
class edit_typeset_rep: virtual public editor_rep {
protected:
  tree the_style;                         // document style
  hashmap<path,hashmap<string,tree> > cur; // environment at different paths
  hashmap<string,tree> stydef;            // environment after styles
  hashmap<string,tree> pre;               // environment after styles and init
  int                  pre_version;       // incremented whenever pre changes
                                          // (only through set_pre)
  int                  prep_version;      // pre_version of prep_env
  hashmap<string,tree> prep_env;          // default env patched with pre
  array<string>        prep_active;       // active variables of pre
  hashmap<string,tree> init;              // environment changes w.r.t. style
  hashmap<string,tree> fin;               // environment changes w.r.t. doc
  hashmap<string,tree> grefs;             // global references
  bool                 recording_html;    // exec_html records the formulas
  // a document in the Plain theme is typeset for the screen in the Dark
  // mode theme while the interface is dark (screen_style): not when it is
  // printed or exported (plain_depth > 0, see plain_style_scope)
  bool                 screen_dark;       // dark-mode in the style typeset
  int                  plain_depth;       // printing or exporting
  tree                 implicit_key;      // the style last asked to Scheme
  bool                 implicit_ok;       // and its answer
  bool                 screen_dark_wanted ();
  tree                 screen_style ();
  friend struct plain_style_scope;
  edit_env env;                           // the environment for typesetting
  typesetter ttt;                         // the (not) yet typesetted document
  // the numbers of the nodes of the buffer at the last typesetting (see
  // edit_env_rep::record_number): the record of the root they were read
  // from, its entries <hidden-binding|node|value>, the index of the entry
  // of a node (-1: entries with other values) and a hash of the table
  array<tree>          numbers_record;
  int                  numbers_record_n;
  array<tree>          numbers_entries;
  hashmap<pointer,int> numbers_index;
  int                  numbers_stamp;
  void                 update_numbers ();

public:
  // The environments of the formulas of the last expansion of the buffer for
  // the HTML export (exec_html). They have the numbers html_first, ... and
  // numbers are never given twice, in all editors: formula html_first + i is
  // typeset in the prepared environment, patched with html_base, with
  // html_segs_full[html_seg_of[i]] (or html_segs[1], ...,
  // html_segs[html_seg_of[i]]) and then with html_envs[i] (recorded by
  // edit_env_rep::record_formula).
  static int html_count;                          // numbers given so far
  static array<edit_typeset_rep*> html_recorders; // editors with formulas
  int html_first;
  hashmap<string,tree> html_base;         // environment at the start
  array<hashmap<string,tree> > html_envs; // changes for each formula
  array<hashmap<string,tree> > html_segs; // and those before them
  array<hashmap<string,tree> > html_segs_full;
  array<int> html_seg_of;                 // (see edit_env_rep::formula_envs)
  void forget_html_envs ();
  // The prepared environment patched with html_base and with the segments
  // up to html_made_seg, made once for the formulas, and changed in place
  // from one segment to another (see html_prepare)
  int html_made_version;                  // pre_version of html_made
  int html_made_seg;                      // its segment
  hashmap<string,tree> html_made;
  array<string> html_active;              // its active variables
  hashmap<string,tree> html_resolve (hashmap<string,tree> patch);
  void html_prepare (int i);
  void html_move (hashmap<string,tree> h);
  void html_goto_segment (int seg);
  // The formulas typeset for the export, with what their typesetting read,
  // as a bridge records it (see bridge_rep::same_inputs): a formula whose
  // inputs have the same values, in whatever environment, is the same, and
  // has the same number (html_snippet_id), for the caches of the export
  struct html_snippet {
    int id;
    unsigned long long state;    // the derived state (fonts, colour...)
    array<int> vars;             // the variables read before written
    unsigned long long vals;     // a hash of their values
    array<string> keys;          // the references looked up
    array<tree> values;          // and their values
    bool zoom;                   // the zoom factor was read
    tree zoom_at;                // (its value)
  };
  static int html_snippet_count;  // numbers given so far
  static int html_snippet_made;   // the number of the last one typeset
  hashmap<tree,array<html_snippet> > html_snippets;

protected:
  typesetter           get_typesetter ();
  tree                 get_style ();
  void                 set_style (tree t);
  hashmap<string,tree> get_init ();
  hashmap<string,tree> get_fin ();
  hashmap<string,tree> get_ref ();
  hashmap<string,tree> get_aux ();
  hashmap<string,tree> get_att ();
  void                 set_init (hashmap<string,tree> init= tree ("?"));
  void                 add_init (hashmap<string,tree> init);
  void                 set_fin (hashmap<string,tree> fin);
  void                 set_ref (hashmap<string,tree> ref);
  void                 set_aux (hashmap<string,tree> aux);
  void                 set_att (hashmap<string,tree> att);

public:
  edit_typeset_rep ();
  ~edit_typeset_rep ();
  void clear_local_info ();
  void set_data (new_data data);
  void get_data (new_data& data);

  SI       as_length (string l);
  string   add_lengths (string l1, string l2);
  string   sub_lengths (string l1, string l2);
  string   max_lengths (string l1, string l2);
  string   min_lengths (string l1, string l2);
  string   multiply_length (double x, string l);
  bool     is_length (string s);
  double   divide_lengths (string l1, string l2);

  void     init_update ();
  void     drd_update ();
#ifdef EXPERIMENTAL
  void     environment_update ();
#endif
  tree     get_full_env ();
  bool     defined_at_cursor (string var_name);
  bool     defined_at_init (string var_name);
  bool     defined_in_init (string var_name);
  tree     get_env_value (string var_name, path p);
  tree     get_env_value (string var_name);
  tree     get_init_value (string var_name);
  string   get_env_string (string var_name);
  string   get_init_string (string var_name);
  int      get_env_int (string var_name);
  int      get_init_int (string var_name);
  double   get_env_double (string var_name);
  double   get_init_double (string var_name);
  color    get_env_color (string var_name);
  color    get_init_color (string var_name);
  language get_env_language ();
  int      get_page_count ();
  SI       get_page_width (bool deco);
  SI       get_page_overflow ();
  SI       get_pages_width (bool deco);
  SI       get_page_height (bool deco);
  SI       get_total_width (bool deco);
  SI       get_total_height (bool deco);

  tree     exec (tree t, hashmap<string,tree> env, bool expand_refs= true);
  tree     exec_texmacs (tree t, path p);
  tree     exec_texmacs (tree t);
  tree     exec_verbatim (tree t, path p);
  tree     exec_verbatim (tree t);
  tree     exec_html (tree t, path p);
  tree     exec_html (tree t);
  tree     exec_markdown (tree t, path p);
  tree     exec_markdown (tree t);
  tree     exec_office (tree t, path p);
  tree     exec_office (tree t);
  tree     exec_latex (tree t, path p);
  tree     exec_latex (tree t);
  tree     texmacs_exec (tree t);
  tree     var_texmacs_exec (tree t);

  tree     checkout_animation (tree t);
  tree     commit_animation (tree t);

  void     change_style (tree style);
  void     change_style_local (tree style);
  tree     get_init_all ();
  int      get_meta_hash ();
  void     init_env (string var, tree by);
  void     init_default (string var);
  void     init_env_local (string var, tree by);
  void     init_default_local (string var);
  void     set_zoom (tree z);
  void     init_style ();
  void     init_style (string style);
  tree     get_ref (string key);
  tree     get_aux (string key);
  tree     get_att (string key);
  tree     get_typeset_number (tree t);
  int      get_typeset_numbers_stamp ();
  void     set_ref (string key, tree im);
  void     set_aux (string key, tree im);
  void     set_att (string key, tree im);
  void     reset_ref (string key);
  void     reset_aux (string key);
  void     reset_att (string key);
  array<string> find_refs (string val, bool global);
  array<string> list_refs (bool global);
  array<string> list_auxs (bool global);
  array<string> list_atts (bool global);

  void     typeset_style_use_cache (tree style);
  void     set_pre (hashmap<string,tree> h);
  void     set_pre (string var, tree val);
  void     typeset_preamble ();
  void     check_screen_style ();
  void     typeset_bind_project ();
  void     typeset_prepare_buffer ();
  void     typeset_prepare ();
  void     typeset_invalidate_env ();
  void     typeset_exec_until (path p);
  void     typeset_invalidate (path p);
  void     typeset_invalidate_all ();
  void     typeset_invalidate_labels ();
  void     typeset_invalidate_keep ();
  void     typeset_invalidate_inclusions ();
  void     typeset_invalidate_pictures ();
  bool     typeset_renumber_labels ();
  void     typeset_invalidate_players (path p, bool reattach);
  void     typeset_sub (SI& x1, SI& y1, SI& x2, SI& y2);
  void     typeset (SI& x1, SI& y1, SI& x2, SI& y2);
  void     typeset_forced ();

  friend class tm_window_rep;
  friend class tm_server_rep;
};

// The document typeset with its own style, without the theme added for
// the screen (print_doc, exec_html...); the screen style comes back at the
// end
struct plain_style_scope {
  edit_typeset_rep* ed;
  bool active;
  plain_style_scope (edit_typeset_rep* ed2, bool active2= true):
    ed (ed2), active (active2) { if (active) ed->plain_depth++; }
  ~plain_style_scope () {
    if (!active) return;
    ed->plain_depth--;
    if (ed->plain_depth == 0 && ed->screen_dark_wanted ())
      ed->typeset_preamble ();
  }
};

#endif // defined EDIT_TYPESET_H
