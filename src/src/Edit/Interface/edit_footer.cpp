
/******************************************************************************
* MODULE     : edit_footer.cpp
* DESCRIPTION: display interesting information for the user in the footer
* COPYRIGHT  : (C) 1999  Joris van der Hoeven
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "edit_interface.hpp"
#include "data_format.hpp"
#include "converter.hpp"
#include "connect.hpp"
#include "dictionary.hpp"

/******************************************************************************
* Set left footer with information about environment variables
******************************************************************************/

void
edit_interface_rep::set_left_footer (tree l) {
  HOST->set_left_footer (this, translate (l));
}

// The text of the footer is composed in Scheme (kernel texmacs
// tm-footer): the editor gathers what it shows, its context, and Scheme
// says it (docs/tau-design.md, stage H1).

void
edit_interface_rep::footer_var (tree& ctx, string var) {
  ctx << tree (TUPLE, var, get_env_string (var), get_init_string (var));
}

void
edit_interface_rep::set_left_footer () {
  // the environment at the cursor: each variable with its value and its
  // initial value
  double base_sz= get_env_int (FONT_BASE_SIZE);
  double sz= get_env_double (FONT_SIZE);
  string mode= get_env_string (MODE);
  string lan = get_env_string (MODE_LANGUAGE (mode));
  tree ctx (TUPLE);
  ctx << tree (TUPLE, "mode", mode, mode)
      << tree (TUPLE, "language", lan,
               as_string (get_init_value (MODE_LANGUAGE (mode))))
      << tree (TUPLE, "new-fonts", new_fonts? "true": "false", "")
      << tree (TUPLE, "size", as_string ((int) ((base_sz+0.5)*sz)), "")
      << tree (TUPLE, "font", main_family (get_env_string (FONT)), "");
  footer_var (ctx, FONT_FAMILY);
  footer_var (ctx, FONT_SERIES);
  footer_var (ctx, FONT_SHAPE);
  footer_var (ctx, MATH_FONT);
  footer_var (ctx, MATH_FONT_FAMILY);
  footer_var (ctx, MATH_FONT_SERIES);
  footer_var (ctx, MATH_FONT_SHAPE);
  footer_var (ctx, PROG_FONT);
  footer_var (ctx, PROG_FONT_FAMILY);
  footer_var (ctx, PROG_FONT_SERIES);
  footer_var (ctx, PROG_FONT_SHAPE);
  footer_var (ctx, PROG_SESSION);
  footer_var (ctx, COLOR);
  // a session: the state of its connection
  if (inside ("session") && (lan != "scheme")) {
    string plan   = get_env_string (PROG_LANGUAGE);
    string session= get_env_string (PROG_SESSION);
    ctx << tree (TUPLE, "connection",
                 as_string (connection_status (plan, session)), plan);
  }
  set_left_footer (as_tree (call ("footer-left-text", object (ctx))));
}

/******************************************************************************
* Set right footer with information about cursor position
******************************************************************************/

void
edit_interface_rep::set_right_footer (tree r) {
  HOST->set_right_footer (this, translate (r));
}

// a node of the document: its label, its name in the DRD, the place of the
// cursor in it, and the node itself
tree
edit_interface_rep::footer_node (tree st, int l) {
  return tree (TUPLE, as_string (L(st)), drd->get_name (L(st)),
               as_string (l), st);
}

void
edit_interface_rep::set_right_footer () {
  // the nodes around the cursor, the outer first, as far as the focus
  array<tree> inner;
  int depth= N(focus_get (false)) + 1;
  for (path p= path_up (tp); rp < p; p= path_up (p))
    if (depth >= N(p))
      inner << footer_node (subtree (et, path_up (p)), last_item (p));
  tree around (TUPLE);
  for (int i= N(inner)-1; i >= 0; i--) around << inner[i];
  // the node of the cursor: the character before it in a string, an
  // emoji sequence whole (a family, a flag, a skin tone, a keycap), not
  // its last code point alone
  tree st= subtree (et, path_up (tp));
  tree at;
  if (is_atomic (st)) {
    int end  = last_item (tp);
    int start= tm_grapheme_start (st->label, end);
    string r= st->label (start, end);
    at= tree (TUPLE, "", r, emoji_name (r),
              cork_to_utf8 (r) != r? "true": "false",
              get_env_string (MODE));
  }
  else {
    at= footer_node (st, last_item (tp));
    at << (N(st) > 0? drd->get_name (L(st[0])): string (""));
  }
  // (the character at the cursor, where the focus is around it; in program
  // code also when the focus is the whole document, as in a source file:
  // a tab or a space is then told apart)
  bool show= (depth >= N(tp) ||
              (is_atomic (st) && get_env_string (MODE) == "prog"));
  tree ctx (TUPLE, around, at, show? "true": "false");
  set_right_footer (as_tree (call ("footer-right-text", object (ctx))));
}

/******************************************************************************
* Set footer with information about execution of latex command
******************************************************************************/

// the footer of a LaTeX or hybrid command: its text, left and right
tree
edit_interface_rep::command_footer (string kind, string name, string help) {
  return as_tree (call ("command-footer-text",
                        object (tree (TUPLE, kind, name, help))));
}

void
edit_interface_rep::hybrid_message (string kind, string name) {
  tree t= command_footer (kind, name, "");
  set_message (t[0], t[1]);
}

bool
edit_interface_rep::set_latex_footer (tree st) {
  if (is_atomic (st)) 
    if (is_func (subtree (et, path_up (tp, 2)), LATEX, 1) ||
        is_func (subtree (et, path_up (tp, 2)), HYBRID, 1)) {
      string s= st->label;
      string help;
      command cmd;
      if (HOST->kbd_get_command (s, help, cmd)) {
        tree t= command_footer ("latex", s, help);
        set_left_footer (t[0]);
        set_right_footer (t[1]);
        return true;
      }
    }
  return false;
}

bool
edit_interface_rep::set_hybrid_footer (tree st) {
  // WARNING: update edit_dynamic_rep::activate_hybrid when updating this
  if (is_atomic (st))
    if (is_func (subtree (et, path_up (tp, 2)), HYBRID, 1)) {
      string msg;
      // macro argument
      string name= st->label;
      path mp= search_upwards (MACRO);
      if (!is_nil (mp)) {
        tree mt= subtree (et, mp);
        int i, n= N(mt)-1;
        for (i=0; i<n; i++)
          if (mt[i] == name) {
            hybrid_message ("argument", name);
            return true;
          }
      }
      // macro application
      tree f= get_env_value (name);
      if (drd->contains (name) && (f == UNINIT))
        hybrid_message ("primitive", name);
      else if (is_func (f, MACRO) || is_func (f, XMACRO))
        hybrid_message ("macro", name);
      else if (f != UNINIT)
        hybrid_message ("value", name);
      else return false;
      return true;
    }
  return false;
}

/******************************************************************************
* Update footer
******************************************************************************/

TM_DEBUG
(
  int concrete_count = 0;
  int abstract_count = 0;
  int box_count      = 0;
  int event_count    = 0;
  int widget_count   = 0;
  int line_item_count= 0;
  int list_count     = 0;
  int command_count  = 0;
  int observer_count = 0;
  int iterator_count = 0;
  int function_count = 0;
  int instance_count = 0;
)

void
edit_interface_rep::set_footer () {
  TM_DEBUG
  (
    cout << "--------------------------------------------------------------\n";
    cout << "concrete  " << concrete_count << "\n";
    cout << "abstract  " << abstract_count << "\n";
    cout << "widget    " << widget_count << "\n";
    cout << "box       " << box_count << "\n";
    cout << "event     " << event_count << "\n";
    cout << "line item " << line_item_count << "\n";
    cout << "list      " << list_count << "\n";
    cout << "command   " << command_count << "\n";
    cout << "observer  " << observer_count << "\n";
    cout << "iterator  " << iterator_count << "\n";
    cout << "function  " << function_count << "\n";
    cout << "instance  " << instance_count << "\n";
  )

  // tell whether the footer shows the environment at the cursor (and
  // not a message): an interactive footer replaces only that, see
  // (texmacs menus footer-menu)
  call ("footer-environment-notify", object (false));
  if ((message_l == "") && (message_r == "")) {
    last_l= ""; last_r= "";
    tree st= subtree (et, path_up (tp));
    if (set_latex_footer (st)) return;
    if (set_hybrid_footer (st)) return;
    call ("footer-environment-notify", object (true));
    set_left_footer();
    set_right_footer();
  }
  else {
    if (message_l == "") set_left_footer ();
    else set_left_footer (message_l);
    if (message_r == "") set_right_footer ();
    else set_right_footer (message_r);
    message_l= message_r= "";
  }
}

/******************************************************************************
* Exported routines
******************************************************************************/

void
edit_interface_rep::set_message (tree l, tree r, bool temp) {
  eval ("(set-message-notify)");
  message_l= l;
  message_r= r;
  if (!temp) {
    last_l= l;
    last_r= r;
  }
  notify_change (THE_DECORATIONS);
  // the footer is updated with the menus, which wait for the editor to be
  // idle with the keyboard: an editor without it (a dialog has it, in Tau
  // a part of the page where the footer stays in view) shows the message
  // at once
  if (!got_focus) set_footer ();
}

void
edit_interface_rep::recall_message () {
  set_message (last_l, last_r);
}
