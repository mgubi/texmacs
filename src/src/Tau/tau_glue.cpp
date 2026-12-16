
/******************************************************************************
* MODULE     : tau_glue.cpp
* DESCRIPTION: The primitives of Scheme which only Tau has
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* What Scheme decides for the page (kernel/gui/tau-turn.scm) needs a few
* things which only the C++ knows: the number by which the page knows the
* view at a place, the size of a picture, a simplification of the trees
* of the converters. They are installed when the core starts (gui_open).
******************************************************************************/

#include "Tau/tau_widget.hpp"
#include "Scheme/glue.hpp"
#include "convert.hpp"
#include "picture.hpp"
#include "tm_window.hpp"
#include "new_window.hpp"
#include "boot.hpp"

// (tau-view-number place): the number of the view shown at the place of
// number place, as the page knows it, or #f
static tmscm
tau_view_number_tm (tmscm place) {
  TMSCM_ASSERT (tmscm_is_int (place), place, TMSCM_ARG1, "tau-view-number");
  tm_view vw= place_view (tmscm_to_int (place));
  if (vw == NULL) return bool_to_tmscm (false);
  simple_widget_rep* v= dynamic_cast<simple_widget_rep*> (vw->cv.rep);
  if (v == NULL) return bool_to_tmscm (false);
  return int_to_tmscm (v->id);
}

// (tau-picture-size path): the width and the height in pixels of the
// picture in the file path (of the system), or #f
static tmscm
tau_picture_size_tm (tmscm path) {
  TMSCM_ASSERT (tmscm_is_string (path), path, TMSCM_ARG1, "tau-picture-size");
  picture pic= load_picture (url_system (tmscm_to_string (path)),
                             -1, -1, tree (""), PIXEL);
  if (is_nil (pic)) return bool_to_tmscm (false);
  array<double> a;
  a << (double) pic->get_width () << (double) pic->get_height ();
  return array_double_to_tmscm (a);
}

// (tau-default-with-simplify t): what the converters make of a pasted
// snippet, without the settings which are those of the document anyway
static tmscm
tau_default_with_simplify_tm (tmscm t) {
  TMSCM_ASSERT (tmscm_is_tree (t), t, TMSCM_ARG1, "tau-default-with-simplify");
  return tree_to_tmscm (default_with_simplify (tmscm_to_tree (t)));
}

// (tau-apply-icon-set): the icon set of the preferences on the path of the
// icons again, when it changed (tau-turn.scm, tau-follow-icon-set)
static tmscm
tau_apply_icon_set_tm () {
  apply_icon_set ();
  return TMSCM_UNSPECIFIED;
}

// (tau-theme dark): the colour around the pages, dark or light (the shell
// says it when the theme of its widgets changes; the page calls tau_theme)
extern "C" void tau_theme (int dark);
static tmscm
tau_theme_tm (tmscm dark) {
  TMSCM_ASSERT (tmscm_is_int (dark), dark, TMSCM_ARG1, "tau-theme");
  tau_theme (tmscm_to_int (dark));
  return TMSCM_UNSPECIFIED;
}

// (tau-dark-paper-follow): the preference "dark paper" changed
extern "C" void tau_dark_paper_changed ();
static tmscm
tau_dark_paper_follow_tm () {
  tau_dark_paper_changed ();
  return TMSCM_UNSPECIFIED;
}

void
tau_install_glue () {
  tmscm_install_procedure ("tau-dark-paper-follow", tau_dark_paper_follow_tm, 0, 0, 0);
  tmscm_install_procedure ("tau-theme", tau_theme_tm, 1, 0, 0);
  tmscm_install_procedure ("tau-apply-icon-set", tau_apply_icon_set_tm, 0, 0, 0);
  tmscm_install_procedure ("tau-view-number", tau_view_number_tm, 1, 0, 0);
  tmscm_install_procedure ("tau-picture-size", tau_picture_size_tm, 1, 0, 0);
  tmscm_install_procedure ("tau-default-with-simplify",
                           tau_default_with_simplify_tm, 1, 0, 0);
}
