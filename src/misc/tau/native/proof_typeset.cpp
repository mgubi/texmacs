
/******************************************************************************
* MODULE     : proof_typeset.cpp
* DESCRIPTION: the lower layers of Tau without the application
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

// The proof that the layers L0, L1 and L2 (misc/tau/layers.txt) stand on
// their own: it is linked with their libraries only, without the editor,
// the application nor Scheme, and no service is registered. It loads a
// document, typesets it with its style, and prints its pages to a PDF:
//
//   proof_typeset file.tm out.pdf
//
// (TEXMACS_PATH and TEXMACS_HOME_PATH as for TeXmacs; misc/tau/native/Makefile,
// target proof-check)

#include "tm_ostream.hpp"
#include "file.hpp"
#include "sys_utils.hpp"
#include "data_cache.hpp"
#include "drd_std.hpp"
#include "data_format.hpp"
#include "new_style.hpp"
#include "env.hpp"
#include "typesetter.hpp"
#include "printer.hpp"
#include "renderer.hpp"
#include "services.hpp"
#include "gui.hpp"
#include "font.hpp"

tree the_et;

// the platform services of gui.hpp which the typesetter asks: a host
// implements them (src/Tau/tau_stubs.cpp...); here nothing interrupts
bool check_event (int type) { (void) type; return false; }

static void
set_search_path (string var, url roots) {
  if (get_env (var) == "") set_env (var, as_string (search_sub_dirs (roots)));
}

int
main (int argc, char** argv) {
  if (argc != 3) {
    cerr << "usage: proof_typeset file.tm out.pdf\n";
    return 2;
  }
  if (get_env ("TEXMACS_PATH") == "" || get_env ("TEXMACS_HOME_PATH") == "") {
    cerr << "proof_typeset: TEXMACS_PATH and TEXMACS_HOME_PATH must be set\n";
    return 2;
  }
  set_env ("LC_NUMERIC", "POSIX");
  set_search_path ("TEXMACS_STYLE_PATH",
                   url ("$TEXMACS_PATH/styles") | url ("$TEXMACS_PATH/packages"));
  if (get_env ("TEXMACS_FILE_PATH") == "")
    set_env ("TEXMACS_FILE_PATH", get_env ("TEXMACS_STYLE_PATH"));
  // the folders of the home which the fonts and the caches write in
  const char* dirs[]= { "fonts", "fonts/error", "fonts/tfm", "fonts/pk",
                        "system", "system/cache", "system/tmp", NULL };
  mkdir (url ("$TEXMACS_HOME_PATH"));
  for (int i=0; dirs[i] != NULL; i++)
    if (!is_directory (url ("$TEXMACS_HOME_PATH") * url (dirs[i])))
      mkdir (url ("$TEXMACS_HOME_PATH") * url (dirs[i]));
  the_et     = tuple ();
  the_et->obs= ip_observer (path ());
  cache_initialize ();
  // the fonts of the font database, as the application chooses at its start
  // (set-new-fonts): "roman" is then Latin Modern (smart_font.cpp)
  set_new_fonts (true);
  init_std_drd ();

  // the document
  url name= url_system (argv[1]);
  string s;
  if (load_string (name, s, false)) {
    cerr << "proof_typeset: cannot read " << name << "\n";
    return 1;
  }
  tree doc  = texmacs_document_to_tree (s);
  tree body = extract (doc, "body");
  tree style= extract (doc, "style");
  tree init = extract (doc, "initial");
  if (!is_tuple (style)) style= tuple (style);
  style= preprocess_style (style, name);

  // the environment: the style, then the initial settings (as in
  // edit_typeset_rep::typeset_preamble and typeset_prepare)
  drd_info drd ("none", std_drd);
  hashmap<string,tree> ref (UNINIT), aux (UNINIT), att (UNINIT);
  edit_env env (drd, name, ref, ref, aux, aux, att, att);
  env->write_default_env ();
  hashmap<string,tree> H= get_style_env (style);
  drd= get_style_drd (style);
  env->patch_env (H);
  drd->set_environment (H);
  env->update ();
  if (is_func (init, COLLECTION))
    for (int i=0; i<N(init); i++)
      if (is_func (init[i], ASSOCIATE, 2) && is_atomic (init[i][0]))
        env->write (init[i][0]->label, init[i][1]);
  env->write (DPI, "600");
  env->write (PAGE_MEDIUM, "paper");
  env->write (PAGE_PRINTED, "true");
  env->write (PAGE_SHOW_HF, "true");
  env->write (PAGE_SCREEN_MARGIN, "false");
  env->write (PAGE_BORDER, "none");
  env->style_init_env ();
  env->update ();
  drd->heuristic_init (H);

  // the pages
  the_et << body;
  body= the_et[N(the_et)-1];
  typesetter ttt= new_typesetter (env, body, path (N(the_et)-1));
  box b= typeset (ttt);
  int pages= N(b[0]);
  double cm= env->as_real_length (string ("1cm"));
  renderer ren= printer (url_system (argv[2]), 600, pages,
                         env->page_real_type, env->page_landscape,
                         env->page_real_width / cm,
                         env->page_real_height / cm);
  if (!ren->is_started ()) {
    cerr << "proof_typeset: cannot write " << argv[2] << "\n";
    return 1;
  }
  for (int i=0; i<pages; i++) {
    rectangles rs;
    b[0]->sx(i)= 0;
    b[0]->sy(i)= 0;
    b[0][i]->redraw (ren, path (0), rs);
    if (i < pages-1) ren->next_page ();
  }
  tm_delete (ren);
  delete_typesetter (ttt);
  cout << "proof_typeset: " << argv[1] << " -> " << pages << " pages\n";
  return 0;
}
