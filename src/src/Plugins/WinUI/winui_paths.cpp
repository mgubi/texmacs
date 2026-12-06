/******************************************************************************
* Native Windows file names supplied by the shell.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_paths.hpp"
#include "analyze.hpp"

url
winui_system_literal (string name) {
  if (name == "") return url_system (name);
  name= replace (name, "\\", "/");
  url u= url_here ();
  int i= 0;
  if (N(name) >= 2 && is_alpha (name[0]) && name[1] == ':' &&
      (N(name) == 2 || name[2] == '/')) {
    u= url_root ("default") * as_url (tree (name (0, 1)));
    i= 2;
  }
  else if (starts (name, "//")) {
    u= url_root ("default");
    i= 2;
  }
  // Filenames from the shell do not expand $variables or semicolon lists.
  while (i < N(name)) {
    int start= i;
    while (i < N(name) && name[i] != '/') ++i;
    if (i > start) u= u * as_url (tree (name (start, i)));
    ++i;
  }
  return u;
}
