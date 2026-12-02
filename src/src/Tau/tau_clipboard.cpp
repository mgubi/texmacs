
/******************************************************************************
* MODULE     : tau_clipboard.cpp
* DESCRIPTION: The selections of the core of Tau
* COPYRIGHT  : (C) 2026  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
*******************************************************************************
* What is copied is kept here as a tree, and its text is given to the page
* for the clipboard of the browser. The browser gives its clipboard only
* when the user pastes: the page sends the text then, and it replaces what
* is kept here unless it is the text which came from here.
******************************************************************************/

#include "Tau/tau_core.hpp"
#include "gui.hpp"

static hashmap<string,tree>   selection_trees ("none");
static hashmap<string,string> selection_strings ("");
static string                 copied_text;  // what the page was given

static string
without_returns (string s) {
  string r;
  for (int i=0; i<N(s); i++)
    if (s[i] != '\r') r << s[i];
  return r;
}

bool
set_selection (string cb, tree t,
               string s, string sv, string sh, string format) {
  (void) sh; (void) format;
  selection_trees (cb)= copy (t);
  selection_strings (cb)= s;
  if (cb == "primary") {
    copied_text= without_returns (sv);
    string u= "\"";
    for (int i=0; i<N(sv); i++) {
      unsigned char c= (unsigned char) sv[i];
      if (c == '"' || c == '\\') u << '\\' << sv[i];
      else if (c == '\n') u << "\\n";
      else if (c == '\t') u << "\\t";
      else if (c < 32) continue;
      else u << sv[i];
    }
    tau_post_json ("clipboard", "", "{\"text\":" * u * "\"}");
  }
  return true;
}

bool
get_selection (string cb, tree& t, string& s, string format) {
  (void) format;
  // (nothing there is the tree "none", as in the other ports)
  t= "none"; s= "";
  if (!selection_trees->contains (cb)) return false;
  t= copy (selection_trees [cb]);
  s= selection_strings [cb];
  return true;
}

void
clear_selection (string cb) {
  selection_trees->reset (cb);
  selection_strings->reset (cb);
}

void
tau_paste_text (string text, string html) {
  // as the other interfaces read the clipboard of the system: HTML when
  // there is some, else text
  text= without_returns (text);
  // (nothing from the page: what is kept here is pasted)
  if (N(text) == 0 && N(html) == 0) return;
  if (text == copied_text && selection_trees->contains ("primary")) return;
  string s= as_string (call ("tau-paste-convert", text, html));
  selection_trees ("primary")= tuple ("extern", s);
  selection_strings ("primary")= s;
  copied_text= text;
}

