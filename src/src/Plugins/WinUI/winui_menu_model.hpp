/******************************************************************************
* Semantic menu data shared by native command surfaces.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "widget.hpp"
#include "promise.hpp"
#include "winui_menu.hpp"
#include "winui_toolbar.hpp"

struct winui_widget_menu {
  enum class kind { list, row, tile, label, action, submenu, heading, separator,
                    spacer, toggle, input, choice, custom };
  kind type;
  string text, shortcut, prefix, icon, tooltip, width;
  widget graphic;
  widget_rep* field= nullptr; // belongs to the original input or enum widget
  array<string> choices;
  bool checked= false, editable= false, artwork= false;
  SI space= 0;
  int style= 0, columns= 0;
  command action;
  promise<widget> submenu;
  explicit winui_widget_menu (kind t): type (t) {}
};

winui_widget_menu& winui_tag (widget w, winui_widget_menu::kind type);
class winui_widget_rep;
winui_widget_menu& winui_tag (winui_widget_rep* w, winui_widget_menu::kind type);
void winui_tag_artwork (widget w, string name);
void winui_tag_action (widget result, widget label, command cmd, string prefix,
                       string shortcut, int style);
void winui_tag_submenu (widget result, widget label, promise<widget> child);
winui_menu winui_native_menu (widget menu, int window_id);
winui_toolbar winui_native_toolbar (widget source, int window_id);
bool winui_set_editor_menu (window owner, widget container, widget menu, bool visible);
bool winui_set_editor_toolbar (window owner, widget container, int row,
                               widget source, bool visible);
