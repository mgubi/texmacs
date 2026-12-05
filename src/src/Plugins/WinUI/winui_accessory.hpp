/******************************************************************************
* Live editor controls positioned by the WinUI widget layout.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_toolbar.hpp"
#include <cstdint>
#include <memory>

struct winui_tree_item {
  std::wstring label, tooltip, icon;
  std::function<void(int)> activate;
  std::function<std::vector<winui_tree_item>()> children;
};

struct winui_accessory {
  enum class kind { background, label, image, command, checkbox, horizontal_scroll,
                    vertical_scroll, text, password, combo, list, tabs, tree,
                    horizontal_splitter, vertical_splitter, horizontal_separator, vertical_separator };
  kind type= kind::label;
  std::uintptr_t id= 0;
  std::wstring name, text, field_label;
  double x= 0, y= 0, width= 0, height= 0;
  double clip_left= 0, clip_top= 0, clip_right= 0, clip_bottom= 0;
  double value= 0, maximum= 0, viewport= 0;
  bool enabled= true, focused= false, checked= false, multiple= false;
  bool settings_tabs= false, sidebar= false;
  bool syncing= false;
  bool form_input= false, search_keys= false, spelling= false, completion= false;
  bool editable= false;
  bool bold= false, mini= false, monospace= false, centered= false, secondary= false, custom_color= false;
  std::uint32_t argb= 0;
  std::vector<std::wstring> choices;
  std::vector<winui_toolbar_item> tabs;
  std::shared_ptr<winui_tree_item> tree_root;
  std::vector<int> selection;
  std::function<void(double)> change;
  std::function<void(std::wstring)> edit;
  std::function<void(std::wstring)> key;
  std::function<void(int)> caret;
  std::function<void(std::vector<int>)> select;
  std::function<void(bool)> focus;
  winui_toolbar_item item;
  std::shared_ptr<void> lifetime;
};
using winui_accessory_list= std::vector<winui_accessory>;
