/******************************************************************************
* Editor menu items consumed by the WinUI MenuBar.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include <functional>
#include <string>
#include <vector>

struct winui_toolbar_bitmap {
  int width= 0, height= 0;
  double dip_width= 0, dip_height= 0;
  std::vector<unsigned char> bgra; // premultiplied, top down
};

struct winui_menu_item {
  enum class kind { command, submenu, separator, heading, fallback, palette };
  kind type= kind::command;
  std::wstring label, shortcut;
  std::wstring icon, tooltip, preview_key;
  std::function<winui_toolbar_bitmap(unsigned,bool)> render_icon;
  int columns= 0;
  std::vector<winui_menu_item> cells;
  bool enabled= true, checkable= false, checked= false;
  std::function<void()> invoke;
  std::function<std::vector<winui_menu_item>()> children;
  std::function<void(int, int)> fallback; // physical screen coordinates
};

using winui_menu= std::vector<winui_menu_item>;
std::wstring winui_menu_overflow_name ();
