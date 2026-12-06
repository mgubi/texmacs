/******************************************************************************
* Editor toolbar rows presented by the native WinUI command bars.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_menu.hpp"

struct winui_toolbar_item: winui_menu_item {
  enum class control { normal, input, choice, spacer };
  control presentation= control::normal;
  std::wstring value;
  std::vector<std::wstring> choices;
  std::function<void(std::wstring)> commit;
  std::function<void()> cancel;
  bool editable= false;
  double width= 0;
};

using winui_toolbar= std::vector<winui_toolbar_item>;

winui_toolbar_bitmap winui_toolbar_icon (std::wstring const& icon, unsigned dpi, bool dark= false);
