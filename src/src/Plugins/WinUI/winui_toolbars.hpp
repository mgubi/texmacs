/******************************************************************************
* Native editor command bars and their dynamic overflow menus.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_menubar.hpp"
#include "winui_toolbar.hpp"
#include <array>

struct winui_toolbar_row;
winrt::Microsoft::UI::Xaml::Controls::IconElement
winui_toolbar_image (winui_menu_item const&, unsigned dpi, bool dark);

class winui_toolbars {
  HWND host;
  std::array<std::shared_ptr<winui_toolbar_row>,4> rows;
  double width= 0;
public:
  winrt::Microsoft::UI::Xaml::Controls::StackPanel panel;
  explicit winui_toolbars (HWND hwnd);
  bool set (int index, winui_toolbar items);
  int height () const;
  bool active () const;
  void resize (double client_width);
  void refresh_images ();
};
