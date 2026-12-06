/******************************************************************************
* XAML controls aligned to the editor's form, panel and scrollbar slots.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_accessory.hpp"
#include "winui_menubar.hpp"
#include <map>
#include <winrt/Microsoft.UI.Xaml.Input.h>

struct winui_accessory_element;
class winui_accessories {
  winrt::Microsoft::UI::Xaml::Controls::Canvas overlay;
  std::shared_ptr<winui_action_context> owner;
  std::map<std::uintptr_t,std::shared_ptr<winui_accessory_element>> elements;
public:
  void attach (winrt::Microsoft::UI::Xaml::Controls::Grid const& root, HWND host,
               winrt::Microsoft::UI::Xaml::Input::PointerEventHandler const& wheel);
  void set (winui_accessory_list items, double top);
  bool active () const;
};
