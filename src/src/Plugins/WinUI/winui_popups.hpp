/******************************************************************************
* XAML editor context menus, dialogs and transient status.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_menubar.hpp"
#include "winui_prompt.hpp"

class winui_popups {
  struct state;
  std::shared_ptr<state> view;
public:
  winui_popups (HWND hwnd, winrt::Microsoft::UI::Xaml::Controls::Grid const& root);
  ~winui_popups ();
  bool menu (winui_menu items, int x, int y);
  bool prompt (winui_prompt request);
  void tooltip (std::wstring const& text);
  void progress (std::wstring const& text);
  bool active () const;
  static bool route_closing_shortcut (const MSG& msg);
  bool owns_context_focus () const;
};
