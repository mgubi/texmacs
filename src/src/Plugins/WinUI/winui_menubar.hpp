/******************************************************************************
* WinUI menu controls for an editor window.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_menu.hpp"
#include <memory>
#include <windows.h>
#undef GetCurrentTime
#include <winrt/Microsoft.UI.Xaml.Controls.h>

struct winui_menu_context;

// A control can be detached while a command is queued on the dispatcher.
struct winui_action_context {
  HWND host;
  std::function<void()> dismiss;
};
using winui_action_owner= std::weak_ptr<winui_action_context>;
bool winui_owns_foreground (HWND host);
bool winui_owns_popup_site (HWND host, HWND target);
void winui_focus_editor (HWND host);
void winui_queue_action (winui_action_owner, std::function<void()>);
void winui_activate_tool (winui_action_owner, winui_menu_item const&,
                          winrt::Microsoft::UI::Xaml::FrameworkElement const&);
winrt::Microsoft::UI::Xaml::Controls::MenuFlyout
winui_command_flyout (winui_action_owner, std::function<winui_menu()>,
                      std::function<void(bool)> on_open);

class winui_menubar {
  std::shared_ptr<winui_menu_context> context;
public:
  winrt::Microsoft::UI::Xaml::Controls::MenuBar control {nullptr};
  explicit winui_menubar (HWND hwnd);
  bool set (winui_menu items);
  void resize (double available);
  bool is_open () const;
  bool focus ();
};
