/******************************************************************************
* Native menu presenter for a grid of mathematical symbols or color swatches.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_menubar.hpp"

winrt::Microsoft::UI::Xaml::Controls::MenuFlyoutItem
winui_palette (winui_menu_item entry, winui_action_owner owner,
               std::function<void()> dismiss);
