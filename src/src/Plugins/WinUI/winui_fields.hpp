/******************************************************************************
* Live native text fields and selection lists.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_accessory.hpp"
#include <windows.h>
#undef GetCurrentTime
#include <winrt/Microsoft.UI.Xaml.Controls.h>

winrt::Microsoft::UI::Xaml::FrameworkElement
winui_create_field (winui_accessory const& model, std::shared_ptr<winui_accessory> current);
void winui_update_field (winrt::Microsoft::UI::Xaml::FrameworkElement const& element,
                         winui_accessory const& model);
