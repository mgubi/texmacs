/******************************************************************************
* Geometry, scrolling and native controls for TeXmacs widget layouts.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_widget.hpp"
#include "winui_accessory.hpp"

SI winui_length (string specification, SI reference, int style= 0);
winui_frame winui_intersection (winui_frame a, winui_frame b);
winui_frame winui_content_frame (winui_widget_rep* node);
winui_frame winui_tab_strip (winui_widget_rep* node, bool& sidebar);
widget winui_section_tabs (widget header);
using winui_place_control= std::function<void (winui_accessory,winui_frame,std::uintptr_t)>;
void winui_layout_controls (widget w, const winui_place_control& place);
bool winui_scroll_at (widget root, SI x, SI y, SI dx, SI dy);
