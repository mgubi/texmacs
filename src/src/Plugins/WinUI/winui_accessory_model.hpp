/******************************************************************************
* Native form and status controls from the visible widget tree.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winui_accessory.hpp"
#include "widget.hpp"
class winui_window_rep;
class string;
winui_accessory_list winui_collect_accessories (winui_window_rep& window);
std::wstring winui_control_text (string value);
winui_toolbar_item winui_control_caption (widget child);
void winui_canvas_scrollbars (widget canvas, winui_accessory_list& list,
                              SI clip_x1, SI clip_y1, SI clip_x2, SI clip_y2);
