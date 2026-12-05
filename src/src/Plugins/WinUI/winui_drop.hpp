/******************************************************************************
* Windows Explorer file drops.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "winrt_includes.hpp"
#include <shellapi.h>

class winui_window_rep;
void winui_handle_drop (winui_window_rep* win, HDROP drop);
