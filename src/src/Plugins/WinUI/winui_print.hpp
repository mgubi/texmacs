/******************************************************************************
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include <windows.h>
#include <string>

// Returns 1 on success, 0 on cancellation and -1 on failure.
int winui_print_dialog (HWND owner, std::wstring const& file,
                        std::wstring const& title);
