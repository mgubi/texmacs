/******************************************************************************
* Windows and C++/WinRT headers must precede TeXmacs' FAILED macro.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include <windows.h>
#include <unknwn.h>
#include <winrt/base.h>
// TeXmacs uses MENU_EVENT for its GUI event category.
#undef MENU_EVENT
