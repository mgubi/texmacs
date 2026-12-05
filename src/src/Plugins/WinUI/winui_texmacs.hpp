/******************************************************************************
* Restore the Windows HRESULT predicate after including TeXmacs headers.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#undef FAILED
#define FAILED(hr) (((HRESULT) (hr)) < 0)
