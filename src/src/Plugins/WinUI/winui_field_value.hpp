/******************************************************************************
* Encoding at the boundary between native text fields and TeXmacs.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include "converter.hpp"
#include "wencoding.hpp"
#include "Windows64/windows64_encoding.hpp"

inline std::wstring winui_field_value (string value) {
  bool utf8= looks_utf8 (value) && !looks_ascii (value) && !looks_universal (value);
  return texmacs_utf8_to_wide (utf8 ? value : cork_to_utf8 (value));
}

inline string winui_field_string (std::wstring const& value) {
  return utf8_to_cork (texmacs_wide_to_utf8 (value));
}
