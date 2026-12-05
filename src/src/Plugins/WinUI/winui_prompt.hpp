/******************************************************************************
* Window-local prompts presented by the WinUI island.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once
#include <functional>
#include <string>
#include <vector>

struct winui_prompt {
  enum class kind { message, question, color };
  kind type;
  std::wstring title, text, primary, secondary, close;
  std::vector<std::wstring> choices;
  unsigned rgba= 0x000000ff;
  struct preset { std::wstring name; bool color; unsigned rgba; std::wstring image_path; };
  std::vector<preset> presets;
  std::function<void(unsigned)> select;
  std::function<void(std::wstring)> answer;
  std::function<void()> cancel;
};
