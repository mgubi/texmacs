/******************************************************************************
* A WinUI 3 XAML island displaying a TeXmacs Direct2D page.
* Copyright (C) 2026 TeXmacs Upsilon contributors
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#pragma once

#include <windows.h>
#include <memory>
#include "winui_menu.hpp"
#include "winui_toolbar.hpp"
#include "winui_prompt.hpp"
#include "winui_accessory.hpp"

template<class T> class array;
struct winui_op;

class winui_surface {
  struct state;
  std::unique_ptr<state> view;
public:
  enum class theme { system, light, dark };
  static constexpr UINT chrome_size_changed= WM_APP + 1;
  winui_surface ();
  ~winui_surface ();
  void attach (HWND parent, theme preference);
  void resize (int width, int height);
  bool set_menu (winui_menu items);
  bool set_toolbar (int row, winui_toolbar items);
  bool show_context_menu (winui_menu items, int x, int y);
  bool show_prompt (winui_prompt request);
  void show_progress (std::wstring const& message);
  void show_tooltip (std::wstring const& message);
  int menu_pixels () const;
  int chrome_pixels () const;
  bool menu_open () const;
  bool context_menu_owns_focus () const;
  bool focus_menu ();
  bool draw (array<winui_op>& ops, double scale);
  void set_accessories (winui_accessory_list controls);
  bool accessory_active () const;
  void close ();
  static bool pretranslate (const MSG& message, bool editor_context);
  static void shutdown ();
};
