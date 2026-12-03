/******************************************************************************
* Copyright (C) 2026 TeXmacs Upsilon contributors
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. See the file LICENSE for details.
******************************************************************************/

#ifndef WINUI_DRAW_HPP
#define WINUI_DRAW_HPP

#include "winui_renderer.hpp"

void winui_draw_ops (ID2D1RenderTarget* target, ID2D1Factory* factory,
                     array<winui_op>& ops, bool transparent= false);

#endif
