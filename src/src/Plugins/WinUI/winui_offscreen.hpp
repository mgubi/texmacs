/******************************************************************************
* Copyright (C) 2026 TeXmacs Upsilon contributors
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. See the file LICENSE for details.
******************************************************************************/

#ifndef WINUI_OFFSCREEN_HPP
#define WINUI_OFFSCREEN_HPP

#include "winrt_includes.hpp"
#include <wincodec.h>
#include "winui_renderer.hpp"

struct winui_imaging {
  HRESULT apartment;
  winrt::com_ptr<IWICImagingFactory> factory;
  winui_imaging ();
  ~winui_imaging ();
};

bool winui_copy_pixels (IWICBitmapSource* source, picture dest);
bool winui_encode_png (IWICImagingFactory* wic, IWICBitmapSource* source,
                       IStream* stream);
bool winui_render_png (array<winui_op>& ops, int w, int h, const char* path);
bool winui_render_bgra (array<winui_op>& ops, int w, int h, double scale,
                        unsigned char* pixels);

#endif
