/******************************************************************************
* Copyright (C) 2026 TeXmacs Upsilon contributors
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. See the file LICENSE for details.
******************************************************************************/

#include "winrt_includes.hpp"
#include <shlwapi.h>
#include "winui_offscreen.hpp"
#include "winui_draw.hpp"
#include "picture.hpp"
#include "colors.hpp"
#include "file.hpp"
#include "Windows64/windows64_encoding.hpp"
#include <climits>
#include <algorithm>
#include <vector>
#include "winui_texmacs.hpp"

using winrt::com_ptr;

winui_imaging::winui_imaging ():
  apartment (CoInitializeEx (nullptr, COINIT_MULTITHREADED)) {
  // WIC works in either apartment. A WinUI thread already owns its STA,
  // while a headless converter can run in an MTA without a message window.
  if (SUCCEEDED (apartment) || apartment == RPC_E_CHANGED_MODE)
    CoCreateInstance (CLSID_WICImagingFactory, nullptr, CLSCTX_INPROC_SERVER,
                      IID_PPV_ARGS (factory.put ()));
}

winui_imaging::~winui_imaging () {
  factory= nullptr;
  if (SUCCEEDED (apartment)) CoUninitialize ();
}

bool
winui_copy_pixels (IWICBitmapSource* source, picture dest) {
  int w= dest->get_width (), h= dest->get_height ();
  if (w <= 0 || h <= 0 || w > INT_MAX/4/h) return false;
  com_ptr<IWICBitmapSource> straight;
  if (FAILED (WICConvertBitmapSource (GUID_WICPixelFormat32bppBGRA, source,
                                      straight.put ()))) return false;
  array<unsigned char> pixels (4*w*h);
  if (FAILED (straight->CopyPixels (nullptr, 4*w, N (pixels), A (pixels))))
    return false;
  int ox= dest->get_origin_x (), oy= dest->get_origin_y ();
  for (int j= 0; j < h; ++j) {
    for (int i= 0; i < w; ++i) {
      unsigned char* p= A (pixels) + 4*(j*w+i);
      dest->set_pixel (i-ox, h-1-j-oy, rgb_color (p[2], p[1], p[0], p[3]));
    }
  }
  return true;
}

static com_ptr<IWICBitmap>
draw_bitmap (IWICImagingFactory* wic, array<winui_op>& ops, int w, int h,
             bool transparent, double scale= 1.0) {
  com_ptr<IWICBitmap> bitmap;
  com_ptr<ID2D1Factory> d2d;
  com_ptr<ID2D1RenderTarget> target;
  auto props= D2D1::RenderTargetProperties (D2D1_RENDER_TARGET_TYPE_SOFTWARE,
    D2D1::PixelFormat (DXGI_FORMAT_B8G8R8A8_UNORM,
                       D2D1_ALPHA_MODE_PREMULTIPLIED),
    float (96*scale), float (96*scale));
  if (w <= 0 || h <= 0 || !wic ||
      FAILED (wic->CreateBitmap (w, h, GUID_WICPixelFormat32bppPBGRA,
                                 WICBitmapCacheOnLoad, bitmap.put ())) ||
      FAILED (D2D1CreateFactory (D2D1_FACTORY_TYPE_SINGLE_THREADED, d2d.put ())) ||
      FAILED (d2d->CreateWicBitmapRenderTarget (bitmap.get (), props,
                                                 target.put ()))) return {};
  target->BeginDraw ();
  winui_draw_ops (target.get (), d2d.get (), ops, transparent);
  if (FAILED (target->EndDraw ())) return {};
  return bitmap;
}

bool
winui_render_bgra (array<winui_op>& ops, int w, int h, double scale,
                   unsigned char* pixels) {
  if (w <= 0 || h <= 0 || w > INT_MAX/4/h || scale <= 0 || !pixels)
    return false;
  winui_imaging imaging;
  auto bitmap= draw_bitmap (imaging.factory.get (), ops, w, h, true, scale);
  return bitmap && SUCCEEDED (bitmap->CopyPixels (nullptr, 4*w, 4*w*h, pixels));
}

static bool
encode_stream (IWICImagingFactory* wic, IWICBitmapSource* source,
               IStream* stream, GUID container) {
  com_ptr<IWICBitmapEncoder> enc;
  com_ptr<IWICBitmapFrameEncode> frame;
  UINT w= 0, h= 0;
  WICPixelFormatGUID fmt= GUID_WICPixelFormat32bppBGRA;
  return SUCCEEDED (source->GetSize (&w, &h)) &&
         SUCCEEDED (wic->CreateEncoder (container, nullptr, enc.put ())) &&
         SUCCEEDED (enc->Initialize (stream, WICBitmapEncoderNoCache)) &&
         SUCCEEDED (enc->CreateNewFrame (frame.put (), nullptr)) &&
         SUCCEEDED (frame->Initialize (nullptr)) &&
         SUCCEEDED (frame->SetSize (w, h)) &&
         SUCCEEDED (frame->SetPixelFormat (&fmt)) &&
         SUCCEEDED (frame->WriteSource (source, nullptr)) &&
         SUCCEEDED (frame->Commit ()) && SUCCEEDED (enc->Commit ());
}

bool
winui_encode_png (IWICImagingFactory* wic, IWICBitmapSource* source, IStream* stream) {
  return wic && source && stream && encode_stream (wic, source, stream, GUID_ContainerFormatPng);
}

static bool
encode (IWICImagingFactory* wic, IWICBitmapSource* source, url dest) {
  com_ptr<IStream> stream;
  string ext= suffix (dest);
  GUID container= GUID_ContainerFormatPng;
  if (ext == "jpg" || ext == "jpeg") container= GUID_ContainerFormatJpeg;
  else if (ext == "tif" || ext == "tiff") container= GUID_ContainerFormatTiff;
  else if (ext == "gif") container= GUID_ContainerFormatGif;
  else if (ext == "bmp") container= GUID_ContainerFormatBmp;
  auto path= texmacs_utf8_to_wide (concretize (dest));
  if (path.empty ()) return false;
  GUID id;
  wchar_t token[40];
  if (FAILED (CoCreateGuid (&id)) || !StringFromGUID2 (id,token,40)) return false;
  std::wstring temp= path + L"." + token;
  if (FAILED (SHCreateStreamOnFileEx (temp.c_str (), STGM_WRITE | STGM_SHARE_EXCLUSIVE,
            FILE_ATTRIBUTE_NORMAL, TRUE, nullptr, stream.put ()))) return false;
  bool ok= encode_stream (wic, source, stream.get (), container) &&
           SUCCEEDED (stream->Commit (STGC_DEFAULT));
  stream= nullptr;
  if (ok && MoveFileExW (temp.c_str (),path.c_str (),MOVEFILE_REPLACE_EXISTING)) return true;
  DeleteFileW (temp.c_str ());
  return false;
}

bool
winui_render_png (array<winui_op>& ops, int w, int h, const char* path) {
  winui_imaging imaging;
  auto bitmap= draw_bitmap (imaging.factory.get (), ops, w, h, false);
  return bitmap && path && encode (imaging.factory.get (), bitmap.get (), url_system (path));
}

// Pixels are straight-alpha TeXmacs colors, in bottom-up row order. A new
// picture is transparent, including before anything is drawn into it.
class winui_picture_rep: public picture_rep {
  int w, h, ox, oy;
  array<color> pixels;
public:
  // A save may occur while the painter still owns its retained commands.
  std::vector<array<winui_op>*> painters;
  winui_picture_rep (int w, int h, int ox, int oy):
    w (w), h (h), ox (ox), oy (oy), pixels (w*h) {
    for (int i= 0; i < N (pixels); ++i) pixels[i]= 0;
  }
  picture_kind get_type () override { return picture_native; }
  void* get_handle () override { return this; }
  int get_width () override { return w; }
  int get_height () override { return h; }
  int get_origin_x () override { return ox; }
  int get_origin_y () override { return oy; }
  void set_origin (int x, int y) override { ox= x; oy= y; }
  color internal_get_pixel (int x, int y) override {
    if (x < 0 || x >= w || y < 0 || y >= h) return 0;
    return pixels[y*w+x];
  }
  void internal_set_pixel (int x, int y, color c) override {
    if (x >= 0 && x < w && y >= 0 && y < h) pixels[y*w+x]= c;
  }
};

picture
native_picture (int w, int h, int ox, int oy) {
  if (w < 0 || h < 0 || (h && w > INT_MAX/4/h)) w= h= 0;
  return tm_new<winui_picture_rep> (w, h, ox, oy);
}

picture
as_native_picture (picture p) {
  if (is_nil (p) || p->get_type () == picture_native) return p;
  picture result= native_picture (p->get_width (), p->get_height (),
                                  p->get_origin_x (), p->get_origin_y ());
  result->copy_from (p);
  return result;
}

class winui_picture_renderer_rep: public winui_renderer_rep {
  picture dest;
public:
  winui_picture_renderer_rep (picture p, double zoom):
    winui_renderer_rep (p->get_width (), p->get_height ()), dest (p) {
    set_zoom_factor (zoom);
    ox= p->get_origin_x ()*pixel;
    oy= p->get_origin_y ()*pixel;
    if (auto image= dynamic_cast<winui_picture_rep*> (dest.operator-> ()))
      image->painters.push_back (&ops);
    cx1= 0; cx2= w*pixel; cy1= -h*pixel; cy2= 0;
  }
  ~winui_picture_renderer_rep () {
    if (auto image= dynamic_cast<winui_picture_rep*> (dest.operator-> ())) {
      auto& painters= image->painters;
      painters.erase (std::remove (painters.begin (), painters.end (), &ops), painters.end ());
    }
    winui_imaging imaging;
    auto bitmap= draw_bitmap (imaging.factory.get (), ops, w, h, true);
    if (bitmap) winui_copy_pixels (bitmap.get (), dest);
  }
};

renderer
picture_renderer (picture p, double zoom) {
  return tm_new<winui_picture_renderer_rep> (p, zoom);
}

bool
winui_save_picture (url dest, picture p) {
  int w= p->get_width (), h= p->get_height ();
  if (w <= 0 || h <= 0 || w > INT_MAX/4/h) return false;
  if (auto image= dynamic_cast<winui_picture_rep*> (p.operator-> ())) {
    if (!image->painters.empty ()) {
      winui_imaging imaging;
      auto bitmap= draw_bitmap (imaging.factory.get (), *image->painters.back (), w, h, true);
      return bitmap && encode (imaging.factory.get (), bitmap.get (), dest);
    }
  }
  int ox= p->get_origin_x (), oy= p->get_origin_y ();
  array<unsigned char> bytes (4*w*h);
  for (int j= 0; j < h; ++j)
    for (int i= 0; i < w; ++i) {
      int r, g, b, a;
      get_rgb_color (p->get_pixel (i-ox, h-1-j-oy), r, g, b, a);
      unsigned char* dst= A (bytes) + 4*(j*w+i);
      dst[0]= b; dst[1]= g; dst[2]= r; dst[3]= a;
    }
  winui_imaging imaging;
  com_ptr<IWICBitmap> bitmap;
  return imaging.factory && SUCCEEDED (imaging.factory->CreateBitmapFromMemory (
       w, h, GUID_WICPixelFormat32bppBGRA, 4*w, N (bytes), A (bytes),
       bitmap.put ())) && encode (imaging.factory.get (), bitmap.get (), dest);
}

void
save_picture (url dest, picture p) {
  if (!winui_save_picture (dest, p))
    std_warning << "Could not save picture " << dest << LF;
}
