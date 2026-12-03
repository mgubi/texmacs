/******************************************************************************
* Copyright (C) 2026 TeXmacs Upsilon contributors
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. See the file LICENSE for details.
******************************************************************************/

#include "winrt_includes.hpp"
#include "winui_pdf.hpp"
#include <future>
#include <map>
#include <tuple>
#include <vector>
#include <d3d11.h>
#include <d2d1_3.h>
#include <wincodec.h>
#include <climits>
#include "winui_offscreen.hpp"
#include "winui_icons.hpp"
#include "winui_toolbar.hpp"
#include "Windows64/windows64_encoding.hpp"
#include "picture.hpp"
#include "colors.hpp"
#include "effect.hpp"
#include "file.hpp"
#include "image_files.hpp"
#include "sys_utils.hpp"
#include "winui_texmacs.hpp"

using winrt::com_ptr;

static bool
raster_size_ok (int w, int h) {
  return w > 0 && h > 0 && w <= INT_MAX/4/h;
}

static com_ptr<ID2D1DeviceContext5>
svg_context () {
  // Decode SVGs on the UI thread. Keep the software device across icon loads.
  static com_ptr<ID2D1DeviceContext5> context;
  if (!context) {
    com_ptr<ID3D11Device> gpu;
    com_ptr<IDXGIDevice> dxgi;
    com_ptr<ID2D1Device> d2d;
    com_ptr<ID2D1DeviceContext> base;
    if (FAILED (D3D11CreateDevice (nullptr, D3D_DRIVER_TYPE_WARP, nullptr,
          D3D11_CREATE_DEVICE_BGRA_SUPPORT, nullptr, 0, D3D11_SDK_VERSION,
          gpu.put (), nullptr, nullptr)) ||
        FAILED (gpu->QueryInterface (IID_PPV_ARGS (dxgi.put ()))) ||
        FAILED (D2D1CreateDevice (dxgi.get (), nullptr, d2d.put ())) ||
        FAILED (d2d->CreateDeviceContext (D2D1_DEVICE_CONTEXT_OPTIONS_NONE,
                                          base.put ()))) return {};
    context= base.try_as<ID2D1DeviceContext5> ();
  }
  return context;
}

static com_ptr<ID2D1SvgDocument>
open_svg (ID2D1DeviceContext5* context, IStream* stream, float& sw, float& sh) {
  com_ptr<ID2D1SvgDocument> svg;
  if (!context || FAILED (context->CreateSvgDocument (stream, D2D1::SizeF (24,24),
                                                       svg.put ()))) return {};
  com_ptr<ID2D1SvgElement> root;
  svg->GetRoot (root.put ());
  D2D1_SVG_VIEWBOX vb {};
  root->GetAttributeValue (L"viewBox", D2D1_SVG_ATTRIBUTE_POD_TYPE_VIEWBOX,
                           &vb, sizeof (vb));
  auto length= [&](wchar_t const* attr, float fallback) {
    D2D1_SVG_LENGTH n {};
    if (root->IsAttributeSpecified (attr, nullptr) &&
        SUCCEEDED (root->GetAttributeValue (attr, D2D1_SVG_ATTRIBUTE_POD_TYPE_LENGTH,
                                             &n, sizeof (n))) &&
        n.units == D2D1_SVG_LENGTH_UNITS_NUMBER && n.value > 0) return n.value;
    return fallback > 0 ? fallback : 24.f;
  };
  sw= length (L"width", vb.width);
  sh= length (L"height", vb.height);
  return svg;
}

static picture
decode_svg (IStream* stream, int w, int h) {
  auto context= svg_context ();
  float sw= 0, sh= 0;
  auto svg= open_svg (context.get (), stream, sw, sh);
  if (!svg) return {};
  if (w <= 0) w= max (1, int (tm_round (sw)));
  if (h <= 0) h= max (1, int (tm_round (sh)));
  if (!raster_size_ok (w, h)) return {};
  svg->SetViewportSize (D2D1::SizeF (sw, sh));
  auto fmt= D2D1::PixelFormat (DXGI_FORMAT_B8G8R8A8_UNORM, D2D1_ALPHA_MODE_PREMULTIPLIED);
  auto options= D2D1::BitmapProperties1 (D2D1_BITMAP_OPTIONS_TARGET, fmt);
  com_ptr<ID2D1Bitmap1> image, readback;
  if (FAILED (context->CreateBitmap (D2D1::SizeU (w,h), nullptr, 0,
                                      &options, image.put ()))) return {};
  options.bitmapOptions= D2D1_BITMAP_OPTIONS_CPU_READ | D2D1_BITMAP_OPTIONS_CANNOT_DRAW;
  if (FAILED (context->CreateBitmap (D2D1::SizeU (w,h), nullptr, 0,
                                      &options, readback.put ()))) return {};
  context->SetTarget (image.get ());
  context->SetTransform (D2D1::Matrix3x2F::Scale (w/sw, h/sh));
  context->BeginDraw ();
  context->Clear (D2D1::ColorF (0, 0.f));
  context->DrawSvgDocument (svg.get ());
  HRESULT hr= context->EndDraw ();
  context->SetTarget (nullptr);
  if (FAILED (hr) || FAILED (readback->CopyFromBitmap (nullptr, image.get (), nullptr)))
    return {};
  D2D1_MAPPED_RECT map {};
  if (FAILED (readback->Map (D2D1_MAP_OPTIONS_READ, &map))) return {};
  picture p= native_picture (w,h,0,0);
  for (int j= 0; j < h; ++j)
    for (int i= 0; i < w; ++i) {
      unsigned char* px= map.bits + size_t (j)*map.pitch + 4*i;
      int a= px[3];
      color c= 0;
      if (a) c= rgb_color (min (255,(255*px[2]+a/2)/a),
                           min (255,(255*px[1]+a/2)/a),
                           min (255,(255*px[0]+a/2)/a), a);
      p->set_pixel (i,h-1-j,c);
    }
  readback->Unmap ();
  return p;
}

// WinRT's asynchronous PDF operations may be waited on in an MTA. Keep
// TeXmacs objects on the caller's thread and pass only the pixels back.
static winui_pdf::bitmap
render_pdf_page (const std::wstring& path, int w, int h) {
  winui_pdf::apartment apartment;
  auto pdf= winui_pdf::open (path);
  auto page= pdf.GetPage (0);
  auto pixels= winui_pdf::render (page, w > 0 ? unsigned (w) : 0,
                                       h > 0 ? unsigned (h) : 0);
  page.Close ();
  return pixels;
}

static picture
decode_image (url u, int w, int h) {
  winui_imaging imaging;
  if (!imaging.factory) return {};
  auto name= texmacs_utf8_to_wide (concretize (u));
  if (suffix (u) == "pdf") {
    try {
      auto pixels= std::async (std::launch::async, render_pdf_page, name, w, h).get ();
      picture p= native_picture (pixels.width, pixels.height, 0, 0);
      for (unsigned j= 0; j < pixels.height; ++j)
        for (unsigned i= 0; i < pixels.width; ++i) {
          auto px= &pixels.bgra[4*(size_t (j)*pixels.width+i)];
          p->set_pixel (i, pixels.height-1-j, rgb_color (px[2], px[1], px[0], px[3]));
        }
      return p;
    }
    catch (const winrt::hresult_error&) { return {}; }
  }
  com_ptr<IWICStream> stream;
  if (FAILED (imaging.factory->CreateStream (stream.put ())) ||
      FAILED (stream->InitializeFromFilename (name.c_str (), GENERIC_READ))) return {};
  if (suffix (u) == "svg") return decode_svg (stream.get (), w, h);
  com_ptr<IWICBitmapDecoder> decoder;
  com_ptr<IWICBitmapFrameDecode> frame;
  UINT sw= 0, sh= 0;
  if (FAILED (imaging.factory->CreateDecoderFromStream (stream.get (), nullptr,
         WICDecodeMetadataCacheOnDemand, decoder.put ())) ||
      FAILED (decoder->GetFrame (0, frame.put ())) ||
      FAILED (frame->GetSize (&sw, &sh)) || sw > INT_MAX || sh > INT_MAX) return {};
  if (w <= 0) w= int (sw);
  if (h <= 0) h= int (sh);
  if (!raster_size_ok (w,h)) return {};
  com_ptr<IWICBitmapScaler> scaler;
  IWICBitmapSource* source= frame.get ();
  if (sw != UINT (w) || sh != UINT (h)) {
    if (FAILED (imaging.factory->CreateBitmapScaler (scaler.put ())) ||
        FAILED (scaler->Initialize (source, w, h, WICBitmapInterpolationModeFant))) return {};
    source= scaler.get ();
  }
  picture p= native_picture (w,h,0,0);
  return winui_copy_pixels (source, p) ? p : picture ();
}

bool
winui_image_size (url u, int& w, int& h, bool points) {
  winui_imaging imaging;
  if (!imaging.factory) return false;
  auto name= texmacs_utf8_to_wide (concretize (u));
  if (suffix (u) == "svg") {
    com_ptr<IWICStream> stream;
    float sw= 0, sh= 0;
    if (FAILED (imaging.factory->CreateStream (stream.put ())) ||
        FAILED (stream->InitializeFromFilename (name.c_str (), GENERIC_READ)) ||
        !open_svg (svg_context ().get (), stream.get (), sw, sh)) return false;
    double scale= points ? 72./96. : 1.;
    w= max (1, int (tm_round (sw*scale)));
    h= max (1, int (tm_round (sh*scale)));
    return true;
  }
  com_ptr<IWICBitmapDecoder> decoder;
  com_ptr<IWICBitmapFrameDecode> frame;
  UINT pw= 0, ph= 0;
  if (FAILED (imaging.factory->CreateDecoderFromFilename (
        name.c_str (), nullptr, GENERIC_READ, WICDecodeMetadataCacheOnDemand,
        decoder.put ())) || FAILED (decoder->GetFrame (0, frame.put ())) ||
      FAILED (frame->GetSize (&pw, &ph)) || pw == 0 || ph == 0) return false;
  double xdpi= 96, ydpi= 96;
  if (points) frame->GetResolution (&xdpi, &ydpi);
  w= points ? max (1, int (tm_round (pw * 72.0 / (xdpi > 0 ? xdpi : 96)))) : int (pw);
  h= points ? max (1, int (tm_round (ph * 72.0 / (ydpi > 0 ? ydpi : 96)))) : int (ph);
  return true;
}

picture
load_picture (url u, int w, int h, tree eff, int pixel) {
  picture p= decode_image (u, w, h);
  if (is_nil (p) && suffix (u) != "png") {
    url png= url_temp (".png");
    image_to_png (u, png, w, h);
    p= decode_image (png, w, h);
    remove (png);
  }
  if (is_nil (p)) return raster_size_ok (w,h) ? error_picture (w,h) : error_picture (16,16);
  if (eff != "") {
    array<picture> sources;
    sources << p;
    p= build_effect (eff)->apply (sources, pixel);
  }
  return p;
}

bool
winui_image_to_png (url u, url dest, int w, int h) {
  picture p= decode_image (u, w, h);
  return !is_nil (p) && winui_save_picture (dest, p);
}

picture raw_load_xpm (url name);

static array<url>
icon_candidates (url name, bool dark) {
  url root= url ("$TEXMACS_PIXMAP_PATH");
  url base= unglue (name, N (suffix (name))+1);
  url svg= glue (base, ".svg"), png= glue (base, ".png");
  array<url> candidates;
  auto themed= [&](url file) {
    if (dark) candidates << (root * "dark" * file);
    candidates << (root * "light" * file) << (root * file);
  };
  if (suffix (name) != "xpm") themed (name);
  themed (svg);
  themed (png);
  candidates << (root * name);
  return candidates;
}

static url
icon_variant (url name, url source, int factor, bool dark) {
  url base= unglue (name, N (suffix (name))+1);
  url variant= glue (base, factor == 2 ? "_x2.png" : "_x4.png");
  url root= url ("$TEXMACS_PIXMAP_PATH");
  url candidates= (root * "light" * variant) | (root * variant);
  if (dark) candidates= (root * "dark" * variant) | candidates;
  if (!is_none (source)) candidates= (head (source) * tail (variant)) | candidates;
  return resolve (candidates, "fr");
}

static picture
load_icon (url name, bool dark) {
  array<url> candidates= icon_candidates (name, dark);
  for (int i= 0; i < N (candidates); ++i) {
    url u= resolve (candidates[i], "fr");
    if (is_none (u)) continue;
    if (suffix (u) == "xpm") return raw_load_xpm (u);
    picture pict= decode_image (u, 0, 0);
    if (!is_nil (pict)) return pict;
  }
  // A few bundled icons ship only at double and quadruple resolution.
  for (int factor: {2,4}) {
    url u= icon_variant (name, url_none (), factor, dark);
    int w, h;
    if (is_none (u) || !winui_image_size (u, w, h, false)) continue;
    picture p= decode_image (u, max (1, w/factor), max (1, h/factor));
    if (!is_nil (p)) return p;
  }
  return raw_load_xpm (url ("TeXmacs.xpm"));
}

picture
winui_load_xpm (url name) { return load_icon (name, false); }

static picture
icon_pixels (url name, picture logical, int w, int h, bool dark) {
  int lw= logical->get_width (), lh= logical->get_height ();
  if (w == lw && h == lh) return logical;
  // load_xpm caches each icon set separately. Its picture ID lets two
  // windows on different monitors share exactly the samples they need.
  using key_type= std::tuple<unsigned long long,int,int>;
  static std::map<key_type,picture> cache;
  key_type key (logical->get_unique_id (), w, h);
  auto found= cache.find (key);
  if (found != cache.end ()) return found->second;
  picture sample;
  url raster_source= url_none ();
  array<url> candidates= icon_candidates (name, dark);
  for (int i= 0; i < N (candidates) && is_nil (sample); ++i) {
    url src= resolve (candidates[i], "fr");
    if (is_none (src)) continue;
    if (suffix (src) == "svg") sample= decode_image (src, w, h);
    else { raster_source= src; break; }
  }
  if (is_nil (sample)) {
    bool large= w > 2*lw || h > 2*lh;
    int factors[]= {large ? 4 : 2, large ? 2 : 4};
    for (int factor: factors) {
      url image= icon_variant (name, raster_source, factor, dark);
      if (!is_none (image)) sample= decode_image (image, w, h);
      if (!is_nil (sample)) break;
    }
  }
  if (is_nil (sample)) sample= logical;
  cache.emplace (key, sample);
  return sample;
}

picture
winui_icon_pixels (url name, picture logical, int w, int h) {
  return icon_pixels (name, logical, w, h, false);
}

winui_toolbar_bitmap
winui_toolbar_icon (std::wstring const& icon, unsigned dpi, bool dark) {
  if (icon.empty ()) return {};
  static string path;
  static std::map<std::pair<std::wstring,bool>,picture> bases;
  string current= get_env ("TEXMACS_PIXMAP_PATH");
  if (current != path) { bases.clear (); path= current; }
  auto key= std::make_pair (icon, dark);
  url name= url_system_literal (texmacs_wide_to_utf8 (icon));
  auto base= bases.find (key);
  if (base == bases.end ()) base= bases.emplace (key, load_icon (name, dark)).first;
  if (is_nil (base->second)) return {};
  winui_toolbar_bitmap result;
  result.dip_width= base->second->get_width ();
  result.dip_height= base->second->get_height ();
  double scale= (dpi ? dpi : 96)/96.0;
  if (result.dip_width*scale >= INT_MAX || result.dip_height*scale >= INT_MAX)
    return {};
  int w= max (1, int (result.dip_width*scale+0.5));
  int h= max (1, int (result.dip_height*scale+0.5));
  if (!raster_size_ok (w,h)) return {};
  picture pic= icon_pixels (name, base->second, w, h, dark);
  int sw= pic->get_width (), sh= pic->get_height ();
  result.width= w; result.height= h;
  result.bgra.resize (size_t (w)*h*4);
  for (int y= 0; y < h; ++y)
    for (int x= 0; x < w; ++x) {
      int sx= int ((int64_t (x)*sw)/w)-pic->get_origin_x ();
      int sy= sh-1-int ((int64_t (y)*sh)/h)-pic->get_origin_y ();
      int r, g, b, a;
      get_rgb_color (pic->get_pixel (sx,sy), r,g,b,a);
      auto dst= &result.bgra[4*(y*w+x)];
      dst[0]= (b*a+127)/255; dst[1]= (g*a+127)/255;
      dst[2]= (r*a+127)/255; dst[3]= a;
    }
  return result;
}
