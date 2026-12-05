/******************************************************************************
* Copyright (C) 2026 TeXmacs Upsilon contributors
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. See the file LICENSE for details.
******************************************************************************/

#include "winui_draw.hpp"
#include "winui_texmacs.hpp"

using winrt::com_ptr;

static com_ptr<ID2D1PathGeometry>
make_path (ID2D1Factory* factory, winui_op& op) {
  com_ptr<ID2D1PathGeometry> path;
  com_ptr<ID2D1GeometrySink> sink;
  if (FAILED (factory->CreatePathGeometry (path.put ())) ||
      FAILED (path->Open (sink.put ()))) return {};
  sink->SetFillMode (op.winding ? D2D1_FILL_MODE_WINDING : D2D1_FILL_MODE_ALTERNATE);
  int p= 0;
  auto point_at= [&](int i) {
    return D2D1::Point2F (float (op.pts[i]), float (op.pts[i+1]));
  };
  bool open= false;
  for (int i= 0; i < N (op.cmds); ++i) {
    switch (op.cmds[i]) {
    case 0:
      if (open) sink->EndFigure (D2D1_FIGURE_END_OPEN);
      sink->BeginFigure (point_at (p), op.filled ? D2D1_FIGURE_BEGIN_FILLED :
                                                  D2D1_FIGURE_BEGIN_HOLLOW);
      open= true; p+= 2; break;
    case 1:
      sink->AddLine (point_at (p)); p+= 2; break;
    case 2:
      sink->AddQuadraticBezier (D2D1::QuadraticBezierSegment (
        point_at (p), point_at (p+2)));
      p+= 4; break;
    case 3:
      sink->AddBezier (D2D1::BezierSegment (point_at (p), point_at (p+2),
                                            point_at (p+4)));
      p+= 6; break;
    case 4:
      if (open) sink->EndFigure (D2D1_FIGURE_END_CLOSED);
      open= false; break;
    }
  }
  if (open) sink->EndFigure (D2D1_FIGURE_END_OPEN);
  if (FAILED (sink->Close ())) return {};
  return path;
}

void
winui_draw_ops (ID2D1RenderTarget* target, ID2D1Factory* factory,
                array<winui_op>& ops, bool transparent) {
  target->Clear (transparent ? D2D1::ColorF (0, 0.0f) :
                               D2D1::ColorF (D2D1::ColorF::White));
  com_ptr<ID2D1SolidColorBrush> brush;
  if (FAILED (target->CreateSolidColorBrush (D2D1::ColorF (0),
                                              brush.put ()))) return;
  D2D1::Matrix3x2F device;
  target->GetTransform (&device);
  com_ptr<ID2D1StrokeStyle> stroke;
  pencil_cap last_cap= cap_round;
  pencil_join last_join= join_round;
  float last_miter= 0;
  for (int i= 0; i < N (ops); ++i) {
    winui_op& op= ops[i];
    target->SetTransform (device);
    bool copied= op.copy_clip.left > -1.e9f;
    if (copied) target->PushAxisAlignedClip (op.copy_clip, D2D1_ANTIALIAS_MODE_ALIASED);
    target->SetTransform (op.transform * device);
    target->PushAxisAlignedClip (op.clip, D2D1_ANTIALIAS_MODE_ALIASED);
    brush->SetColor (D2D1::ColorF (op.color & 0xffffff, (op.color >> 24)/255.f));
    D2D1_RECT_F bounds= D2D1::RectF (float (op.x1), float (op.y1),
                                      float (op.x2), float (op.y2));
    com_ptr<ID2D1Bitmap> image;
    com_ptr<ID2D1BitmapBrush> pattern;
    ID2D1Brush* paint= brush.get ();
    if (op.img_w && op.img_h) {
      auto props= D2D1::BitmapProperties (
        D2D1::PixelFormat (DXGI_FORMAT_B8G8R8A8_UNORM,
                           D2D1_ALPHA_MODE_PREMULTIPLIED), 96, 96);
      if (SUCCEEDED (target->CreateBitmap (D2D1::SizeU (op.img_w, op.img_h),
          A (op.img_bgra), 4*op.img_w, props, image.put ())) &&
          op.kind != WINUI_OP_IMAGE &&
          SUCCEEDED (target->CreateBitmapBrush (image.get (), pattern.put ()))) {
        pattern->SetExtendModeX (D2D1_EXTEND_MODE_WRAP);
        pattern->SetExtendModeY (D2D1_EXTEND_MODE_WRAP);
        pattern->SetTransform (D2D1::Matrix3x2F::Translation (
          float (op.tile_x), float (op.tile_y)));
        paint= pattern.get ();
      }
    }
    if (op.kind == WINUI_OP_RECT) target->FillRectangle (bounds, paint);
    else if (op.kind == WINUI_OP_IMAGE) {
      if (image) target->DrawBitmap (image.get (), bounds, 1, op.nearest ?
        D2D1_BITMAP_INTERPOLATION_MODE_NEAREST_NEIGHBOR : D2D1_BITMAP_INTERPOLATION_MODE_LINEAR);
    }
    else {
      auto path= make_path (factory, op);
      if (path) {
        if (op.filled) target->FillGeometry (path.get (), paint);
        else {
          if (!stroke || op.cap != last_cap || op.join != last_join ||
              op.miter_limit != last_miter) {
            stroke= nullptr;
            last_cap= op.cap; last_join= op.join; last_miter= op.miter_limit;
            auto cap= op.cap == cap_round ? D2D1_CAP_STYLE_ROUND :
                      op.cap == cap_flat ? D2D1_CAP_STYLE_FLAT : D2D1_CAP_STYLE_SQUARE;
            auto join= op.join == join_round ? D2D1_LINE_JOIN_ROUND :
                       op.join == join_bevel ? D2D1_LINE_JOIN_BEVEL : D2D1_LINE_JOIN_MITER;
            auto style= D2D1::StrokeStyleProperties (cap, cap, cap, join, last_miter);
            factory->CreateStrokeStyle (style, nullptr, 0, stroke.put ());
          }
          target->DrawGeometry (path.get (), paint, float (op.width), stroke.get ());
        }
      }
    }
    target->PopAxisAlignedClip ();
    if (copied) target->PopAxisAlignedClip ();
  }
  target->SetTransform (device);
}
