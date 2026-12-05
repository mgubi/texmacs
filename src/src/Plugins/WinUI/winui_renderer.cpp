/******************************************************************************
* Copyright (C) 2026 TeXmacs Upsilon contributors
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. See the file LICENSE for details.
******************************************************************************/

#include "winui_renderer.hpp"
#include "winui_icons.hpp"
#include "bitmap_font.hpp"
#include "Freetype/tt_face.hpp"
#include "frame.hpp"
#include "picture.hpp"
#include <cmath>
#include <climits>

winui_renderer_rep::winui_renderer_rep (int w, int h):
  basic_renderer_rep (true, 1, w, h) {
  set_clipping (0, -h * PIXEL, w * PIXEL, 0);
}

void
winui_renderer_rep::reset () {
  ops= array<winui_op> ();
  transforms= array<D2D1::Matrix3x2F> ();
}

void
winui_renderer_rep::append (winui_op& op, color c, bool use_pen) {
  if (cx1 >= cx2 || cy1 >= cy2) return;
  int r, g, b, a;
  get_rgb (c, r, g, b, a);
  if (get_reverse_colors ()) reverse (r,g,b);
  if (use_pen && op.kind != WINUI_OP_IMAGE && pen->get_type () == pencil_brush)
    prepare_pattern (op);
  if (op.kind != WINUI_OP_IMAGE && !op.img_w && a == 0) return;
  op.color= (unsigned (a) << 24) | (r << 16) | (g << 8) | b;
  op.width= max (1.0, double (pen->get_width ()) / pixel);
  if (!op.filled) {
    op.cap= pen->get_cap (); op.join= pen->get_join ();
    op.miter_limit= float (pen->get_miter_lim ());
  }
  op.clip= D2D1::RectF (float (cx1) / pixel, -float (cy2) / pixel,
                        float (cx2) / pixel, -float (cy1) / pixel);
  if (N (transforms)) op.transform= transforms[N (transforms)-1];
  ops << op;
}

void
winui_renderer_rep::set_transformation (frame fr) {
  frame cv= scaling (point (pixel, -pixel), point (-ox, -oy));
  frame tr= invert (cv) * fr * cv;
  point o= tr (point (0.0, 0.0));
  point u= tr (point (1.0, 0.0)) - o, v= tr (point (0.0, 1.0)) - o;
  D2D1::Matrix3x2F m {float (u[0]), float (u[1]), float (v[0]), float (v[1]),
                      float (o[0]), float (o[1])};
  if (N (transforms)) m= m * transforms[N (transforms)-1];
  transforms << m;
  SI x1, y1, x2, y2;
  get_clipping (x1, y1, x2, y2);
  rectangle clip_box= fr [rectangle (x1, y1, x2, y2)];
  clip (clip_box->x1, clip_box->y1, clip_box->x2, clip_box->y2);
}

void
winui_renderer_rep::reset_transformation () {
  if (!N (transforms)) return;
  unclip ();
  transforms->resize (N (transforms)-1);
}

void
winui_renderer_rep::rect (SI x1, SI y1, SI x2, SI y2, color c, bool use_pen) {
  if (x2 <= x1 || y2 <= y1) return;
  winui_op op;
  op.kind= WINUI_OP_RECT;
  op.x1= dx (x1); op.y1= dy (y2);
  op.x2= dx (x2); op.y2= dy (y1);
  append (op, c, use_pen);
}

void
winui_renderer_rep::clear_device (SI x1, SI y1, SI x2, SI y2) {
  clear (x1, y1, x2, y2);
}

void
winui_renderer_rep::new_shadow (renderer& ren) {
  if (!ren) ren= tm_new<winui_renderer_rep> (w, h);
}

void
winui_renderer_rep::delete_shadow (renderer& ren) {
  if (ren) delete_renderer (ren);
  ren= nullptr;
}

void
winui_renderer_rep::get_shadow (renderer ren, SI x1, SI y1, SI x2, SI y2) {
  auto shadow= static_cast<winui_renderer> (ren);
  shadow->w= w; shadow->h= h;
  shadow->dpi_scale= dpi_scale;
  shadow->ox= ox; shadow->oy= oy;
  shadow->zoomf= zoomf; shadow->shrinkf= shrinkf;
  shadow->pixel= pixel; shadow->retina_pixel= retina_pixel;
  shadow->thicken= thicken; shadow->brushpx= brushpx;
  shadow->pen= pen; shadow->fg_brush= fg_brush; shadow->bg_brush= bg_brush;
  shadow->master= this;
  shadow->transforms= copy (transforms);
  shadow->set_clipping (x1,y1,x2,y2);
  shadow->extra_clipping (cx1-ox,cy1-oy,cx2-ox,cy2-oy);
  // The first shadow is the editor's double-buffer proxy. A shadow of the
  // proxy is the retained background while editing graphics (edit_repaint).
  shadow->ops= master ? copy (ops) : ops;
}

void
winui_renderer_rep::put_shadow (renderer ren, SI x1, SI y1, SI x2, SI y2) {
  auto src= static_cast<winui_renderer> (ren);
  if (ops.operator-> () == src->ops.operator-> ()) return;
  auto l= (float) dx (max (x1, cx1-ox)), r= (float) dx (min (x2,cx2-ox));
  auto t= (float) dy (min (y2, cy2-oy)), b= (float) dy (max (y1,cy1-oy));
  if (l >= r || t >= b) return;
  for (int i= 0; i < N (src->ops); ++i) {
    winui_op op= src->ops[i];
    op.copy_clip= D2D1::RectF (max (l, op.copy_clip.left), max (t, op.copy_clip.top),
                                min (r, op.copy_clip.right), min (b, op.copy_clip.bottom));
    if (op.copy_clip.left < op.copy_clip.right && op.copy_clip.top < op.copy_clip.bottom)
      ops << op;
  }
}

void
winui_renderer_rep::clear (SI x1, SI y1, SI x2, SI y2) {
  rect (x1, y1, x2, y2, bg_brush->get_color (), false);
}

void
winui_renderer_rep::fill (SI x1, SI y1, SI x2, SI y2) {
  rect (x1, y1, x2, y2, pen->get_color (), true);
}

void
winui_renderer_rep::line (SI x1, SI y1, SI x2, SI y2) {
  winui_op op;
  op.filled= false;
  op.cmds << 0 << 1;
  op.pts << dx (x1) << dy (y1) << dx (x2) << dy (y2);
  append (op, pen->get_color ());
}

void
winui_renderer_rep::lines (array<SI> x, array<SI> y) {
  if (N (x) < 2 || N (x) != N (y)) return;
  winui_op op;
  op.filled= false;
  for (int i= 0; i < N (x); ++i) {
    op.cmds << (i == 0 ? 0 : 1);
    op.pts << dx (x[i]) << dy (y[i]);
  }
  append (op, pen->get_color ());
}

void
winui_renderer_rep::polygon (array<SI> x, array<SI> y, bool convex) {
  if (N (x) < 3 || N (x) != N (y)) return;
  winui_op op;
  op.winding= !convex;
  for (int i= 0; i < N (x); ++i) {
    op.cmds << (i == 0 ? 0 : 1);
    op.pts << dx (x[i]) << dy (y[i]);
  }
  op.cmds << 4;
  append (op, pen->get_color ());
}

void
winui_renderer_rep::rounded_rectangle (SI x1, SI y1, SI x2, SI y2,
                                       SI tl, SI tr, SI br, SI bl, bool filled) {
  if (x2 <= x1 || y2 <= y1) return;
  double l= dx (x1), r= dx (x2), t= dy (y2), b= dy (y1);
  double limit= min (r-l, b-t) / 2;
  auto radius= [&](SI n) { return max (0.0, min (limit, double (n) / pixel)); };
  double a= radius (tl), c= radius (tr), d= radius (br), e= radius (bl);
  // The four quarter-circle arcs are cubic Beziers.
  const double k= 1.0 - 0.5522847498307936;
  winui_op op;
  op.filled= filled;
  op.cmds << 0 << 1 << 3 << 1 << 3 << 1 << 3 << 1 << 3 << 4;
  op.pts << l+a << t << r-c << t
         << r-k*c << t << r << t+k*c << r << t+c
         << r << b-d << r << b-k*d << r-k*d << b << r-d << b
         << l+e << b << l+k*e << b << l << b-k*e << l << b-e
         << l << t+a << l << t+k*a << l+k*a << t << l+a << t;
  append (op, pen->get_color ());
}

void
winui_renderer_rep::ellipse (SI x1, SI y1, SI x2, SI y2, int alpha, int delta,
                             bool filled) {
  if (x1 >= x2 || y1 >= y2 || delta == 0) return;
  const double radians= 3.14159265358979323846 / (180.0 * 64);
  double rx= (dx (x2)-dx (x1))/2, ry= (dy (y1)-dy (y2))/2;
  double cx= dx (x1)+rx, cy= dy (y2)+ry, a= alpha * radians;
  delta= max (-360*64, min (360*64, delta));
  int count= (std::abs (delta) + 90*64-1) / (90*64);
  double step= delta * radians / count, k= 4.0/3.0 * std::tan (step/4);
  winui_op op;
  op.filled= filled;
  op.cmds << 0;
  op.pts << cx + rx*std::cos (a) << cy - ry*std::sin (a);
  for (int i= 0; i < count; ++i) {
    double end= a+step, x= cx + rx*std::cos (end), y= cy - ry*std::sin (end);
    op.cmds << 3;
    op.pts << cx + rx*(std::cos (a)-k*std::sin (a))
           << cy - ry*(std::sin (a)+k*std::cos (a))
           << x + k*rx*std::sin (end) << y + k*ry*std::cos (end)
           << x << y;
    a= end;
  }
  if (filled || std::abs (delta) == 360*64) op.cmds << 4;
  append (op, pen->get_color ());
}

void
winui_renderer_rep::arc (SI x1, SI y1, SI x2, SI y2, int a, int d) {
  ellipse (x1, y1, x2, y2, a, d, false);
}

void
winui_renderer_rep::fill_arc (SI x1, SI y1, SI x2, SI y2, int a, int d) {
  ellipse (x1, y1, x2, y2, a, d, true);
}

static void
store_pixel (unsigned char* dst, int r, int g, int b, int a) {
  dst[0]= (b*a + 127)/255; dst[1]= (g*a + 127)/255;
  dst[2]= (r*a + 127)/255; dst[3]= a;
}

void
winui_renderer_rep::draw (int c, font_glyphs fn, SI x, SI y) {
  winui_op op;
  if (tt_glyph_outline (fn, c, op.cmds, op.pts)) {
    double scale= 1.0 / std_shrinkf;
    for (int i= 0; i+1 < N (op.pts); i+=2) {
      op.pts[i]= dx (x) + op.pts[i]*scale;
      op.pts[i+1]= dy (y) - op.pts[i+1]*scale;
    }
  }
  else {
    glyph source= fn->get (c);
    if (is_nil (source)) return;
    SI xo, yo;
    glyph gl= shrink (source, std_shrinkf, std_shrinkf, xo, yo, pixel_ratio);
    if (is_nil (gl) || gl->width <= 0 || gl->height <= 0) return;
    op.kind= WINUI_OP_IMAGE;
    op.img_w= gl->width; op.img_h= gl->height;
    if (op.img_w > INT_MAX / 4 / op.img_h) return;
    op.x1= dx (x - xo*std_shrinkf); op.y1= dy (y + yo*std_shrinkf);
    op.x2= op.x1 + op.img_w; op.y2= op.y1 + op.img_h;
    op.img_bgra= array<unsigned char> (4*op.img_w*op.img_h);
    int r, g, b, a;
    get_rgb (pen->get_color (), r, g, b, a);
    if (get_reverse_colors ()) reverse (r,g,b);
    int levels= min (64, std_shrinkf*std_shrinkf);
    for (int j= 0; j < op.img_h; ++j)
      for (int i= 0; i < op.img_w; ++i)
        store_pixel (&op.img_bgra[4*(j*op.img_w+i)], r, g, b,
                     a*gl->get_x (i,j)/levels);
  }
  append (op, pen->get_color ());
}

bool
winui_renderer_rep::set_bitmap (winui_op& op, picture pic, int alpha) {
  if (is_nil (pic) || alpha <= 0) return false;
  op.img_w= pic->get_width (); op.img_h= pic->get_height ();
  if (op.img_w <= 0 || op.img_h <= 0 || op.img_w > INT_MAX/4/op.img_h) {
    op.img_w= op.img_h= 0;
    return false;
  }
  int pox= pic->get_origin_x (), poy= pic->get_origin_y ();
  op.img_bgra= array<unsigned char> (4*op.img_w*op.img_h);
  for (int j= 0; j < op.img_h; ++j)
    for (int i= 0; i < op.img_w; ++i) {
      int r, g, b, a;
      get_rgb (pic->get_pixel (i-pox, op.img_h-1-j-poy), r, g, b, a);
      store_pixel (&op.img_bgra[4*(j*op.img_w+i)], r, g, b,
                   a*min (255, alpha)/255);
    }
  return true;
}

void
winui_renderer_rep::prepare_pattern (winui_op& op) {
  brush br= pen->get_brush ();
  SI px= brushpx > 0 ? brushpx : pixel;
  if (tile_pixel != px || is_nil (tile_brush) || tile_brush != br) {
    tile_brush= br; tile_pixel= px; tile= winui_op ();
    url u;
    SI w, h;
    tree eff;
    get_pattern_data (u, w, h, eff, br, px);
    if (w > 0 && h > 0 && !is_none (u))
      set_bitmap (tile, cached_load_picture (u, w, h, eff, px, false), br->get_alpha ());
  }
  op.img_w= tile.img_w; op.img_h= tile.img_h; op.img_bgra= tile.img_bgra;
  op.tile_x= dx (0); op.tile_y= dy (0);
}

void
winui_renderer_rep::draw_picture (picture pic, SI x, SI y, int alpha) {
  winui_op op;
  if (!set_bitmap (op, pic, alpha)) return;
  op.kind= WINUI_OP_IMAGE;
  op.x1= dx (x) - pic->get_origin_x ();
  op.y1= dy (y) - (op.img_h - 1 - pic->get_origin_y ());
  op.x2= op.x1 + op.img_w; op.y2= op.y1 + op.img_h;
  append (op, white, false);
}

void
winui_renderer_rep::draw_icon (url name, picture logical, SI x, SI y) {
  int w= max (1, int (tm_round (logical->get_width () * dpi_scale)));
  int h= max (1, int (tm_round (logical->get_height () * dpi_scale)));
  picture samples= winui_icon_pixels (name, logical, w, h);
  winui_op op;
  if (!set_bitmap (op, samples, 255)) return;
  op.kind= WINUI_OP_IMAGE;
  op.nearest= true;
  // Align the icon to physical pixels. Widget layout uses DIPs.
  op.x1= tm_round (dx (x)*dpi_scale) / dpi_scale;
  op.y1= tm_round (dy (y)*dpi_scale) / dpi_scale;
  op.x2= op.x1 + w/dpi_scale;
  op.y2= op.y1 + h/dpi_scale;
  append (op, white, false);
}

void
winui_draw_xpm (renderer ren, url name, picture logical, SI x, SI y) {
  if (is_nil (logical)) return;
  if (auto native= dynamic_cast<winui_renderer_rep*> (ren))
    native->draw_icon (name, logical, x, y);
  else ren->draw_picture (logical, x, y - (logical->get_height ()-1)*ren->pixel);
}
