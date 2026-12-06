/******************************************************************************
* Copyright (C) 2026 TeXmacs Upsilon contributors
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. See the file LICENSE for details.
******************************************************************************/

#ifndef WINUI_RENDERER_HPP
#define WINUI_RENDERER_HPP

#include "winrt_includes.hpp"
#include <d2d1.h>
#include "basic_renderer.hpp"

// Paths use the same move, line, quadratic, cubic and close commands as
// tt_glyph_outline. All positions and the clip are in logical screen pixels.
enum winui_op_kind { WINUI_OP_PATH, WINUI_OP_RECT, WINUI_OP_IMAGE };

struct winui_op {
  winui_op_kind kind= WINUI_OP_PATH;
  array<int> cmds;
  array<double> pts;
  unsigned color= 0;
  double width= 1;
  pencil_cap cap= cap_round;
  pencil_join join= join_round;
  float miter_limit= 2;
  bool filled= true, winding= true, nearest= false;
  double x1= 0, y1= 0, x2= 0, y2= 0;
  D2D1_RECT_F clip {};
  D2D1_RECT_F copy_clip {-1.e9f,-1.e9f,1.e9f,1.e9f};
  D2D1::Matrix3x2F transform= D2D1::Matrix3x2F::Identity ();
  int img_w= 0, img_h= 0;
  double tile_x= 0, tile_y= 0;
  array<unsigned char> img_bgra;
};

class winui_renderer_rep: public basic_renderer_rep {
  double dx (SI x) const { return (double (x) + ox) / pixel; }
  double dy (SI y) const { return -(double (y) + oy) / pixel; }
  array<D2D1::Matrix3x2F> transforms;
  brush tile_brush;
  SI tile_pixel= 0;
  winui_op tile;
  void prepare_pattern (winui_op& op);
  bool set_bitmap (winui_op& op, picture pic, int alpha);
  void append (winui_op& op, color c, bool use_pen= true);
  void rect (SI x1, SI y1, SI x2, SI y2, color c, bool use_pen);
  void ellipse (SI x1, SI y1, SI x2, SI y2, int alpha, int delta, bool filled);
public:
  array<winui_op> ops;
  double dpi_scale= 1.0;
  winui_renderer_rep (int w= 0, int h= 0);
  void reset ();
  void clear_device (SI x1, SI y1, SI x2, SI y2) override;
  void clear (SI x1, SI y1, SI x2, SI y2) override;
  void fill (SI x1, SI y1, SI x2, SI y2) override;
  void draw (int c, font_glyphs fn, SI x, SI y) override;
  void line (SI x1, SI y1, SI x2, SI y2) override;
  void lines (array<SI> x, array<SI> y) override;
  void polygon (array<SI> x, array<SI> y, bool convex= true) override;
  void arc (SI x1, SI y1, SI x2, SI y2, int alpha, int delta) override;
  void fill_arc (SI x1, SI y1, SI x2, SI y2, int alpha, int delta) override;
  void rounded_rectangle (SI x1, SI y1, SI x2, SI y2, SI tl, SI tr,
                          SI br, SI bl, bool filled) override;
  void set_transformation (frame fr) override;
  void reset_transformation () override;
  void new_shadow (renderer& ren) override;
  void delete_shadow (renderer& ren) override;
  void get_shadow (renderer ren, SI x1, SI y1, SI x2, SI y2) override;
  void put_shadow (renderer ren, SI x1, SI y1, SI x2, SI y2) override;
  void draw_picture (picture pic, SI x, SI y, int alpha= 255) override;
  void draw_icon (url name, picture logical, SI x, SI y);
};

typedef winui_renderer_rep* winui_renderer;

#endif
