/******************************************************************************
* Copyright (C) 2026 TeXmacs Upsilon contributors
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. See the file LICENSE for details.
******************************************************************************/

#include "winui_renderer.hpp"
#include "winui_icons.hpp"
#include "winui_toolbar.hpp"
#include "winui_layout.hpp"
#include "winui_simple_widget.hpp"
#include "Windows64/windows64_encoding.hpp"
#include "colors.hpp"
#include "picture.hpp"
#include "file.hpp"
#include "sys_utils.hpp"
#include <cstdio>

static int failures= 0;

static void
check (bool ok, const char* message) {
  if (!ok) { std::fprintf (stderr, "FAIL: %s\n", message); ++failures; }
}

struct layout_probe: winui_widget_rep {
  int measures= 0;
  std::function<void()> resized;
  layout_probe (): winui_widget_rep (winui_kind::glue) {}
  void measure (SI& w, SI& h) override {
    ++measures; w= 5*PIXEL; h= 7*PIXEL;
  }
  void arrange (winui_frame r) override {
    widget_bounds= r;
    if (resized) resized ();
  }
};

struct symbol_probe: simple_widget_rep {
  bool is_embedded_widget () override { return true; }
  void handle_get_size_hint (SI& w, SI& h) override { w= h= 6*PIXEL; }
  void handle_repaint (renderer ren, SI, SI, SI, SI) override {
    ren->set_pencil (black);
    ren->fill (PIXEL, -5*PIXEL, 5*PIXEL, -PIXEL);
  }
};

static void
test_layout () {
  widget checkbox= toggle_widget (command (), false, 0);
  SI check_width= 0, check_height= 0;
  winui_rep (checkbox)->measure (check_width, check_height);
  check (check_width >= 20*PIXEL && check_height >= 32*PIXEL,
         "a bare CheckBox in a regular form has a visible glyph and native row height");
  array<widget> tab_labels, tab_pages;
  tab_labels << text_widget ("Page",0,black);
  tab_pages << glue_widget (false,false,160*PIXEL,200*PIXEL);
  widget tabs= tabs_widget (tab_labels,tab_pages);
  winui_rep (tabs)->arrange ({0,0,140*PIXEL,100*PIXEL});
  bool sidebar= false;
  auto strip= winui_tab_strip (winui_rep (tabs),sidebar);
  check (!sidebar && strip.h >= 48*PIXEL &&
         winui_rep (winui_rep (tabs)->children[0])->kind == winui_kind::scroll,
         "ordinary tabs keep the native selection indicator and a scrollable page");
  widget fixed= glue_widget (false,false,10*PIXEL,8*PIXEL);
  widget grow= glue_widget (true,false,2*PIXEL,6*PIXEL);
  array<widget> row_items;
  row_items << fixed << grow;
  widget row= horizontal_list (row_items);
  winui_rep (row)->arrange ({3*PIXEL,-4*PIXEL,50*PIXEL,12*PIXEL});
  auto a= winui_rep (fixed)->widget_bounds, b= winui_rep (grow)->widget_bounds;
  check (a.x == 3*PIXEL && a.y == -6*PIXEL && a.w == 10*PIXEL &&
         b.x == 13*PIXEL && b.w == 40*PIXEL && b.h == 6*PIXEL,
         "row centers fixed children and gives remaining space to the stretch item");
  check (winui_rep (row)->hit_test (15*PIXEL,-9*PIXEL) == grow,
         "hit testing uses the arranged host coordinates");

  auto probe= tm_new<layout_probe> ();
  array<widget> initial, replacement;
  initial << widget (probe) << fixed;
  replacement << grow << fixed << glue_widget (false,false,PIXEL,PIXEL);
  widget form= horizontal_list (initial);
  probe->resized= [&] { winui_rep (form)->set_children (replacement); };
  winui_rep (form)->arrange ({0,0,80*PIXEL,20*PIXEL});
  check (probe->measures == 1 && N(winui_rep (form)->children) == 3,
         "a row measures once and tolerates child replacement during arrangement");
  winui_rep (form)->arrange ({0,0,80*PIXEL,20*PIXEL});
  check (winui_rep (grow)->widget_bounds.x == 0 && winui_rep (fixed)->widget_bounds.x > 0,
         "replacement children take their positions on the next layout pass");

  widget upper= glue_widget (false,false,6*PIXEL,10*PIXEL);
  widget lower= glue_widget (false,false,6*PIXEL,10*PIXEL);
  widget split= vsplit_widget (upper,lower);
  winui_rep (split)->arrange ({0,0,40*PIXEL,88*PIXEL});
  winui_accessory divider;
  winui_frame thumb;
  winui_layout_controls (split,[&](winui_accessory item,winui_frame bounds,std::uintptr_t) {
    divider= std::move (item); thumb= bounds;
  });
  check (divider.type == winui_accessory::kind::vertical_splitter &&
         thumb.y == -40*PIXEL && thumb.h == 8*PIXEL && divider.change,
         "vertical split exposes the native draggable gap between panes");
  if (divider.change) divider.change (6);
  check (winui_rep (upper)->widget_bounds.h == 46*PIXEL &&
         winui_rep (lower)->widget_bounds.y == -54*PIXEL,
         "dragging a vertical split redistributes height along its own axis");

  widget wide= glue_widget (false,false,180*PIXEL,100*PIXEL);
  widget scroller= user_canvas_widget (wide);
  winui_rep (scroller)->arrange ({4*PIXEL,-2*PIXEL,100*PIXEL,70*PIXEL});
  auto viewport= winui_content_frame (winui_rep (scroller));
  int bars= 0;
  winui_layout_controls (scroller,[&](winui_accessory m,winui_frame,std::uintptr_t) {
    if (m.type == winui_accessory::kind::horizontal_scroll && m.maximum == 96) ++bars;
    if (m.type == winui_accessory::kind::vertical_scroll && m.maximum == 46) ++bars;
  });
  check (bars == 2 && viewport.w == 84*PIXEL && viewport.h == 54*PIXEL,
         "both native scrollbars reserve space and report the clipped range");
  check (winui_scroll_at (scroller,8*PIXEL,-8*PIXEL,12*PIXEL,7*PIXEL) &&
         winui_rep (wide)->widget_bounds.x == -8*PIXEL && winui_rep (wide)->widget_bounds.y == 5*PIXEL,
         "scrolling a panel translates content inside its own viewport");
  check (winui_rep (scroller)->hit_test (96*PIXEL,-8*PIXEL) == scroller,
         "a clipped child does not receive hits reserved for the scrollbar");

  widget inner= user_canvas_widget (glue_widget (false,false,20*PIXEL,80*PIXEL));
  winui_rep (inner)->max_h= 30*PIXEL;
  auto marker= tm_new<layout_probe> ();
  array<widget> rows;
  rows << inner << widget (marker) << glue_widget (false,false,20*PIXEL,100*PIXEL);
  widget outer= user_canvas_widget (vertical_list (rows));
  winui_rep (outer)->arrange ({0,0,100*PIXEL,50*PIXEL});
  int measurements= marker->measures;
  bool arranged= false;
  marker->resized= [&] { arranged= true; };
  check (winui_scroll_at (outer,2*PIXEL,-2*PIXEL,0,50*PIXEL) &&
         winui_content_frame (winui_rep (inner)).y == 0 &&
         winui_rep (winui_rep (inner)->children[0])->widget_bounds.y == 50*PIXEL,
         "the inner viewport scrolls first");
  check (winui_scroll_at (outer,2*PIXEL,-2*PIXEL,0,8*PIXEL) &&
         winui_content_frame (winui_rep (inner)).y == 8*PIXEL &&
         winui_rep (winui_rep (inner)->children[0])->widget_bounds.y == 58*PIXEL &&
         winui_rep (outer)->hit_test (2*PIXEL,-24*PIXEL) == widget (marker),
         "at the inner limit the parent moves the viewport and hit targets together");
  winui_layout_controls (outer,[&](winui_accessory m,winui_frame,std::uintptr_t) {
    if (m.type == winui_accessory::kind::vertical_scroll) m.change (12);
  });
  check (winui_content_frame (winui_rep (inner)).y == 12*PIXEL &&
         marker->measures == measurements && !arranged,
         "wheel and scrollbar movement reuse the measured layout");
}

static void
test_render () {
  const int w= 64, h= 48;
  // The painter draws down from (0, 0), while picture pixels use bottom-up rows.
  picture page= native_picture (w, h, 0, 0);
  renderer ren= picture_renderer (page, std_shrinkf);
  ren->set_brush (brush (red));
  ren->clip (4*PIXEL, -12*PIXEL, 16*PIXEL, -2*PIXEL);
  ren->fill (0, -20*PIXEL, 20*PIXEL, 0);
  ren->unclip ();
  // The editor switches to document units while drawing boxes.
  ren->set_zoom_factor (1);
  SI unit= ren->pixel;
  ren->set_brush (brush (blue));
  ren->fill (22*unit, -12*unit, 34*unit, -4*unit);
  ren->reset_zoom_factor ();
  picture tile= native_picture (2, 2, 1, 0);
  tile->set_pixel (-1, 1, red); tile->set_pixel (0, 1, blue);
  tile->set_pixel (-1, 0, blue); tile->set_pixel (0, 0, red);
  ren->draw_picture (tile, 41*PIXEL, -11*PIXEL, 128);
  ren->set_brush (brush (green));
  ren->fill_arc (4*PIXEL, -40*PIXEL, 20*PIXEL, -24*PIXEL, 0, 360*64);
  wchar_t directory[MAX_PATH], path[MAX_PATH];
  DWORD n= GetCurrentDirectoryW (MAX_PATH, directory);
  if (!n || n >= MAX_PATH || !GetTempFileNameW (directory,L"tmr",0,path)) {
    delete_renderer (ren); check (false, "create a temporary PNG"); return;
  }
  url temp= url_system (texmacs_wide_to_utf8 (path));
  save_picture (temp, page);
  delete_renderer (ren);
  check (page->get_pixel (8,h-1-5) == red, "rectangle inside the widget clip");
  check (page->get_pixel (2,h-1-5) == 0, "outside the widget clip stays transparent");
  check (page->get_pixel (23,h-1-6) == blue, "box uses the active renderer pixel size");
  check (page->get_pixel (37,h-1-6) == 0, "zoomed edge aligns with widget coordinates");
  check (page->get_pixel (40,h-1-10) == rgb_color (255,0,0,128) &&
         page->get_pixel (40,h-1-11) == rgb_color (0,0,255,128),
         "bitmap origin, row order and premultiplied alpha");
  check (page->get_pixel (12,h-1-32) == green && page->get_pixel (4,h-1-24) == 0,
         "filled arc reaches its center and excludes the bounding-box corner");

  picture loaded= load_picture (temp, w, h, "", PIXEL);
  check (!is_nil (loaded) &&
         loaded->get_pixel (40,h-1-10) == rgb_color (255,0,0,128),
         "WIC PNG round trip preserves straight alpha and orientation");
  for (const char* suffix: {".bmp", ".jpg", ".tiff", ".gif"}) {
    url dest= glue (temp, suffix);
    bool ok= winui_save_picture (dest, page);
    check (ok, suffix);
    if (ok) {
      int dw= 0, dh= 0;
      check (winui_image_size (dest, dw, dh, false) && dw == w && dh == h,
             "WIC recognizes the saved image and its dimensions");
      picture decoded= load_picture (dest, 0, 0, "", PIXEL);
      int r, g, b, a;
      get_rgb_color (decoded->get_pixel (9,h-1-7), r,g,b,a);
      check (r > 175 && g < 80 && b < 80, "opaque red survives raster export");
      DeleteFileW (texmacs_utf8_to_wide (concretize (dest)).c_str ());
    }
  }
  DeleteFileW (path);
}

static void
test_native_icon (std::wstring const& name, url source, unsigned dpi, bool dark) {
  winui_toolbar_bitmap native= winui_toolbar_icon (name,dpi,dark);
  int w= native.width, h= native.height;
  picture reference= load_picture (source,w,h,"",PIXEL);
  bool same= !is_nil (reference) && w > 0 && h > 0 &&
    w == int (native.dip_width*dpi/96+0.5) &&
    h == int (native.dip_height*dpi/96+0.5) &&
    reference->get_width () == w && reference->get_height () == h &&
    native.bgra.size () == size_t (4*w*h);
  for (int y= 0; same && y < h; ++y)
    for (int x= 0; x < w; ++x) {
      int r,g,b,a;
      get_rgb_color (reference->get_pixel (x,h-1-y), r,g,b,a);
      auto p= &native.bgra[4*(w*y+x)];
      if (p[0] != (b*a+127)/255 || p[1] != (g*a+127)/255 ||
          p[2] != (r*a+127)/255 || p[3] != a) same= false;
    }
  check (same, "native toolbar pixels match all channels of the exact theme and DPI asset");
}

static void
test_svg (const char* path) {
  url source= url_system (path);
  set_env ("TEXMACS_PIXMAP_PATH", as_string (head (head (source))));
  picture icon= winui_load_xpm ("tm_italic.xpm");
  check (!is_nil (icon) && icon->get_width () == 20 && icon->get_height () == 20,
         "native size of the shipped neo-classical italic SVG");
  if (is_nil (icon)) return;
  for (unsigned dpi: {96u,144u,192u,384u}) {
    test_native_icon (L"tm_italic.xpm", source, dpi, false);
    test_native_icon (L"tm_italic.xpm", head (head (source))*"dark"*tail (source), dpi, true);
  }
  url pixmaps= head (head (head (source)));
  for (url theme: {pixmaps,pixmaps*"monochrome",pixmaps*"lucide"}) {
    set_env ("TEXMACS_PIXMAP_PATH",as_string (theme));
    test_native_icon (L"tm_italic.xpm",theme*"light"*"tm_italic.svg",192,false);
    test_native_icon (L"tm_italic.xpm",theme*"dark"*"tm_italic.svg",192,true);
  }
  set_env ("TEXMACS_PIXMAP_PATH",as_string ((pixmaps*"lucide") | (pixmaps*"neoclassical")));
  test_native_icon (L"tm_bigop.xpm",pixmaps*"neoclassical"*"dark"*"tm_bigop.svg",192,true);
  set_env ("TEXMACS_PIXMAP_PATH",as_string (head (head (source))));
  widget swatch= glue_widget (tree ("#ff0000"),false,false,5*PIXEL,3*PIXEL);
  auto shape= winui_rep (swatch);
  shape->arrange ({7*PIXEL,-9*PIXEL,11*PIXEL,12*PIXEL});
  auto native= winui_widget_icon (swatch,192);
  bool red_swatch= native.width == 10 && native.height == 6 &&
    native.dip_width == 5 && native.dip_height == 3 && native.bgra.size () == 240;
  for (size_t i= 0; red_swatch && i < native.bgra.size (); i+= 4)
    red_swatch= native.bgra[i] == 0 && native.bgra[i+1] == 0 &&
                native.bgra[i+2] == 255 && native.bgra[i+3] == 255;
  check (red_swatch && shape->widget_bounds.x == 7*PIXEL && shape->widget_bounds.y == -9*PIXEL &&
         shape->widget_bounds.w == 11*PIXEL && shape->widget_bounds.h == 12*PIXEL,
         "native label preserves its artwork and the live control's layout");
  widget symbol= tm_new<symbol_probe> ();
  set_name (symbol,"x");
  auto light_symbol= winui_widget_icon (symbol,96,false);
  auto dark_symbol= winui_widget_icon (symbol,96,true);
  auto dark_swatch= winui_widget_icon (swatch,192,true);
  size_t center= 4*(3*6+3);
  check (light_symbol.bgra.size () == 4*6*6 && dark_symbol.bgra.size () == 4*6*6 &&
         light_symbol.bgra[center] == 0 && light_symbol.bgra[center+3] == 255 &&
         dark_symbol.bgra[center] == 255 && dark_symbol.bgra[center+3] == 255 &&
         dark_symbol.bgra[3] == 0 && dark_swatch.bgra == native.bgra,
         "symbol ink follows the theme, preserving transparency and the actual swatch color");
  int painted= 0, clear= 0;
  for (int j= 0; j < icon->get_height (); ++j)
    for (int i= 0; i < icon->get_width (); ++i)
      if ((icon->get_pixel (i,j) >> 24) != 0) ++painted; else ++clear;
  check (painted > 15 && clear > 15, "SVG paths render with a transparent background");
  int w= 0, h= 0;
  check (winui_image_size (source, w, h, true) && w == 15 && h == 15,
         "20 CSS pixels occupy 15 PostScript points");
  winui_renderer_rep ren (64,64);
  ren.reset_zoom_factor ();
  for (double scale: {1.25, 1.5, 2.0, 1.0}) {
    ren.reset ();
    ren.dpi_scale= scale;
    winui_draw_xpm (&ren, "tm_italic.xpm", icon, PIXEL, -PIXEL);
    if (N (ren.ops) != 1) { check (false, "one icon draw operation"); continue; }
    winui_op& op= ren.ops[0];
    int size= int (20*scale);
    check (op.img_w == size && op.img_h == size &&
           op.x2-op.x1 == 20 && op.y2-op.y1 == 20,
           "monitor DPI changes icon resolution while retaining the 20 DIP layout");
    check (op.x1 * scale == tm_round (scale) && op.y1 * scale == tm_round (scale),
           "fractional-DPI icon starts on a physical pixel");
    if (op.img_w != size || op.img_h != size) continue;
    picture reference= load_picture (source, size, size, "", PIXEL);
    bool same= !is_nil (reference);
    for (int j= 0; same && j < size; ++j)
      for (int i= 0; i < size; ++i)
        if (op.img_bgra[4*(j*size+i)+3] !=
            ((unsigned (reference->get_pixel (i,size-1-j)) >> 24) & 255)) same= false;
    check (same, "toolbar coverage matches the vector rasterized at monitor resolution");
  }

  url rasters= head (head (head (source))) * "modern" * "32x32" * "settings";
  set_env ("TEXMACS_PIXMAP_PATH", as_string (rasters));
  url key= "tm_prefs_keyboard_right.xpm";
  picture keyboard= winui_load_xpm (key);
  check (!is_nil (keyboard) && keyboard->get_width () == 32 &&
         keyboard->get_height () == 32, "raster-only icon keeps its 32 DIP layout");
  if (is_nil (keyboard)) return;
  picture four= winui_icon_pixels (key, keyboard, 128, 128);
  picture original= load_picture (rasters * "tm_prefs_keyboard_right_x4.png", 0, 0, "", PIXEL);
  test_native_icon (L"tm_prefs_keyboard_right.xpm",
                    rasters*"tm_prefs_keyboard_right_x4.png",384,false);
  bool same= four->get_width () == 128 && four->get_height () == 128;
  for (int y= 0; same && y < 128; ++y)
    for (int x= 0; x < 128; ++x)
      if (four->get_pixel (x,y) != original->get_pixel (x,y)) same= false;
  check (same, "4x DPI uses the supplied 4x bitmap samples");
}

int
main (int argc, char** argv) {
  set_true_colors (true);
  initialize_colors ();
  test_layout ();
  test_render ();
  if (argc == 3) {
    test_svg (argv[1]);
    wchar_t dir[MAX_PATH], file[MAX_PATH];
    DWORD n= GetCurrentDirectoryW (MAX_PATH, dir);
    if (n && n < MAX_PATH && GetTempFileNameW (dir,L"tmp",0,file)) {
      url dest= url_system (texmacs_wide_to_utf8 (file));
      bool ok= winui_image_to_png (url_system (argv[2]), dest, 64,64);
      check (ok, "first page of the shipped PDF converts without an external program");
      if (ok) {
        picture page= load_picture (dest, 0, 0, "", PIXEL);
        check (!is_nil (page) && page->get_width () == 64 && page->get_height () == 64,
               "PDF conversion respects requested dimensions");
        int dark= 0, light= 0;
        for (int y= 0; y < 64; ++y)
          for (int x= 0; x < 64; ++x) {
            int r, g, b, a;
            get_rgb_color (page->get_pixel (x,y), r,g,b,a);
            if (a == 255 && r+g+b < 500) ++dark;
            if (a == 255 && r+g+b > 740) ++light;
          }
        check (dark > 20 && light > 20, "PDF ink and white background are readable");
      }
      DeleteFileW (file);
    }
    else check (false, "create temporary PDF conversion destination");
  }
  else check (false, "pass the shipped SVG and PDF as the test inputs");
  if (!failures) std::puts ("WinUI renderer pixel checks passed");
  return failures ? 1 : 0;
}
