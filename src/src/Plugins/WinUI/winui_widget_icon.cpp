/******************************************************************************
 * Monitor-resolution previews for typeset labels, symbols and swatches.
 * Distributed under the GNU General Public License, version 3 or later.
 ******************************************************************************/
#include "winui_offscreen.hpp"
#include "winui_icons.hpp"
#include "winui_layout.hpp"
#include "winui_menu_model.hpp"
#include "winui_simple_widget.hpp"
#include <cmath>

namespace {
struct preview_layout {
  std::vector<std::pair<widget, winui_frame>> saved;
  bool remember (widget w) {
    auto p = winui_rep (w);
    if (!p)
      return false;
    if (auto canvas = dynamic_cast<simple_widget_rep*> (p))
      if (canvas->is_editor_widget ())
        return false;
    switch (p->kind) {
    case winui_kind::window:
    case winui_kind::document:
    case winui_kind::scroll:
    case winui_kind::refresh:
    case winui_kind::input:
    case winui_kind::ink:
    case winui_kind::tree_view:
    case winui_kind::tabs:
      return false;
    default:
      break;
    }
    if (p->host)
      return false;
    saved.emplace_back (w, p->widget_bounds);
    for (int i = 0; i < N (p->children); ++i)
      if (!is_nil (p->children[i]) && !remember (p->children[i]))
        return false;
    return true;
  }
  ~preview_layout () {
    for (auto& entry : saved)
      winui_rep (entry.first)->widget_bounds = entry.second;
  }
};
} // namespace

winui_toolbar_bitmap winui_widget_icon (widget w, unsigned dpi, bool dark) {
  auto p = winui_rep (w);
  if (!p)
    return {};
  auto canvas = dynamic_cast<simple_widget_rep*> (p);
  if (canvas && canvas->is_editor_widget ()) return {};
  SI width = 0, height = 0;
  p->measure (width, height);
  if (width <= 0 || height <= 0 || width > 512 * PIXEL || height > 512 * PIXEL)
    return {};
  winui_toolbar_bitmap result;
  result.dip_width = double (width) / PIXEL;
  result.dip_height = double (height) / PIXEL;
  double scale = (dpi ? dpi : 96) / 96.0;
  if (result.dip_width * scale > 4096 || result.dip_height * scale > 4096)
    return {};
  result.width = std::max (1, int (std::lround (result.dip_width * scale)));
  result.height = std::max (1, int (std::lround (result.dip_height * scale)));
  if (result.width > 2048 * 2048 / result.height)
    return {};

  preview_layout layout;
  if (p->widget_bounds.w <= 0 || p->widget_bounds.h <= 0) {
    if (!layout.remember (w))
      return {};
    p->arrange ({0, 0, width, height});
  }
  auto r = p->widget_bounds;
  winui_renderer_rep renderer (int (std::ceil (result.dip_width)),
                               int (std::ceil (result.dip_height)));
  renderer.reset_zoom_factor ();
  renderer.dpi_scale = scale;
  renderer.set_origin (-r.x, -r.y);
  renderer.set_clipping (r.x, r.y - r.h, r.x + r.w, r.y);
  p->paint (&renderer, r.x, r.y - r.h, r.x + r.w, r.y);
  if (!N (renderer.ops))
    return {};
  // The live widget might have been allocated more space than its preferred
  // size. Replay its drawing at the toolbar size without moving an open form.
  float sx = float (double (width) / r.w), sy = float (double (height) / r.h);
  if (sx != 1 || sy != 1) {
    for (int i = 0; i < N (renderer.ops); ++i) {
      auto& op = renderer.ops[i];
      op.transform = op.transform * D2D1::Matrix3x2F::Scale (sx, sy);
      if (op.copy_clip.left > -1.e9f) {
        op.copy_clip.left *= sx;
        op.copy_clip.right *= sx;
        op.copy_clip.top *= sy;
        op.copy_clip.bottom *= sy;
      }
    }
  }
  result.bgra.resize (size_t (4) * result.width * result.height);
  if (!winui_render_bgra (renderer.ops, result.width, result.height, scale, result.bgra.data ()))
    return {};
  // Scheme's symbol buttons use black glyphs on a transparent background.
  // Only tint these monochrome labels; swatches and previews carry their own colors.
  if (dark && canvas && canvas->is_embedded_widget () && p->menu_info && p->menu_info->artwork) {
    auto& pixels = result.bgra;
    for (size_t i = 0; i < pixels.size (); i += 4)
      if (pixels[i] || pixels[i + 1] || pixels[i + 2]) return result;
    for (size_t i = 0; i < pixels.size (); i += 4)
      pixels[i] = pixels[i + 1] = pixels[i + 2] = pixels[i + 3];
  }
  return result;
}
