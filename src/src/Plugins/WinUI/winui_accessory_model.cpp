/******************************************************************************
 * Map the visible native widget layout to WinUI controls and UI Automation.
 * Distributed under the GNU General Public License, version 3 or later.
 ******************************************************************************/
#include "winui_window.hpp"
#include "winui_accessory_model.hpp"
#include "winui_layout.hpp"
#include "winui_menu_model.hpp"
#include "winui_icons.hpp"
#include "converter.hpp"
#include "analyze.hpp"
#include "windows64_encoding.hpp"

std::wstring winui_control_text (string value) {
  return texmacs_utf8_to_wide (cork_to_utf8 (tm_var_encode (value)));
}

winui_toolbar_item winui_control_caption (widget w) {
  winui_toolbar_item item;
  auto p = winui_rep (w);
  if (!p)
    return item;
  if (p->menu_info) {
    item.label = winui_control_text (p->menu_info->text);
    item.icon = texmacs_utf8_to_wide (p->menu_info->icon);
  }
  if (item.label.empty () && p->kind == winui_kind::label)
    item.label = winui_control_text (p->text);
  if (item.label.empty () || item.icon.empty ()) {
    std::wstring labels;
    for (int i = 0; i < N (p->children); ++i) {
      auto child = winui_control_caption (p->children[i]);
      if (!child.label.empty ()) {
        if (!labels.empty ())
          labels += L" ";
        labels += child.label;
      }
      if (item.icon.empty ())
        item.icon = std::move (child.icon);
    }
    if (item.label.empty ())
      item.label = std::move (labels);
  }
  if (item.icon.empty () && item.label.empty ()) {
    item.preview_key = std::to_wstring (reinterpret_cast<std::uintptr_t> (p));
    item.render_icon = [w] (unsigned dpi, bool dark) { return winui_widget_icon (w, dpi, dark); };
  }
  return item;
}

namespace {
using kind = winui_accessory::kind;

void collect (widget w, winui_frame clip, winui_window_rep& window, winui_accessory_list& out) {
  auto p = winui_rep (w);
  if (!p || !p->visible || p->host != &window)
    return;
  clip = winui_intersection (p->widget_bounds, clip);
  if (clip.w == 0 || clip.h == 0)
    return;
  auto place = [&] (winui_accessory m, winui_frame r, std::uintptr_t id) {
    auto c = winui_intersection (r, clip);
    if (c.w == 0 || c.h == 0)
      return;
    m.id = id;
    m.x = double (r.x) / PIXEL;
    m.y = -double (r.y) / PIXEL;
    m.width = double (r.w) / PIXEL;
    m.height = double (r.h) / PIXEL;
    m.clip_left = double (c.x - r.x) / PIXEL;
    m.clip_top = double (r.y - c.y) / PIXEL;
    m.clip_right = double (r.x + r.w - c.x - c.w) / PIXEL;
    m.clip_bottom = double (c.y - c.h - r.y + r.h) / PIXEL;
    m.lifetime = std::make_shared<widget> (w);
    out.push_back (std::move (m));
  };
  winui_accessory m;
  bool native = false;
  if (p->describe_native) {
    p->describe_native (m);
    native = true;
  } else if (p->menu_info) {
    using source = winui_widget_menu::kind;
    auto t = p->menu_info->type;
    if (t == source::action || t == source::submenu || t == source::toggle || t == source::choice) {
      auto items = winui_native_toolbar (w, window.id);
      if (items.size () == 1) {
        m.item = std::move (items.front ());
        m.type = t == source::toggle ? kind::checkbox : kind::command;
        m.name = m.item.tooltip.empty () ? m.item.label : m.item.tooltip;
        m.enabled = m.item.enabled;
        m.checked = m.item.checked;
        native = true;
      }
    }
  }
  bool status = native && m.type == kind::background && m.name == L"TeXmacsStatus";
  if (native) {
    bool container = m.type == kind::background || m.type == kind::tabs;
    auto r = p->widget_bounds;
    m.bold = p->style & WIDGET_STYLE_BOLD;
    m.mini = p->style & WIDGET_STYLE_MINI;
    m.monospace = p->style & WIDGET_STYLE_MONOSPACED;
    if (m.type == kind::label) {
      m.centered = p->style & WIDGET_STYLE_CENTERED;
      m.secondary = p->style & WIDGET_STYLE_GREY;
      // Default black follows the system theme. Explicit TeXmacs colors
      // retain their actual channels, including alpha.
      m.custom_color = p->foreground != black && !(m.secondary && p->foreground == dark_grey);
      if (m.custom_color) {
        int red,green,blue,alpha;
        get_rgb_color (p->foreground,red,green,blue,alpha);
        m.argb = (std::uint32_t(alpha)<<24) | (red<<16) | (green<<8) | blue;
      }
    }
    if (m.type == kind::tabs) {
      m.settings_tabs = p->settings_tabs;
      r = winui_tab_strip (p, m.sidebar);
    }
    if (p->field_label != "") m.field_label = winui_control_text (p->field_label);
    place (std::move (m), r, reinterpret_cast<std::uintptr_t> (p));
    if (!container)
      return;
  }
  if (p->kind == winui_kind::canvas)
    winui_canvas_scrollbars (w, out, clip.x, clip.y - clip.h, clip.x + clip.w, clip.y);
  winui_layout_controls (w, place);
  size_t first = out.size ();
  auto area = winui_intersection (clip, winui_content_frame (p));
  for (int i = 0; i < N (p->children); ++i) {
    if (p->kind != winui_kind::tabs || p->active == i)
      collect (p->children[i], area, window, out);
  }
  if (status) {
    bool left = true;
    for (size_t i = first; i < out.size (); ++i)
      if (out[i].type == kind::label) {
        out[i].name = left ? L"TeXmacsStatus" : L"TeXmacsStatusRight";
        left = false;
      }
  }
}
} // namespace

winui_accessory_list winui_collect_accessories (winui_window_rep& window) {
  winui_accessory_list out;
  collect (window.w, {0, 0, window.win_w, window.win_h}, window, out);
  return out;
}
