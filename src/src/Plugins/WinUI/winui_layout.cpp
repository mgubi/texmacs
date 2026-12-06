/******************************************************************************
 * Native widget measurement, layout and painting in host content coordinates.
 * Distributed under the GNU General Public License, version 3 or later.
 ******************************************************************************/
#include "winui_window.hpp"
#include "winui_layout.hpp"
#include "winui_menu_model.hpp"
#include "winui_icons.hpp"
#include "gui.hpp"
#include "font.hpp"
#include "analyze.hpp"
#include "converter.hpp"
#include <algorithm>
#include <cmath>
#include <vector>

using kind = winui_kind;
using node = winui_widget_rep;
using control = winui_accessory;

namespace {
constexpr SI bar = 16 * PIXEL, divider = 8 * PIXEL;
// The SelectorBar template puts the selection indicator below its text row.
constexpr SI tab_height = 48 * PIXEL;
SI bounded (SI n, SI lo, SI hi) {
  return std::clamp (n, lo, std::max (lo, hi));
}
SI add (SI a, SI b) {
  return a >= PLUS_INFINITY - b ? PLUS_INFINITY : a + b;
}
winui_frame size_of (widget w) {
  winui_frame s;
  if (auto p = winui_rep (w))
    if (p->visible)
      p->measure (s.w, s.h);
  return s;
}
bool contains (winui_frame r, SI x, SI y) {
  return x >= r.x && x < r.x + r.w && y <= r.y && y > r.y - r.h;
}
bool shown (node* n, int i) {
  auto child = winui_rep (n->children[i]);
  return child && child->visible && (n->kind != kind::tabs || i == n->active);
}
void place (widget w, winui_frame r) {
  if (auto p = winui_rep (w)) {
    r.w = std::max (SI (0), r.w);
    r.h = std::max (SI (0), r.h);
    p->arrange (r);
  }
}

struct track {
  SI size, low, high;
  bool grow;
  widget child;
  SI height;
};
// Fill the main axis from the children's preferred sizes, redistributing
// unused shares as individual items reach their minimum or maximum.
void distribute (std::vector<track>& tracks, SI available) {
  SI total = 0;
  for (auto& t : tracks)
    total = add (total, t.size);
  SI delta = available - total;
  while (delta) {
    int count = 0;
    for (auto& t : tracks)
      if (delta > 0 ? t.grow && t.size < t.high : t.size > t.low)
        ++count;
    if (!count)
      break;
    for (auto& t : tracks) {
      if (!delta)
        break;
      if (delta > 0 ? !t.grow || t.size >= t.high : t.size <= t.low)
        continue;
      SI share = delta / count;
      if (share == 0)
        share = delta > 0 ? 1 : -1;
      SI step = bounded (share, t.low - t.size, t.high - t.size);
      t.size += step;
      delta -= step;
      --count;
    }
  }
}

void stack (node* n, bool horizontal) {
  const auto r = n->widget_bounds;
  auto children = n->children;
  std::vector<track> tracks;
  for (int i = 0; i < N (children); ++i) {
    auto child = winui_rep (children[i]);
    if (child && child->visible) {
      auto s = size_of (children[i]);
      tracks.push_back (horizontal ?
        track{s.w, child->min_w, child->max_w, child->stretch_x, children[i], s.h} :
        track{s.h, child->min_h, child->max_h, child->stretch_y, children[i], s.h});
    }
  }
  distribute (tracks, horizontal ? r.w : r.h);
  SI offset = 0;
  // Child resize handlers can rebuild their enclosing form during this pass.
  for (auto const& t : tracks) {
    auto child = winui_rep (t.child);
    if (horizontal) {
      SI height = std::min (r.h, child->max_h);
      if (!child->stretch_y) height = std::min (height, t.height);
      place (t.child, {r.x + offset, r.y - (r.h - height) / 2, t.size, height});
    } else
      place (t.child, {r.x, r.y - offset, std::min (r.w, child->max_w), t.size});
    offset = add (offset, t.size);
  }
}

struct grid_size {
  std::vector<SI> widths, heights;
  SI w = 0, h = 0, spanning_width = 0;
};
bool checkbox_row (array<widget> children, int i) {
  if (i % 2 || i + 1 >= N (children) || !is_nil (children[i + 1])) return false;
  auto first = winui_rep (children[i]);
  return first && first->kind == kind::toggle;
}
grid_size grid (array<widget> children, int cols, std::vector<winui_frame>* cells = nullptr,
                bool aligned = false) {
  grid_size g;
  int count = N (children);
  if (!count)
    return g;
  cols = std::clamp (cols, 1, count);
  g.widths.resize (cols);
  g.heights.resize ((count + cols - 1) / cols);
  for (int i = 0; i < count; ++i) {
    auto s = size_of (children[i]);
    if (cells) cells->push_back (s);
    if (aligned && checkbox_row (children, i))
      g.spanning_width = std::max (g.spanning_width, s.w);
    else g.widths[i % cols] = std::max (g.widths[i % cols], s.w);
    g.heights[i / cols] = std::max (g.heights[i / cols], s.h);
  }
  for (SI x : g.widths)
    g.w = add (g.w, x);
  for (SI y : g.heights)
    g.h = add (g.h, y);
  return g;
}

class aligned_node : public node {
public:
  SI hsep, vsep, lpad, rpad;
  aligned_node (array<widget> c, SI hs, SI vs, SI lp, SI rp)
      : node (kind::aligned, c), hsep (hs), vsep (vs), lpad (lp), rpad (rp) {
    stretch_x = true;
  }
  SI row_gap () const { return std::max<SI> (vsep, 6 * PIXEL); }
  SI column_gap () const { return std::max<SI> (hsep, 16 * PIXEL); }
  void measure (SI& w, SI& h) override {
    auto g = grid (children, 2, nullptr, true);
    w = std::max (g.spanning_width, g.w + column_gap ()) + lpad + rpad;
    h = g.h + (g.heights.empty () ? 0 : SI (g.heights.size () - 1) * row_gap ());
  }
  void arrange (winui_frame r) override {
    widget_bounds = r;
    auto items = children;
    std::vector<winui_frame> cells;
    auto g = grid (items, 2, &cells, true);
    SI y = r.y;
    for (int i = 0; i < N (items); i += 2) {
      auto s = cells[i];
      SI row = g.heights[i / 2];
      if (checkbox_row (items, i)) {
        place (items[i], {r.x + lpad, y, std::min (s.w, std::max (SI (0), r.w-lpad-rpad)), row});
        y -= row + row_gap ();
        continue;
      }
      SI left = std::min (g.widths[0], std::max (SI (0), r.w - lpad - rpad - column_gap ()));
      SI width = std::min (left, s.w), x = r.x + lpad + left + column_gap ();
      auto caption = winui_rep (items[i]);
      bool left_align = caption && caption->kind == kind::label;
      place (items[i], {r.x + lpad + (left_align ? 0 : left - width),
                        y - (row - s.h) / 2, width, s.h});
      if (i + 1 < N (items)) {
        auto rhs = cells[i + 1];
        auto p = winui_rep (items[i + 1]);
        SI space = std::max (SI (0), r.x + r.w - rpad - x);
        place (items[i + 1], {x, y - (row - rhs.h) / 2,
                                 p && p->stretch_x ? space : std::min (space, rhs.w), rhs.h});
      }
      y -= row + row_gap ();
    }
  }
};

class resized_node : public node {
public:
  string widths[3], heights[3];
  resized_node (widget w, int st, string a, string b, string c, string d, string e, string f)
      : node (kind::resize), widths{a, c, e}, heights{b, d, f} {
    children << w;
    style = st;
  }
  void measure (SI& w, SI& h) override {
    auto s = size_of (children[0]);
    auto length = [this, s] (string spec, SI fallback) {
      double v;
      string unit;
      parse_length (spec, v, unit);
      return winui_length (spec, unit == "w" ? s.w : unit == "h" ? s.h : fallback, style);
    };
    min_w = length (widths[0], 0);
    min_h = length (heights[0], 0);
    max_w = std::max (min_w, length (widths[2], PLUS_INFINITY));
    max_h = std::max (min_h, length (heights[2], PLUS_INFINITY));
    w = bounded (length (widths[1], s.w), min_w, max_w);
    h = bounded (length (heights[1], s.h), min_h, max_h);
    stretch_x = max_w > w;
    stretch_y = max_h > h;
  }
};

class extended_node : public node {
public:
  array<widget> samples;
  extended_node (widget w, array<widget> a) : node (kind::extend), samples (a) {
    children << w;
  }
  void measure (SI& w, SI& h) override {
    node::measure (w, h);
    for (int i = 0; i < N (samples); ++i) {
      auto s = size_of (samples[i]);
      w = std::max (w, s.w);
      h = std::max (h, s.h);
    }
  }
};

class split_node : public node {
public:
  double fraction = -1;
  split_node (widget first, widget second, bool horizontal)
      : node (horizontal ? kind::hsplit : kind::vsplit) {
    children << first << second;
    stretch_x = stretch_y = true;
  }
  void arrange (winui_frame r) override {
    widget_bounds = r;
    bool horizontal = kind == winui_kind::hsplit;
    auto a = size_of (children[0]), b = size_of (children[1]);
    auto left = winui_rep (children[0]), right = winui_rep (children[1]);
    SI total = std::max (SI (0), (horizontal ? r.w : r.h) - divider);
    SI n = horizontal ? a.w : a.h, m = horizontal ? b.w : b.h;
    double ratio = fraction < 0 ? (n + m ? double (n) / (n + m) : 0.5) : fraction;
    SI lo = left ? (horizontal ? left->min_w : left->min_h) : 0;
    SI hi = total - (right ? (horizontal ? right->min_w : right->min_h) : 0);
    if (right) lo = std::max (lo, total - (horizontal ? right->max_w : right->max_h));
    if (left) hi = std::min (hi, horizontal ? left->max_w : left->max_h);
    SI first = bounded (SI (std::llround (total * ratio)), std::min (total, lo), std::max (SI (0), hi));
    if (horizontal) {
      place (children[0], {r.x, r.y, first, r.h});
      place (children[1], {r.x + first + divider, r.y, total - first, r.h});
    } else {
      place (children[0], {r.x, r.y, r.w, first});
      place (children[1], {r.x, r.y - first - divider, r.w, total - first});
    }
  }
};

void translate_layout (node* n, SI dx, SI dy);

class scroll_node : public node {
public:
  SI offset_x = 0, offset_y = 0;
  winui_frame viewport, content;
  char h_key = 0, v_key = 0;
  bool horizontal = false, vertical = false, show_bars = true;
  string initial_x, initial_y;
  bool first_layout = true;
  scroll_node (widget w, int st) : node (kind::scroll) {
    children << w;
    style = st;
    stretch_x = stretch_y = true;
  }
  void arrange (winui_frame r) override {
    widget_bounds = r;
    auto s = size_of (children[0]);
    vertical = show_bars && s.h > r.h;
    horizontal = show_bars && s.w > r.w - (vertical ? bar : 0);
    vertical = show_bars && (vertical || s.h > r.h - (horizontal ? bar : 0));
    viewport = {r.x, r.y, std::max (SI (0), r.w - (vertical ? bar : 0)),
                std::max (SI (0), r.h - (horizontal ? bar : 0))};
    content.w = std::max (s.w, viewport.w);
    content.h = std::max (s.h, viewport.h);
    if (first_layout && r.w > 0 && r.h > 0) {
      if (initial_x == "right")
        offset_x = content.w - viewport.w;
      if (initial_x == "center")
        offset_x = (content.w - viewport.w) / 2;
      if (initial_y == "bottom")
        offset_y = content.h - viewport.h;
      if (initial_y == "center")
        offset_y = (content.h - viewport.h) / 2;
      first_layout = false;
    }
    offset_x = bounded (offset_x, 0, content.w - viewport.w);
    offset_y = bounded (offset_y, 0, content.h - viewport.h);
    content.x = r.x - offset_x;
    content.y = r.y + offset_y;
    place (children[0], content);
  }
  bool scroll (SI dx, SI dy) {
    SI x = bounded (offset_x + dx, 0, content.w - viewport.w);
    SI y = bounded (offset_y + dy, 0, content.h - viewport.h);
    if (x == offset_x && y == offset_y)
      return false;
    SI move_x = offset_x - x, move_y = y - offset_y;
    offset_x = x;
    offset_y = y;
    content.x += move_x;
    content.y += move_y;
    translate_layout (winui_rep (children[0]), move_x, move_y);
    if (host) host->invalidate (widget_bounds.x, widget_bounds.y - widget_bounds.h,
                                widget_bounds.x + widget_bounds.w, widget_bounds.y);
    return true;
  }
  void send (slot s, blackbox val) override {
    if (s == SLOT_SCROLL_POSITION) {
      auto p = open_box<pair<SI,SI>> (val);
      scroll (p.x1-viewport.w/2-offset_x, -p.x2-viewport.h/2-offset_y);
    }
    else if (s == SLOT_SCROLLBARS_VISIBILITY) {
      show_bars = open_box<int> (val) != 0;
      arrange (widget_bounds);
      changed ();
    }
    else node::send (s,val);
  }
  blackbox query (slot s, int type) override {
    using rect = quartet<SI,SI,SI,SI>;
    if (s == SLOT_VISIBLE_PART)
      return close_box (rect (offset_x,-offset_y-viewport.h,offset_x+viewport.w,-offset_y));
    if (s == SLOT_EXTENTS) return close_box (rect (0,-content.h,content.w,0));
    if (s == SLOT_SCROLL_POSITION)
      return close_box (pair<SI,SI> (offset_x+viewport.w/2,-offset_y-viewport.h/2));
    return node::query (s,type);
  }
  widget read (slot s, blackbox index) override {
    if (s == SLOT_CANVAS) return this;
    if (s == SLOT_SCROLLABLE) return children[0];
    return node::read (s,index);
  }
  void write (slot s, blackbox index, widget w) override {
    if (s == SLOT_SCROLLABLE) {
      array<widget> child; child << w;
      first_layout = true; offset_x = offset_y = 0;
      set_children (child);
      arrange (widget_bounds);
    }
    else node::write (s,index,w);
  }
};

// Scrolling changes host coordinates but preserves the measured sizes. A
// nested viewport moves with its parent while keeping its own scroll offset.
void translate_layout (node* n, SI dx, SI dy) {
  if (!n || !n->visible) return;
  n->widget_bounds.x += dx;
  n->widget_bounds.y += dy;
  if (auto scroll = dynamic_cast<scroll_node*> (n)) {
    scroll->viewport.x += dx;
    scroll->viewport.y += dy;
    scroll->content.x += dx;
    scroll->content.y += dy;
  }
  for (int i = 0; i < N (n->children); ++i)
    if (shown (n, i)) translate_layout (winui_rep (n->children[i]), dx, dy);
}
} // namespace

SI winui_length (string spec, SI reference, int style) {
  if (spec == "")
    return reference;
  double amount;
  string unit;
  parse_length (spec, amount, unit);
  double scale;
  if (unit == "w" || unit == "h")
    scale = double (reference);
  else if (unit == "em")
    scale = (style & WIDGET_STYLE_MINI ? 11.0 : 14.0) * PIXEL;
  else if (unit == "px")
    scale = PIXEL;
  else
    return reference;
  return SI (std::clamp (amount * scale, 0.0, double (PLUS_INFINITY)));
}

winui_frame winui_intersection (winui_frame a, winui_frame b) {
  SI x = std::max (a.x, b.x), y = std::min (a.y, b.y);
  return {x, y, std::max (SI (0), std::min (a.x + a.w, b.x + b.w) - x),
          std::max (SI (0), y - std::max (a.y - a.h, b.y - b.h))};
}
winui_frame winui_content_frame (node* n) {
  if (auto scroll = dynamic_cast<scroll_node*> (n))
    return scroll->viewport;
  return n->widget_bounds;
}

winui_frame winui_tab_strip (node* n, bool& sidebar) {
  auto r = n->widget_bounds;
  sidebar = n->settings_tabs && r.w >= 680 * PIXEL;
  if (sidebar) r.w = 156 * PIXEL;
  else r.h = std::min (r.h, tab_height);
  return r;
}

void node::measure (SI& w, SI& h) {
  if (settings_tabs) {
    // The selected page scrolls independently of category navigation.
    w = 830 * PIXEL;
    h = 535 * PIXEL;
    return;
  }
  if (settings_layout && kind == winui_kind::tabs) {
    // The surrounding layout stretches these tabs to the available area.
    // Each page's scroll view measures its content within that viewport.
    w = 0;
    h = tab_height;
    return;
  }
  w = pref_w;
  h = pref_h;
  bool checkbox = kind == winui_kind::toggle;
  if (checkbox) {
    w = std::max<SI> (w, 32 * PIXEL);
    h = std::max<SI> (h, 32 * PIXEL);
  }
  if ((kind == winui_kind::label || checkbox) && text != "") {
    font fn = get_default_styled_font (style);
    metric ex;
    fn->var_get_extents (tm_var_encode (text), ex);
    w = std::max (w, (ex->x2 - ex->x1) / 3 + (checkbox ? 36 : 8) * PIXEL);
    h = std::max (h, (fn->y2 - fn->y1) / 3 + 4 * PIXEL);
  }
  if (kind == winui_kind::image && menu_info && menu_info->icon != "") {
    auto icon = load_xpm (url_system_literal (menu_info->icon));
    if (!is_nil (icon)) {
      w = std::max (w, SI (icon->get_width ()) * PIXEL);
      h = std::max (h, SI (icon->get_height ()) * PIXEL);
    }
  }
  if (kind == winui_kind::tile) {
    auto g = grid (children, columns);
    w = std::max (w, g.w);
    h = std::max (h, g.h);
  } else {
    SI cw = 0, ch = 0;
    auto items = children;
    for (int i = 0; i < N (items); ++i) {
      auto child = winui_rep (items[i]);
      if (!child || !child->visible)
        continue;
      auto s = size_of (items[i]);
      bool row = kind == winui_kind::row || kind == winui_kind::hsplit;
      bool col = kind == winui_kind::column || kind == winui_kind::vsplit;
      cw = row ? add (cw, s.w) : std::max (cw, s.w);
      ch = col ? add (ch, s.h) : std::max (ch, s.h);
      if (child->stretch_x)
        stretch_x = true;
      if (child->stretch_y)
        stretch_y = true;
    }
    if (kind == winui_kind::hsplit)
      cw = add (cw, divider);
    if (kind == winui_kind::vsplit)
      ch = add (ch, divider);
    if (kind == winui_kind::tabs)
      ch = add (ch, tab_height);
    w = std::max (w, cw);
    h = std::max (h, ch);
  }
  if (kind == winui_kind::button) {
    bool text_button = menu_info && menu_info->text != "" && !menu_info->artwork;
    w = std::max<SI> ((text_button ? 64 : 32) * PIXEL, add (w, (text_button ? 24 : 8) * PIXEL));
    if (menu_info && menu_info->type == winui_widget_menu::kind::submenu)
      w = add (w, 16 * PIXEL);
    h = std::max<SI> (40 * PIXEL, h);
  }
  w = bounded (w, min_w, max_w);
  h = bounded (h, min_h, max_h);
}

void node::arrange (winui_frame r) {
  widget_bounds = r;
  if (kind == winui_kind::row || kind == winui_kind::column) {
    stack (this, kind == winui_kind::row);
    return;
  }
  auto items = children;
  if (kind == winui_kind::tile && N (items)) {
    auto g = grid (items, columns);
    size_t cols = g.widths.size ();
    SI y = r.y, x = r.x;
    for (int i = 0; i < N (items); ++i) {
      auto col = i % cols, row = i / cols;
      SI width = g.widths[col], height = g.heights[row];
      place (items[i], {x, y, width, height});
      x += width;
      if (col + 1 == cols) {
        x = r.x;
        y -= height;
      }
    }
    return;
  }
  auto body = r;
  if (kind == winui_kind::tabs) {
    bool sidebar;
    auto strip = winui_tab_strip (this, sidebar);
    if (sidebar) {
      body.x += strip.w;
      body.w -= strip.w;
    } else {
      body.y -= strip.h;
      body.h -= strip.h;
    }
  }
  for (int i = 0; i < N (items); ++i) {
    if (auto p = winui_rep (items[i])) {
      if (p->visible && (kind != winui_kind::tabs || i == active)) place (items[i], body);
      else p->widget_bounds = {};
    }
  }
}

void node::paint (renderer ren, SI x1, SI y1, SI x2, SI y2) {
  // The live XAML Image chooses the asset for the current theme and screen.
  // Render the icon directly when generating a headless or offscreen image.
  if (kind == winui_kind::image && host && !host->headless && ren == host->ren) return;
  auto clip = winui_intersection (widget_bounds, {x1, y2, x2 - x1, y2 - y1});
  if (!visible || clip.w <= 0 || clip.h <= 0)
    return;
  ren->clip (clip.x, clip.y - clip.h, clip.x + clip.w, clip.y);
  if (kind == winui_kind::glue && background != "") {
    brush previous = ren->get_background ();
    ren->set_background (brush (background));
    ren->clear_pattern (widget_bounds.x, widget_bounds.y - widget_bounds.h,
                        widget_bounds.x + widget_bounds.w, widget_bounds.y);
    ren->set_background (previous);
  } else if (kind == winui_kind::label && text != "") {
    auto fn = get_default_styled_font (style);
    metric ex;
    string s = tm_var_encode (text);
    fn->var_get_extents (s, ex);
    SI x = widget_bounds.x + 4 * PIXEL;
    if (style & WIDGET_STYLE_CENTERED)
      x = widget_bounds.x + (widget_bounds.w - (ex->x2 - ex->x1) / 3) / 2;
    SI y = widget_bounds.y - (widget_bounds.h + (fn->y2 + fn->y1) / 3) / 2;
    ren->set_shrinking_factor (3);
    ren->set_pencil (foreground);
    fn->var_draw (ren, s, 3 * x - ex->x1, 3 * y);
    ren->reset_zoom_factor ();
  } else if (kind == winui_kind::image && menu_info && menu_info->icon != "") {
    url u = url_system_literal (menu_info->icon);
    auto p = load_xpm (u);
    if (!is_nil (p))
      winui_draw_xpm (ren, u, p,
                      widget_bounds.x + (widget_bounds.w - SI (p->get_width ()) * PIXEL) / 2,
                      widget_bounds.y - (widget_bounds.h - SI (p->get_height ()) * PIXEL) / 2);
  }
  auto area = winui_intersection (clip, winui_content_frame (this));
  auto content = children;
  for (int i = 0; i < N (content); ++i) {
    auto child = winui_rep (content[i]);
    if (child && child->visible && (kind != winui_kind::tabs || i == active))
      child->paint (ren, area.x, area.y - area.h, area.x + area.w, area.y);
  }
  ren->unclip ();
}

widget node::hit_test (SI x, SI y) {
  if (!visible || !contains (widget_bounds, x, y))
    return widget ();
  if (contains (winui_content_frame (this), x, y)) {
    for (int i = N (children) - 1; i >= 0; --i)
      if (shown (this, i)) {
        auto result = winui_rep (children[i])->hit_test (x, y);
        if (!is_nil (result))
          return result;
      }
  }
  return this;
}

bool winui_scroll_at (widget w, SI x, SI y, SI dx, SI dy) {
  auto n = winui_rep (w);
  if (!n || !n->visible || !contains (n->widget_bounds, x, y))
    return false;
  for (int i = N (n->children) - 1; i >= 0; --i)
    if (shown (n, i) && winui_scroll_at (n->children[i], x, y, dx, dy))
      return true;
  auto scroll = dynamic_cast<scroll_node*> (n);
  return scroll && scroll->scroll (dx, dy);
}

void winui_layout_controls (widget w, const winui_place_control& add_control) {
  auto n = winui_rep (w);
  if (auto split = dynamic_cast<split_node*> (n)) {
    bool horiz = split->kind == kind::hsplit;
    auto first = winui_rep (split->children[0]);
    if (!first)
      return;
    auto f = first->widget_bounds;
    control m;
    m.type = horiz ? control::kind::horizontal_splitter : control::kind::vertical_splitter;
    m.name = horiz ? L"TeXmacsHorizontalSplitter" : L"TeXmacsVerticalSplitter";
    m.change = [w, horiz] (double delta) {
      auto s = static_cast<split_node*> (w.rep);
      auto child = winui_rep (s->children[0]);
      if (!child)
        return;
      SI total = (horiz ? s->widget_bounds.w : s->widget_bounds.h) - divider;
      if (total <= 0)
        return;
      s->fraction = std::clamp (
          ((horiz ? child->widget_bounds.w : child->widget_bounds.h) + delta * PIXEL) / total, 0.0,
          1.0);
      s->arrange (s->widget_bounds);
      s->changed ();
    };
    add_control (std::move (m),
                 horiz ? winui_frame{f.x + f.w, f.y, divider, f.h}
                       : winui_frame{f.x, f.y - f.h, f.w, divider},
                 reinterpret_cast<std::uintptr_t> (split));
  }
  if (auto s = dynamic_cast<scroll_node*> (n)) {
    auto vp = s->viewport;
    for (bool horiz : {true, false}) {
      if (horiz ? !s->horizontal : !s->vertical)
        continue;
      control m;
      m.type = horiz ? control::kind::horizontal_scroll : control::kind::vertical_scroll;
      m.name = horiz ? L"TeXmacsHorizontalScroll" : L"TeXmacsVerticalScroll";
      m.value = double (horiz ? s->offset_x : s->offset_y) / PIXEL;
      m.maximum = double (horiz ? s->content.w - vp.w : s->content.h - vp.h) / PIXEL;
      m.viewport = double (horiz ? vp.w : vp.h) / PIXEL;
      m.change = [w, horiz] (double value) {
        auto scroll = static_cast<scroll_node*> (w.rep);
        SI v = SI (std::llround (value * PIXEL));
        scroll->scroll (horiz ? v - scroll->offset_x : 0, horiz ? 0 : v - scroll->offset_y);
      };
      add_control (std::move (m),
                   horiz ? winui_frame{vp.x, vp.y - vp.h, vp.w, bar}
                         : winui_frame{vp.x + vp.w, vp.y, bar, vp.h},
                   reinterpret_cast<std::uintptr_t> (horiz ? &s->h_key : &s->v_key));
    }
  }
}

widget empty_widget () {
  return tm_new<node> (kind::glue);
}
widget glue_widget (bool hx, bool vx, SI w, SI h) {
  auto p = tm_new<node> (kind::glue);
  p->min_w = p->pref_w = w;
  p->min_h = p->pref_h = h;
  p->stretch_x = hx;
  p->stretch_y = vx;
  widget result = p;
  winui_tag (result, winui_widget_menu::kind::spacer).space = w;
  return result;
}
widget glue_widget (tree color, bool hx, bool vx, SI w, SI h) {
  widget result = glue_widget (hx, vx, w, h);
  winui_rep (result)->background = color;
  string label = is_atomic (color) ? color->label : string ("Pattern");
  if (is_compound (color) && N (color) && is_atomic (color[0]))
    label = as_string (tail (url (color[0]->label)));
  winui_tag_artwork (result, label);
  return result;
}
widget horizontal_list (array<widget> a) {
  widget w = tm_new<node> (kind::row, copy (a));
  winui_rep (w)->label_form_fields ();
  winui_tag (w, winui_widget_menu::kind::row);
  return w;
}
widget vertical_list (array<widget> a) {
  auto column = tm_new<node> (kind::column, a);
  column->label_form_fields ();
  return column;
}
widget division_widget (string name, widget w) {
  if (name == "section-tabs" || name == "sections") {
    widget strip = winui_section_tabs (w);
    if (!is_nil (strip)) return strip;
  }
  auto p = tm_new<node> (kind::wrapper);
  p->name = name;
  p->children << w;
  return p;
}
widget aligned_widget (array<widget> lhs, array<widget> rhs, SI hs, SI vs, SI lp, SI rp) {
  array<widget> pairs;
  for (int i = 0; i < std::max (N (lhs), N (rhs)); ++i) {
    pairs << (i < N (lhs) ? lhs[i] : widget ()) << (i < N (rhs) ? rhs[i] : widget ());
  }
  auto form = tm_new<aligned_node> (pairs, hs, vs, lp, rp);
  form->label_form_fields ();
  return form;
}
widget user_canvas_widget (widget w, int style) {
  return tm_new<scroll_node> (w, style);
}
widget resize_widget (widget w, int style, string w1, string h1, string w2, string h2, string w3,
                      string h3, string xpos, string ypos) {
  if (auto scroll = dynamic_cast<scroll_node*> (w.rep)) {
    scroll->initial_x = xpos;
    scroll->initial_y = ypos;
  }
  return tm_new<resized_node> (w, style, w1, h1, w2, h2, w3, h3);
}
widget hsplit_widget (widget a, widget b) {
  return tm_new<split_node> (a, b, true);
}
widget vsplit_widget (widget a, widget b) {
  return tm_new<split_node> (a, b, false);
}
widget extend_widget (widget w, array<widget> a) {
  return tm_new<extended_node> (w, a);
}
