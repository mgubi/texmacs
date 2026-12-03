/******************************************************************************
 * Public TeXmacs menu, toolbar and panel widgets for WinUI.
 * Distributed under the GNU General Public License, version 3 or later.
 ******************************************************************************/
#include "winui_widget.hpp"
#include "winui_layout.hpp"
#include "winui_menu_model.hpp"
#include "winui_accessory_model.hpp"
#include "winui_accessory.hpp"
#include "winui_field_value.hpp"
#include "colors.hpp"
#include "scheme.hpp"
#include "url.hpp"

using role = winui_kind;
using menu_kind = winui_widget_menu::kind;

namespace {
array<widget> child_list (widget child) {
  array<widget> result;
  if (!is_nil (child))
    result << child;
  return result;
}

widget group (role layout, array<widget> children, menu_kind type) {
  widget w = tm_new<winui_widget_rep> (layout, children);
  winui_tag (w, type);
  return w;
}

class wrapped_rep : public winui_widget_rep {
  command quit, drop;

public:
  wrapped_rep (widget child, command q, command d)
      : winui_widget_rep (role::wrapper, child_list (child)), quit (q), drop (d) {}
  ~wrapped_rep () {
    if (!is_nil (quit))
      (is_nil (drop) ? quit : drop) ();
  }
  void send (slot s, blackbox value) override {
    if (s != SLOT_DESTROY) {
      winui_widget_rep::send (s, value);
      return;
    }
    command close = quit;
    quit = command ();
    if (!is_nil (close))
      close ();
  }
};

widget tabs (array<url> icons, array<widget> labels, array<widget> pages) {
  // The preferences widget supplies this icon regardless of the UI language.
  bool settings = N (icons) && as_string (tail (icons[0])) == "tm_prefs_general.xpm";
  array<widget> content;
  for (int i = 0; i < N (pages); ++i) {
    auto page = winui_rep (pages[i]);
    content << (page && page->kind != role::scroll ? user_canvas_widget (pages[i], 0) : pages[i]);
  }
  auto w = tm_new<winui_widget_rep> (role::tabs, content);
  w->settings_tabs = settings;
  w->stretch_x = w->stretch_y = true;
  w->describe_native = [w, labels, icons] (winui_accessory &m) mutable {
    m.type = winui_accessory::kind::tabs;
    m.selection.push_back (w->active);
    for (int i = 0; i < N (labels) && i < N (w->children); ++i) {
      auto item = winui_control_caption (labels[i]);
      if (i < N (icons) && !is_none (icons[i]))
        item.icon = texmacs_utf8_to_wide (as_string (icons[i]));
      m.tabs.push_back (std::move (item));
    }
    m.select = [w] (std::vector<int> v) {
      if (v.empty () || v[0] < 0 || v[0] >= N (w->children) || v[0] == w->active)
        return;
      w->active = v[0];
      w->changed ();
    };
  };
  return w;
}
} // namespace

// Section tools keep the current page in Scheme (per document window).
// The header's action widgets carry the same callbacks as the original row.
static bool collect_section_actions (widget w, array<widget>& actions, int& active) {
  auto p = winui_rep (w);
  if (!p) return false;
  if (p->kind == role::glue) return p->background == "";
  if (p->kind == role::button && p->menu_info && p->menu_info->type == menu_kind::action) {
    actions << w;
    return true;
  }
  if (p->kind != role::column && p->kind != role::row && p->kind != role::wrapper)
    return false;
  int first = N (actions);
  for (int i = 0; i < N (p->children); ++i)
    if (!collect_section_actions (p->children[i], actions, active)) return false;
  if (p->name == "section-active-tab" || p->name == "active-section") {
    if (active >= 0 || N (actions) != first + 1) return false;
    active = first;
  }
  return true;
}

widget winui_section_tabs (widget header) {
  array<widget> actions;
  int active = -1;
  if (!collect_section_actions (header, actions, active) || active < 0) return widget ();
  auto strip = tm_new<winui_widget_rep> (role::tabs);
  strip->name = "section-tabs";
  strip->active = active;
  SI width, height;
  strip->measure (width,height);
  strip->min_h = strip->max_h = height;
  strip->stretch_x = true;
  strip->describe_native = [strip, actions] (winui_accessory& m) mutable {
    m.type = winui_accessory::kind::tabs;
    m.selection.push_back (strip->active);
    for (int i = 0; i < N (actions); ++i)
      m.tabs.push_back (winui_control_caption (actions[i]));
    m.select = [strip, actions] (std::vector<int> indices) mutable {
      if (indices.empty ()) return;
      int i = indices.front ();
      if (i < 0 || i >= N (actions) || i == strip->active) return;
      command invoke = winui_rep (actions[i])->menu_info->action;
      if (!is_nil (invoke)) invoke ();
    };
  };
  return strip;
}

widget horizontal_menu (array<widget> a) {
  widget w = group (role::row, copy (a), menu_kind::row);
  winui_rep (w)->label_form_fields ();
  return w;
}
widget vertical_menu (array<widget> a) {
  // A section tool supplies one header followed by the active page. Allocate
  // the remaining height to that page and keep the header outside its viewport.
  auto first = N (a) ? winui_rep (a[0]) : nullptr;
  if (first && first->kind == role::tabs && first->name == "section-tabs" && N (a) > 1) {
    auto page = user_canvas_widget (vertical_menu (range (a, 1, N (a))), 0);
    array<widget> section;
    section << a[0] << resize_widget (page, 0, "", "", "", "0px", "", "", "", "");
    a = section;
  }
  widget w = group (role::column, a, menu_kind::list);
  winui_rep (w)->label_form_fields ();
  return w;
}
widget minibar_menu (array<widget> a) {
  return horizontal_menu (a);
}

widget tile_menu (array<widget> a, int cols) {
  widget w = group (role::tile, a, menu_kind::tile);
  auto rep = winui_rep (w);
  rep->columns = rep->menu_info->columns = max (1, cols);
  return w;
}

widget menu_separator (bool vertical) {
  auto w = tm_new<winui_widget_rep> (role::separator);
  w->stretch_x = !vertical;
  w->stretch_y = vertical;
  w->pref_w = (vertical ? 8 : 12) * PIXEL;
  w->pref_h = (vertical ? 12 : 8) * PIXEL;
  winui_tag (w, menu_kind::separator);
  w->describe_native = [vertical] (winui_accessory &m) {
    m.type =
        vertical ? winui_accessory::kind::vertical_separator : winui_accessory::kind::horizontal_separator;
    m.name = vertical ? L"TeXmacsVerticalSeparator" : L"TeXmacsHorizontalSeparator";
  };
  return w;
}

widget text_widget (string s, int style, color col, bool) {
  auto w = tm_new<winui_widget_rep> (role::label);
  w->text = s;
  w->style = style;
  w->foreground = col;
  auto &data = winui_tag (w, menu_kind::label);
  data.text = s;
  data.style = style;
  w->describe_native = [w] (winui_accessory &m) {
    m.type = winui_accessory::kind::label;
    m.text = winui_control_text (w->text);
    m.name = winui_field_value (w->name);
    m.enabled = (w->style & WIDGET_STYLE_INERT) == 0;
  };
  return w;
}

widget xpm_widget (url name) {
  auto w = tm_new<winui_widget_rep> (role::image);
  w->text = as_string (name);
  winui_tag (w, menu_kind::label).icon = w->text;
  w->describe_native = [w] (winui_accessory &m) {
    m.type = winui_accessory::kind::image;
    m.item.icon = texmacs_utf8_to_wide (w->text);
  };
  return w;
}

widget menu_group (string s, int style) {
  widget w = text_widget (s, style | WIDGET_STYLE_INERT | WIDGET_STYLE_GREY, black);
  winui_rep (w)->menu_info->type = menu_kind::heading;
  return w;
}

widget menu_button (widget label, command cmd, string prefix, string shortcut, int style) {
  widget w = tm_new<winui_widget_rep> (role::button, child_list (label));
  winui_rep (w)->style = style;
  winui_tag_action (w, label, cmd, prefix, shortcut, style);
  return w;
}

widget pulldown_button (widget label, promise<widget> child) {
  widget w = tm_new<winui_widget_rep> (role::button, child_list (label));
  winui_tag_submenu (w, label, child);
  return w;
}
widget pullright_button (widget label, promise<widget> child) {
  return pulldown_button (label, child);
}

widget balloon_widget (widget child, widget help) {
  widget w = tm_new<winui_widget_rep> (role::wrapper, child_list (child));
  auto node = winui_rep (child), rep = winui_rep (w);
  if (node && node->menu_info)
    rep->menu_info = std::make_shared<winui_widget_menu> (*node->menu_info);
  else
    winui_tag (w, menu_kind::custom);
  auto desc = winui_control_caption (help);
  rep->menu_info->tooltip = winui_field_string (desc.label);
  return w;
}

widget setting_toggle_widget (command cb, string s, bool on, int style) {
  widget w = tm_new<winui_widget_rep> (role::toggle);
  auto &data = winui_tag (w, menu_kind::toggle);
  data.text = s;
  data.action = cb;
  data.checked = on;
  data.style = style;
  winui_rep (w)->text = s;
  winui_rep (w)->style = style;
  return w;
}
widget toggle_widget (command cb, bool on, int style) {
  return setting_toggle_widget (cb, "", on, style);
}

widget setting_enum_widget (command cb, string s, array<string> values, string val, int style,
                            string width) {
  array<widget> a;
  a << text_widget (s, style, black) << enum_widget (cb, values, val, style, width);
  return horizontal_list (a);
}
widget setting_group_widget (string s, array<widget> values, int style) {
  array<widget> a;
  a << text_widget (s, style | WIDGET_STYLE_BOLD, black);
  for (int i = 0; i < N (values) && !is_nil (values[i]); ++i)
    a << values[i];
  return vertical_list (a);
}

widget tabs_widget (array<widget> labels, array<widget> pages) {
  return tabs (array<url> (), labels, pages);
}
widget icon_tabs_widget (array<url> icons, array<widget> labels, array<widget> pages) {
  return tabs (icons, labels, pages);
}
widget responsive_tabs_widget (array<widget> labels, array<widget> pages) {
  return tabs_widget (labels, pages);
}
widget responsive_icon_tabs_widget (array<url> icons, array<widget> labels, array<widget> pages) {
  return icon_tabs_widget (icons, labels, pages);
}
widget wrapped_widget (widget w, command q, command d) {
  return tm_new<wrapped_rep> (w, q, d);
}
widget wrapped_widget (widget w, command q) {
  return wrapped_widget (w, q, command ());
}
widget popup_widget (widget w) {
  return tm_new<winui_widget_rep> (role::popup, child_list (w));
}

widget wait_widget (SI width, SI height, string message) {
  widget w = text_widget (message, 0, black);
  winui_rep (w)->pref_w = width;
  winui_rep (w)->pref_h = height;
  return w;
}

widget make_menu_widget (object);

namespace {
class refresh_rep : public winui_widget_rep {
  string name, topic;
  object promise, previous;
  bool callable;
  void refresh () {
    eval ("(lazy-initialize-force)");
    if (callable) {
      object next = call (promise);
      if (!is_widget (next) || next == previous)
        return;
      previous = next;
      set_children (child_list (as_widget (next)));
    } else {
      object source = list_object (symbol_object ("vertical"),
                                   list_object (symbol_object ("link"), symbol_object (name)));
      object next = call ("menu-expand", source);
      if (next == previous)
        return;
      previous = next;
      set_children (child_list (make_menu_widget (source)));
    }
  }

public:
  refresh_rep (string n, object p, string k, bool fun)
      : winui_widget_rep (role::refresh), name (n), topic (k), promise (p), previous (false),
        callable (fun) {
    refresh ();
  }
  void send (slot s, blackbox value) override {
    if (s == SLOT_REFRESH && (topic == "any" || open_box<string> (value) == topic))
      refresh ();
    winui_widget_rep::send (s, value);
  }
};
} // namespace
widget refresh_widget (string name, string kind) {
  return tm_new<refresh_rep> (name, object (false), kind, false);
}
widget refreshable_widget (object promise, string kind) {
  return tm_new<refresh_rep> ("", promise, kind, true);
}
