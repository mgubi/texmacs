/******************************************************************************
* Project the editor widget tree and its lazy commands onto native menus.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_window.hpp"
#include "winui_gui.hpp"
#include "winui_icons.hpp"
#include "winui_field_value.hpp"
#include "winui_menu_model.hpp"
#include "winui_toolbar.hpp"
#include "winui_widget.hpp"
#include "winui_simple_widget.hpp"
#include "winui_layout.hpp"
#include "converter.hpp"
#include "analyze.hpp"
#include "dictionary.hpp"
#include "message.hpp"
#include "sys_utils.hpp"
#include "scheme.hpp"
#include "windows64_encoding.hpp"

using source_kind= winui_widget_menu::kind;
using item_kind= winui_menu_item::kind;

winui_widget_menu&
winui_tag (winui_widget_rep* w, source_kind type) {
  auto& data= w->menu_info;
  data= std::make_shared<winui_widget_menu> (type);
  return *data;
}

winui_widget_menu&
winui_tag (widget w, source_kind type) { return winui_tag (winui_rep (w),type); }

static void
set_label (winui_widget_menu& data, widget label) {
  auto rep= winui_rep (label);
  auto info= rep ? rep->menu_info : nullptr;
  if (info && info->type == source_kind::label) {
    data.text= info->text;
    data.icon= info->icon;
    data.style= info->style;
    data.tooltip= info->tooltip;
    data.artwork= info->artwork;
    if (info->artwork) data.graphic= label;
  }
  else data.graphic= label;
}

void
winui_tag_artwork (widget w, string name) {
  auto& data= winui_tag (w,source_kind::label);
  data.text= name;
  data.artwork= true;
}

void
winui_tag_action (widget result, widget label, command cmd, string prefix,
                  string shortcut, int style) {
  auto& data= winui_tag (result, source_kind::action);
  set_label (data, label);
  data.action= cmd;
  data.prefix= prefix;
  data.shortcut= shortcut;
  data.style= style;
}

void
winui_tag_submenu (widget result, widget label, promise<widget> child) {
  auto& data= winui_tag (result, source_kind::submenu);
  set_label (data, label);
  data.submenu= child;
}

static std::wstring
native_text (string s) {
  return texmacs_utf8_to_wide (cork_to_utf8 (tm_var_encode (s)));
}

std::wstring
winui_menu_overflow_name () {
  return native_text (translate ("Menu")) + L" \u2026";
}

static std::wstring
shortcut_stroke (const std::wstring& stroke) {
  bool ctrl= false, alt= false, shift= false, win= false, hyper_key= false;
  size_t pos= 0;
  while (pos + 2 < stroke.size () && stroke[pos+1] == L'-') {
    wchar_t mod= stroke[pos];
    if (mod == L'C') ctrl= true;
    else if (mod == L'A') alt= true;
    else if (mod == L'S') shift= true;
    else if (mod == L'M') win= true;
    else if (mod == L'H') hyper_key= true;
    else break;
    pos += 2;
  }
  std::wstring key= stroke.substr (pos);
  if (key.size () == 1 && key[0] >= L'A' && key[0] <= L'Z') shift= true;
  else if (key.size () == 1 && key[0] >= L'a' && key[0] <= L'z')
    key[0] -= L'a' - L'A';
  else {
    static const struct { const wchar_t* name; const wchar_t* display; } names[]= {
      {L"return", L"Enter"}, {L"enter", L"Enter"}, {L"escape", L"Esc"},
      {L"backspace", L"Backspace"}, {L"space", L"Space"}, {L"tab", L"Tab"},
      {L"delete", L"Delete"}, {L"insert", L"Insert"}, {L"home", L"Home"},
      {L"end", L"End"}, {L"pageup", L"Page Up"}, {L"pagedown", L"Page Down"},
      {L"left", L"Left"}, {L"right", L"Right"}, {L"up", L"Up"}, {L"down", L"Down"},
      {L"capslock", L"Caps Lock"}, {L"menu", L"Menu"}, {L"pause", L"Pause"}
    };
    for (const auto& entry: names)
      if (key == entry.name) { key= entry.display; break; }
  }
  std::wstring result;
  if (win) result += L"Win+";
  if (ctrl) result += L"Ctrl+";
  if (alt) result += L"Alt+";
  if (shift) result += L"Shift+";
  if (hyper_key) result += L"Hyper+";
  return result + key;
}

static std::wstring
shortcut_text (const std::wstring& binding) {
  std::wstring result;
  for (size_t pos= 0; pos < binding.size (); ) {
    if (binding[pos] == L' ') { result += binding[pos++]; continue; }
    auto end= binding.find (L' ', pos);
    result += shortcut_stroke (binding.substr (pos, end - pos));
    if (end == std::wstring::npos) break;
    pos= end;
  }
  return result;
}

static winui_window_rep*
editor_window (int id) {
  return winui_windows->contains (id) ? winui_windows[id] : nullptr;
}

static winui_menu_item
custom_item (widget w, int id, const std::wstring& name) {
  winui_menu_item item;
  item.type= item_kind::fallback;
  item.label= name + L"\u2026";
  item.fallback= [w, id] (int x, int y) {
    if (auto win= editor_window (id)) win->open_custom_menu (w, x, y);
  };
  return item;
}

static winui_menu menu_items (widget, int, const std::wstring&, bool);
static unsigned icon_theme_revision ();

static void
bind_label (winui_menu_item& item, winui_widget_rep* source, unsigned theme) {
  auto data= source->menu_info;
  item.label= data->artwork ? winui_field_value (data->text) : native_text (data->text);
  item.icon= texmacs_utf8_to_wide (data->icon);
  if (!item.icon.empty ()) item.preview_key= std::to_wstring (theme);
  item.tooltip= occurs ("<less>",data->tooltip) || occurs ("<gtr>",data->tooltip) ?
                winui_field_value (data->tooltip) : native_text (data->tooltip);
  item.enabled= (data->style & WIDGET_STYLE_INERT) == 0;
  widget label= data->graphic;
  if (is_nil (label) && data->artwork) label= widget (source);
  if (!is_nil (label)) {
    item.preview_key= std::to_wstring (reinterpret_cast<uintptr_t> (label.rep));
    item.render_icon= [label] (unsigned dpi,bool dark) { return winui_widget_icon (label,dpi,dark); };
  }
}

static void
bind_toggle (winui_menu_item& item, std::shared_ptr<winui_widget_menu> data, int id) {
  item.checkable= true;
  item.checked= data->checked;
  item.invoke= [data,id] {
    if (!editor_window (id)) return;
    data->checked= !data->checked;
    if (!is_nil (data->action)) data->action (list_object (object (data->checked)));
  };
}

static void
bind_command (winui_menu_item& item, const winui_widget_menu& data, int id) {
  item.shortcut= shortcut_text (texmacs_utf8_to_wide (cork_to_utf8 (data.shortcut)));
  item.checkable= data.prefix != "" || (data.style & WIDGET_STYLE_PRESSED) != 0;
  item.checked= item.checkable && data.prefix != "unchecked";
  item.invoke= [id, action=data.action] () mutable {
    if (auto win= editor_window (id)) {
      // Select the command's document while its flyout still owns native
      // focus. The flyout returns the real keyboard focus after Closed.
      if (win->page.context_menu_owns_focus ()) {
        if (!is_nil (win->kbd_focus)) notify_keyboard_focus (win->kbd_focus, true);
      }
      else SetFocus (win->text_input ? win->text_input : win->hwnd);
      if (!is_nil (action)) action ();
    }
  };
}

static void
bind_submenu (winui_menu_item& item, const winui_widget_menu& data, int id,
              std::wstring name) {
  item.type= item_kind::submenu;
  item.children= [id, promise=data.submenu, name] () mutable {
    auto win= editor_window (id);
    if (!win || is_nil (promise)) return winui_menu {};
    if (!is_nil (win->kbd_focus)) notify_keyboard_focus (win->kbd_focus, true);
    return menu_items (promise (), id, name, false);
  };
}

static void
append_menu (winui_menu& result, winui_widget_rep* w, int id, const std::wstring& parent,
             unsigned theme, bool cell) {
  if (!w) return;
  auto data= w->menu_info;
  if (!data || data->type == source_kind::custom || data->type == source_kind::input ||
      data->type == source_kind::choice) {
    auto name= data && data->tooltip != "" ? native_text (data->tooltip) : parent;
    result.push_back (custom_item (widget (w), id, name));
    return;
  }
  if (data->type == source_kind::row || data->type == source_kind::list) {
    for (int i= 0; i < N(w->children); ++i) append_menu (result,winui_rep (w->children[i]),id,parent,theme,cell);
    return;
  }
  winui_menu_item item;
  if (data->type == source_kind::tile) {
    item.type= item_kind::palette;
    item.columns= max (1,data->columns);
    item.label= parent;
    for (int i= 0; i < N(w->children); ++i) append_menu (item.cells,winui_rep (w->children[i]),id,parent,theme,true);
    if (!item.cells.empty ()) result.push_back (std::move (item));
    return;
  }
  bind_label (item,w,theme);
  if (item.label.empty ()) item.label= item.tooltip;
  if (item.label.empty () && !item.icon.empty ()) {
    url name= tail (url_system_literal (data->icon));
    string title= as_string (unglue (name,N(suffix (name))+1));
    if (starts (title,"tm_")) title= title (3,N(title));
    item.label= winui_field_value (replace (title,"_"," "));
  }
  switch (data->type) {
  case source_kind::separator: item.type= item_kind::separator; break;
  case source_kind::spacer:
    if (!cell) return;
    item.type= item_kind::heading; item.enabled= false;
    break;
  case source_kind::label: case source_kind::heading: item.type= item_kind::heading; break;
  case source_kind::action: bind_command (item,*data,id); break;
  case source_kind::submenu: bind_submenu (item,*data,id,item.label); break;
  case source_kind::toggle: bind_toggle (item,data,id); break;
  default: return;
  }
  result.push_back (std::move (item));
}

static winui_menu
menu_items (widget w, int id, const std::wstring& parent, bool top) {
  winui_menu result;
  if (is_nil (w)) return result;
  auto group= winui_rep (w);
  if (!group) return {};
  if (top) {
    auto info= group->menu_info;
    if (!info || (info->type != source_kind::list && info->type != source_kind::row)) return {};
  }
  append_menu (result,group,id,parent,icon_theme_revision (),false);
  return result;
}

winui_menu
winui_native_menu (widget menu, int id) {
  return menu_items (menu, id, native_text (translate ("Menu")), true);
}

widget
simple_widget_rep::show_popup_menu (widget menu, SI x, SI y) {
  if (!host) return widget ();
  from_document (x,y);
  if (host->hwnd && !host->headless) {
    auto items= menu_items (menu, host->id, native_text (translate ("Menu")), false);
    if (!items.empty () && host->page.show_context_menu (std::move (items),
          host->to_pixels (x), host->page.chrome_pixels () - host->to_pixels (y)))
      return widget ();
  }
  widget contents= popup_widget (menu);
  widget popup= popup_window_widget (contents, "Popup menu");
  host->content_to_screen (x,y);
  set_position (popup,x,y);
  set_visibility (popup,true);
  send_keyboard_focus (this);
  send_mouse_grab (contents,true);
  return popup;
}

static winui_window_rep*
editor_container_window (window owner, widget container) {
  auto win= static_cast<winui_window_rep*> (owner);
  if (!win || win->headless || win->popup || !win->hwnd) return nullptr;
  auto root= winui_rep (win->w);
  if (!root || (win->w != container && (root->kind != winui_kind::window ||
      N(root->children) != 1 || root->children[0] != container))) return nullptr;
  return win;
}

static void
resize_after_chrome_change (winui_window_rep* win, int before) {
  RECT r;
  if (before != win->page.chrome_pixels () && GetClientRect (win->hwnd, &r))
    win->on_resize (r.right, r.bottom);
}

bool
winui_set_editor_menu (window owner, widget container, widget menu, bool visible) {
  auto win= editor_container_window (owner, container);
  if (!win) return false;
  if (visible == win->native_menu_visible && win->native_menu_source == menu)
    return win->page.menu_pixels () != 0;
  win->native_menu_source= menu;
  win->native_menu_visible= visible;
  int before= win->page.chrome_pixels ();
  bool shown= win->page.set_menu (visible ? winui_native_menu (menu, win->id) : winui_menu {});
  resize_after_chrome_change (win, before);
  return shown;
}

static void
bind_field (winui_toolbar_item& item, winui_widget_rep* source, int id) {
  auto data= source->menu_info;
  bool choice= data->type == source_kind::choice;
  item.presentation= choice ? winui_toolbar_item::control::choice :
                              winui_toolbar_item::control::input;
  item.value= winui_field_value (data->text);
  item.editable= data->editable;
  item.width= (double) winui_length (data->width, source->pref_w, data->style) / PIXEL;
  for (int i= 0; i < N(data->choices); ++i)
    item.choices.push_back (winui_field_value (data->choices[i]));
  widget field (data->field);
  item.commit= [field, data, choice, id] (std::wstring value) {
    if (!editor_window (id)) return;
    string result= winui_field_string (value);
    if (choice) {
      // Keep the exact original encoding for translated or verbatim choices.
      for (int i= 0; i < N(data->choices); ++i)
        if (winui_field_value (data->choices[i]) == value) { result= data->choices[i]; break; }
    }
    set_string_input (field, result);
    data->text= result;
    if (!is_nil (data->action)) data->action (list_object (object (result)));
    if (choice) windows_delayed_refresh (1);
  };
  if (!choice)
    item.cancel= [data, id] {
      if (editor_window (id) && !is_nil (data->action))
        data->action (list_object (object (false)));
    };
}

static bool
toolbar_items (winui_widget_rep* w, winui_toolbar& items, int id, unsigned icon_theme,
               bool allow_vertical= false) {
  if (!w) return true;
  auto data= w->menu_info;
  if (!data || data->type == source_kind::custom ||
      (!allow_vertical && data->type == source_kind::list)) {
    if (allow_vertical) return false;
    widget control= widget (w);
    winui_toolbar_item item;
    item.type= item_kind::fallback;
    item.tooltip= data ? native_text (data->tooltip) : L"";
    item.label= item.tooltip.empty () ? native_text (translate ("Options")) : item.tooltip;
    item.preview_key= std::to_wstring (reinterpret_cast<uintptr_t> (control.rep));
    item.render_icon= [control] (unsigned dpi, bool dark) {
      return winui_widget_icon (control, dpi, dark);
    };
    item.fallback= [control, id, title=item.label] (int x, int y) {
      if (auto win= editor_window (id)) win->open_toolbar_tool (control, title, x, y);
    };
    items.push_back (std::move (item));
    return true;
  }
  if (data->type == source_kind::row || (allow_vertical && data->type == source_kind::list)) {
    for (int i= 0; i < N(w->children); ++i)
      if (!toolbar_items (winui_rep (w->children[i]), items, id, icon_theme, allow_vertical)) return false;
    return true;
  }
  winui_toolbar_item item;
  bind_label (item,w,icon_theme);
  switch (data->type) {
  case source_kind::action: bind_command (item, *data, id); break;
  case source_kind::tile: {
    item.type= item_kind::submenu;
    item.label= native_text (translate ("Palette"));
    item.children= [control=widget (w),id,title=item.label] {
      return menu_items (control,id,title,false);
    };
    break;
  }
  case source_kind::submenu:
    bind_submenu (item, *data, id, item.tooltip.empty () ? item.label : item.tooltip);
    break;
  case source_kind::label: case source_kind::heading:
    item.type= item_kind::heading;
    break;
  case source_kind::separator: item.type= item_kind::separator; break;
  case source_kind::spacer:
    if (data->space <= 0) return true;
    item.presentation= winui_toolbar_item::control::spacer;
    item.width= (double) data->space / PIXEL;
    break;
  case source_kind::toggle:
    bind_toggle (item,data,id);
    break;
  case source_kind::input: case source_kind::choice:
    item.label.clear ();
    if (!items.empty () && items.back ().type == item_kind::heading)
      item.label= items.back ().label;
    bind_field (item, w, id);
    break;
  default:
    return false;
  }
  items.push_back (std::move (item));
  return true;
}

static unsigned
icon_theme_revision () {
  static string path;
  static unsigned revision= 0;
  string current= get_env ("TEXMACS_PIXMAP_PATH");
  if (current != path) { path= current; ++revision; }
  return revision;
}

winui_toolbar
winui_native_toolbar (widget source, int id) {
  winui_toolbar items;
  if (!is_nil (source) &&
      !toolbar_items (winui_rep (source), items, id, icon_theme_revision (), true))
    items.clear ();
  return items;
}

bool
winui_set_editor_toolbar (window owner, widget container, int row, widget source,
                          bool visible) {
  auto win= editor_container_window (owner, container);
  if (!win) return false;
  unsigned theme= icon_theme_revision ();
  if (win->toolbar_source[row] == source && win->toolbar_visible[row] == visible &&
      win->toolbar_theme[row] == theme)
    return win->toolbar_handled[row];
  win->toolbar_source[row]= source;
  win->toolbar_visible[row]= visible;
  win->toolbar_theme[row]= theme;
  winui_toolbar items;
  bool supported= visible && !is_nil (source) &&
                  toolbar_items (winui_rep (source), items, win->id, theme);
  if (!supported) items.clear ();
  bool empty= items.empty ();
  int before= win->page.chrome_pixels ();
  bool shown= win->page.set_toolbar (row, std::move (items));
  win->toolbar_handled[row]= !visible || (supported && (empty || shown));
  resize_after_chrome_change (win, before);
  return win->toolbar_handled[row];
}

void
winui_window_rep::open_custom_menu (widget contents, int sx, int sy) {
  if (!hwnd || is_nil (contents)) return;
  open_toolbar_tool (contents, winui_menu_overflow_name (), sx, sy);
}

void
winui_window_rep::close_toolbar_tool () {
  auto child= editor_window (toolbar_tool_id);
  toolbar_tool_id= 0;
  widget wrapper= custom_menu_anchor;
  custom_menu_anchor= widget ();
  if (child && child->toolbar_owner_id == id && !is_nil (wrapper)) {
    child->toolbar_owner_id= 0;
    destroy_window_widget (wrapper);
  }
}

namespace {
  class close_tool_command: public command_rep {
    int owner;
  public:
    explicit close_tool_command (int id): owner (id) {}
    void apply () override {
      if (auto parent= editor_window (owner)) parent->close_toolbar_tool ();
    }
  };
}

void
winui_window_rep::open_toolbar_tool (widget contents, const std::wstring& name, int sx, int sy) {
  if (!hwnd || is_nil (contents)) return;
  close_toolbar_tool ();
  auto control= winui_rep (contents);
  if (!control || control->host) return;
  widget wrapper= plain_window_widget (contents, utf8_to_cork (texmacs_wide_to_utf8 (name)),
                                       tm_new<close_tool_command> (id));
  auto child= winui_rep (wrapper)->host;
  if (!child) return;
  custom_menu_anchor= wrapper;
  toolbar_tool_id= child->id;
  child->toolbar_owner_id= id;
  SetWindowLongPtrW (child->hwnd, GWLP_HWNDPARENT, reinterpret_cast<LONG_PTR> (hwnd));
  child->set_screen_position ({sx, sy});
  child->set_visibility (true);
  child->set_keyboard_focus (contents, true);
}
