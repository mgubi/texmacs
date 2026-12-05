/******************************************************************************
* TeXmacs public widget messages and native window ownership on Windows.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_window.hpp"
#include "winui_widget.hpp"
#include "winui_menu_model.hpp"
#include "gui.hpp"

using coord2 = pair<SI,SI>;
bool winui_present_dialog (widget w);
void winui_dialog_shown (widget w);

winui_widget_rep::winui_widget_rep (winui_kind k, array<widget> content):
  kind (k), children (content) {}

void
winui_widget_rep::attach (winui_window_rep* owner) {
  if (host == owner) return;
  if (host && host->get_mouse_grab (this)) host->release_window_grabs ();
  if (host) host->forget_pointer_target (this);
  if (host && host->kbd_focus.rep == this) host->set_keyboard_focus (this, false);
  host= owner;
  for (int i=0; i<N(children); ++i)
    if (auto node= winui_rep (children[i])) node->attach (owner);
  attached ();
}

void
winui_widget_rep::attached () {}

// A Scheme form often puts the control and its caption in separate cells.
static winui_widget_rep*
form_caption (widget cell) {
  auto node= winui_rep (cell);
  if (!node || node->kind == winui_kind::label) return node;
  if (node->kind != winui_kind::row) return nullptr;
  winui_widget_rep* caption= nullptr;
  for (int i=0; i<N(node->children); ++i) {
    auto child= winui_rep (node->children[i]);
    if (!child || (child->kind == winui_kind::glue && child->background == "")) continue;
    if (caption || child->kind != winui_kind::label) return nullptr;
    caption= child;
  }
  return caption;
}

static void
set_field_label (widget field, string caption) {
  auto input= winui_rep (field);
  if (!input) return;
  if (input->kind == winui_kind::input || input->kind == winui_kind::choice ||
      input->kind == winui_kind::toggle) input->field_label= caption;
  else if (input->kind == winui_kind::refresh || input->kind == winui_kind::resize ||
           input->kind == winui_kind::scroll || input->kind == winui_kind::wrapper ||
           (input->kind == winui_kind::column && N(input->children) == 1)) {
    input->field_label= caption;
    if (N(input->children) == 1) set_field_label (input->children[0],caption);
  }
}

static void
label_field (widget field, widget cell) {
  if (auto caption= form_caption (cell)) set_field_label (field,caption->text);
}

static bool
join_checkbox_caption (widget field, widget cell) {
  auto check= winui_rep (field);
  if (!check || check->kind != winui_kind::toggle || check->text != "") return false;
  auto caption= form_caption (cell);
  if (!caption || caption->text == "") return false;
  check->text= check->menu_info->text= caption->text;
  return true;
}

void
winui_widget_rep::label_form_fields () {
  if (kind == winui_kind::aligned) {
    for (int i=0; i+1<N(children); i+=2) {
      label_field (children[i], children[i+1]);
      label_field (children[i+1], children[i]);
      if (join_checkbox_caption (children[i], children[i+1])) children[i+1]= widget ();
    }
  }
  if (kind == winui_kind::row || kind == winui_kind::column) {
    bool horizontal= kind == winui_kind::row;
    int previous= -1;
    for (int i=0; i<N(children); ++i) {
      auto child= winui_rep (children[i]);
      if (!child) continue;
      if (child->kind == winui_kind::glue && child->background == "") {
        if (horizontal ? child->stretch_x : child->stretch_y) previous= -1;
        continue;
      }
      if (previous >= 0) {
        label_field (children[i], children[previous]);
        if (horizontal && join_checkbox_caption (children[previous], children[i])) {
          for (int j=previous+1; j<=i; ++j) children[j]= widget ();
          previous= -1;
          continue;
        }
      }
      previous= i;
    }
  }
}

void
winui_widget_rep::use_settings_layout () {
  settings_layout= true;
  // Scheme's centered forms nest flexible gutters around both the tabs and
  // their pages. Keep their natural width small enough for compact windows.
  if (kind == winui_kind::row && N(children) >= 3) {
    auto left= winui_rep (children[0]), right= winui_rep (children[N(children)-1]);
    if (left && right && left->kind == winui_kind::glue && right->kind == winui_kind::glue &&
        left->stretch_x && right->stretch_x) {
      for (auto gutter: {left, right}) {
        gutter->min_w= min (gutter->min_w, SI (12 * PIXEL));
        gutter->pref_w= min (gutter->pref_w, SI (12 * PIXEL));
      }
    }
  }
  for (int i=0; i<N(children); ++i)
    if (auto child= winui_rep (children[i])) child->use_settings_layout ();
}

void
winui_widget_rep::set_children (array<widget> content) {
  for (int i=0; i<N(children); ++i) {
    auto node= winui_rep (children[i]);
    if (node && node->host == host && !contains (children[i],content))
      node->attach (nullptr);
  }
  children= content;
  if (field_label != "" && N(children) == 1) set_field_label (children[0],field_label);
  label_form_fields ();
  if (settings_layout) use_settings_layout ();
  for (int i=0; i<N(children); ++i)
    if (auto node= winui_rep (children[i])) node->attach (host);
  changed ();
}

void
winui_widget_rep::changed () {
  if (!host) return;
  host->layout_dirty= true;
  host->invalidate (0,-host->win_h,host->win_w,0);
}

void
winui_widget_rep::cancel_mouse_grab () {}

void
winui_widget_rep::send (slot s, blackbox v) {
  switch (s) {
  case SLOT_IDENTIFIER:
    attach (static_cast<winui_window_rep*> (get_window (open_box<int> (v))));
    return;
  case SLOT_NAME:
    name= open_box<string> (v);
    if (host && kind == winui_kind::window) host->set_name (name);
    return;
  case SLOT_VISIBILITY:
    visible= open_box<bool> (v);
    if (host && kind == winui_kind::window) {
      if (visible && N(children) == 1 && winui_present_dialog (children[0])) return;
      host->set_visibility (visible);
      if (visible && N(children) == 1) winui_dialog_shown (children[0]);
    }
    else changed ();
    return;
  case SLOT_FULL_SCREEN:
    if (host) host->set_full_screen (open_box<bool> (v));
    return;
  case SLOT_ON_TOP:
    if (host) host->set_on_top (open_box<bool> (v));
    return;
  case SLOT_MODIFIED:
    if (host) host->set_modified (open_box<bool> (v));
    return;
  case SLOT_SIZE: {
    auto p= open_box<coord2> (v);
    if (kind == winui_kind::window && host) host->set_size (p.x1,p.x2);
    else arrange ({widget_bounds.x,widget_bounds.y,p.x1,p.x2});
    return;
  }
  case SLOT_POSITION: {
    auto p= open_box<coord2> (v);
    if (kind == winui_kind::window && host) host->set_position (p.x1,p.x2);
    else arrange ({p.x1,p.x2,widget_bounds.w,widget_bounds.h});
    return;
  }
  case SLOT_KEYBOARD_FOCUS:
    if (host) host->set_keyboard_focus (this,open_box<bool> (v));
    return;
  case SLOT_KEYBOARD_FOCUS_ON: {
    auto field= open_box<string> (v);
    if (name == field && host) host->set_keyboard_focus (this,true);
    else for (int i=0; i<N(children); ++i)
      if (!is_nil (children[i])) children[i]->send (s,v);
    return;
  }
  case SLOT_MOUSE_GRAB:
    if (host) host->set_mouse_grab (this,open_box<bool> (v));
    return;
  case SLOT_MOUSE_POINTER: {
    auto p= open_box<pair<string,string>> (v);
    if (host) host->set_mouse_pointer (this,p.x1,p.x2);
    return;
  }
  case SLOT_INVALIDATE: case SLOT_INVALIDATE_ALL:
    if (host) host->invalidate (widget_bounds.x,widget_bounds.y-widget_bounds.h,widget_bounds.x+widget_bounds.w,widget_bounds.y);
    return;
  case SLOT_CURSOR: {
    auto p= open_box<coord2> (v);
    if (host) host->set_input_cursor (this,p.x1,p.x2);
    return;
  }
  case SLOT_REPAINT: {
    auto p= open_box<quintuple<renderer,SI,SI,SI,SI>> (v);
    paint (p.x1,p.x2,p.x3,p.x4,p.x5);
    return;
  }
  case SLOT_UPDATE: case SLOT_REFRESH: case SLOT_DESTROY: {
    auto snapshot= children;
    for (int i=0; i<N(snapshot); ++i)
      if (!is_nil (snapshot[i])) snapshot[i]->send (s,v);
    if (s != SLOT_DESTROY) changed ();
    return;
  }
  default:
    if (N(children) == 1 && !is_nil (children[0])) children[0]->send (s,v);
  }
}

blackbox
winui_widget_rep::query (slot s, int type) {
  switch (s) {
  case SLOT_IDENTIFIER: return close_box (host ? host->id : 0);
  case SLOT_VISIBILITY: return close_box (visible);
  case SLOT_SIZE: {
    SI w= widget_bounds.w, h= widget_bounds.h;
    if (host && kind == winui_kind::window) host->get_size (w,h);
    else if (!host && !w && !h) measure (w,h);
    return close_box (coord2 (w,h));
  }
  case SLOT_POSITION: {
    SI x= widget_bounds.x, y= widget_bounds.y;
    if (host && kind == winui_kind::window) host->get_position (x,y);
    return close_box (coord2 (x,y));
  }
  case SLOT_KEYBOARD_FOCUS: return close_box (host && host->get_keyboard_focus (this));
  case SLOT_MOUSE_GRAB: return close_box (host && host->get_mouse_grab (this));
  case SLOT_INVALID: return close_box (host && host->is_invalid ());
  default:
    if (N(children)==1 && !is_nil (children[0])) return children[0]->query (s,type);
    return widget_rep::query (s,type);
  }
}

widget
winui_widget_rep::read (slot s, blackbox i) {
  if (s == SLOT_WINDOW) return host ? host->w : widget ();
  if (N(children)==1 && !is_nil (children[0])) return children[0]->read (s,i);
  return widget ();
}

void
winui_widget_rep::write (slot s, blackbox i, widget w) {
  if (N(children)==1 && !is_nil (children[0])) children[0]->write (s,i,w);
}

void
winui_widget_rep::notify (slot s, blackbox v) {
  widget_rep::notify (s,v);
}

namespace {
class native_window: public winui_widget_rep {
  command quit;
public:
  native_window (widget contents, command q):
    winui_widget_rep (winui_kind::window), quit (q) { children << contents; }
  void send (slot s, blackbox v) override {
    if (s == SLOT_DESTROY && !is_nil (quit)) { auto close= quit; close (); }
    else winui_widget_rep::send (s,v);
  }
};

bool has_settings_tabs (widget w) {
  auto p= winui_rep (w);
  if (!p || p->kind == winui_kind::document || p->kind == winui_kind::canvas) return false;
  if (p->settings_tabs) return true;
  for (int i=0; i<N(p->children); ++i)
    if (has_settings_tabs (p->children[i])) return true;
  return false;
}

widget make_window (widget contents, string name, command quit, bool popup) {
  widget w= tm_new<native_window> (contents,quit);
  if (has_settings_tabs (contents)) winui_rep (w)->use_settings_layout ();
  SI width=0, height=0, max_w, max_h;
  winui_rep (contents)->measure (width,height);
  gui_maximal_extents (max_w,max_h);
  auto create= popup ? popup_window : plain_window;
  create (w,name,popup ? PIXEL : 80*PIXEL,popup ? PIXEL : 36*PIXEL,
          max (PIXEL,width),max (PIXEL,height),max_w,max_h);
  return w;
}
}

widget plain_window_widget (widget w, string name, command quit) {
  return make_window (w,name,quit,false);
}
widget popup_window_widget (widget w, string name) {
  return make_window (w,name,command (),true);
}
widget tooltip_window_widget (widget w, string name) {
  return make_window (w,name,command (),true);
}
void destroy_window_widget (widget w) {
  auto node= winui_rep (w);
  if (node && node->kind == winui_kind::window && node->host)
    tm_delete (node->host);
}
