/******************************************************************************
* Document window, editor canvas, tool panels and interactive status bar.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_window.hpp"
#include "winui_widget.hpp"
#include "winui_menu_model.hpp"
#include "winui_accessory.hpp"
#include "dictionary.hpp"

namespace {
// Indices correspond to the public texmacs_widget visibility mask.
const slot_id visibility_slots[]= {
  SLOT_HEADER_VISIBILITY, SLOT_MAIN_ICONS_VISIBILITY, SLOT_MODE_ICONS_VISIBILITY,
  SLOT_FOCUS_ICONS_VISIBILITY, SLOT_USER_ICONS_VISIBILITY, SLOT_FOOTER_VISIBILITY,
  SLOT_SIDE_TOOLS_VISIBILITY, SLOT_LEFT_TOOLS_VISIBILITY,
  SLOT_BOTTOM_TOOLS_VISIBILITY, SLOT_EXTRA_TOOLS_VISIBILITY
};
const slot_id content_slots[]= {
  SLOT_MAIN_MENU, SLOT_MAIN_ICONS, SLOT_MODE_ICONS, SLOT_FOCUS_ICONS,
  SLOT_USER_ICONS, SLOT_SCROLLABLE, SLOT_SIDE_TOOLS, SLOT_LEFT_TOOLS,
  SLOT_BOTTOM_TOOLS, SLOT_EXTRA_TOOLS
};

int index_of (slot s, const slot_id (&slots)[10]) {
  for (int i=0; i<10; ++i) if (s == slots[i]) return i;
  return -1;
}

class document_widget: public winui_widget_rep {
  int mask;
  command quit;
  widget parts[10], footer, status[2], prompt, input;
  bool interactive= false;

  bool enabled (int i) const { return (mask & (1 << i)) != 0; }
  bool has_panel (int i) const { return enabled (i) && !is_nil (parts[i]); }

  void chrome (int index) {
    if (!host) return;
    if (!index) winui_set_editor_menu (host,this,parts[0],enabled(0));
    else winui_set_editor_toolbar (host,this,index-1,parts[index],enabled(0) && enabled(index));
  }

  void refresh_footer () {
    array<widget> line;
    if (interactive) {
      if (!is_nil (prompt)) line << prompt;
      if (!is_nil (input)) line << input;
    }
    else line << status[0] << glue_widget (true,false,0,24*PIXEL) << status[1];
    winui_rep (footer)->set_children (line);
  }

  void refresh_children () {
    array<widget> list;
    list << parts[5];
    for (int i=6; i<10; ++i) if (has_panel (i)) list << parts[i];
    if (interactive || enabled(5)) list << footer;
    set_children (list);
  }

  void set_status (int side, string value) {
    auto label= winui_rep (status[side]);
    if (label->text == value) return;
    label->text= value;
    label->menu_info->text= value;
    label->changed ();
  }

public:
  document_widget (int flags, command q):
    winui_widget_rep (winui_kind::document), mask (flags), quit (q) {
    parts[5]= glue_widget ();
    footer= horizontal_list (array<widget> ());
    winui_rep (footer)->describe_native= [] (winui_accessory& m) {
      m.type= winui_accessory::kind::background;
      m.name= L"TeXmacsStatus";
    };
    status[0]= text_widget (translate ("Welcome to TeXmacs!"),0,black);
    status[1]= text_widget ("TeXmacs " TEXMACS_VERSION,0,black);
    refresh_footer ();
    refresh_children ();
    stretch_x= stretch_y= true;
  }

  void attached () override {
    for (int i=0; i<5; ++i) chrome (i);
  }

  void measure (SI& w, SI& h) override {
    if (mask) { w=800*PIXEL; h=600*PIXEL; }
    else winui_rep (parts[5])->measure (w,h);
  }

  void arrange (winui_frame bounds) override {
    widget_bounds= bounds;
    auto remaining= bounds;
    auto take_panel= [&] (widget w, int side) {
      auto node= winui_rep (w);
      SI width=0, height=0;
      node->measure (width,height);
      auto area= remaining;
      if (side == 6 || side == 7) {
        area.w= min (max (0,width),remaining.w/2);
        remaining.w-= area.w;
        if (side == 6) area.x+= remaining.w;
        else remaining.x+= area.w;
      }
      else {
        SI wanted= side == 5 ? max (24*PIXEL,height) : height;
        area.h= min (max (0,wanted),side == 5 ? remaining.h : remaining.h/2);
        remaining.h-= area.h;
        area.y-= remaining.h;
      }
      node->arrange (area);
    };
    if (interactive || enabled(5)) take_panel (footer,5);
    for (int i=9; i>=6; --i) if (has_panel (i)) take_panel (parts[i],i);
    winui_rep (parts[5])->arrange (remaining);
  }

  void send (slot s, blackbox v) override {
    int index= index_of (s,visibility_slots);
    if (index >= 0) {
      bool on= open_box<bool> (v);
      if (enabled(index) == on) return;
      if (on) mask |= 1 << index;
      else mask &= ~(1 << index);
      if (!index) attached ();
      else if (index < 5) chrome (index);
      else refresh_children ();
      return;
    }
    switch (s) {
    case SLOT_NAME: {
      name= open_box<string> (v);
      auto root= host ? winui_rep (host->w) : nullptr;
      if (root && (root == this || (root->kind == winui_kind::window &&
          N(root->children) == 1 && root->children[0].rep == this))) host->set_name (name);
      return;
    }
    case SLOT_LEFT_FOOTER: case SLOT_RIGHT_FOOTER:
      set_status (s == SLOT_RIGHT_FOOTER,open_box<string> (v)); return;
    case SLOT_INTERACTIVE_MODE: {
      bool on= open_box<bool> (v);
      if (on == interactive) return;
      interactive= on;
      refresh_footer ();
      refresh_children ();
      widget focus= on ? input : parts[5];
      if (!is_nil (focus) && host) send_keyboard_focus (focus);
      return;
    }
    case SLOT_KEYBOARD_FOCUS: case SLOT_MOUSE_GRAB: case SLOT_MOUSE_POINTER:
    case SLOT_EXTENTS: case SLOT_SCROLL_POSITION: case SLOT_SCROLLBARS_VISIBILITY:
    case SLOT_ZOOM_FACTOR: case SLOT_CURSOR: case SLOT_KEYBOARD:
      parts[5]->send (s,v); return;
    case SLOT_DESTROY:
      if (!is_nil (quit)) { auto close= quit; close (); }
      return;
    default: winui_widget_rep::send (s,v);
    }
  }

  blackbox query (slot s, int type) override {
    int index= index_of (s,visibility_slots);
    if (index >= 0) return close_box (enabled (index));
    switch (s) {
    case SLOT_INTERACTIVE_MODE: return close_box (interactive);
    case SLOT_INTERACTIVE_INPUT: return close_box (is_nil (input) ? string ("#f") : get_string_input (input));
    case SLOT_KEYBOARD_FOCUS: case SLOT_MOUSE_GRAB:
    case SLOT_EXTENTS: case SLOT_VISIBLE_PART: case SLOT_SCROLL_POSITION:
      return parts[5]->query (s,type);
    default: return winui_widget_rep::query (s,type);
    }
  }

  widget read (slot s, blackbox index) override {
    if (s == SLOT_CANVAS || s == SLOT_SCROLLABLE) return parts[5];
    return winui_widget_rep::read (s,index);
  }

  void write (slot s, blackbox index, widget w) override {
    int i= index_of (s,content_slots);
    if (i >= 0) {
      if (w == parts[i]) return;
      parts[i]= i == 5 && is_nil (w) ? glue_widget () : w;
      if (i<5) chrome (i);
      else refresh_children ();
    }
    else if (s == SLOT_INTERACTIVE_PROMPT || s == SLOT_INTERACTIVE_INPUT) {
      (s == SLOT_INTERACTIVE_PROMPT ? prompt : input)= w;
      if (interactive) refresh_footer ();
    }
    else winui_widget_rep::write (s,index,w);
  }
};
}

widget texmacs_widget (int mask, command quit) {
  return tm_new<document_widget> (mask,quit);
}
