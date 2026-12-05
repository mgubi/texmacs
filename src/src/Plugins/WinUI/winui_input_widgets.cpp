/******************************************************************************
 * Native text, password, enumeration and selection widget models.
 * Distributed under the GNU General Public License, version 3 or later.
 ******************************************************************************/
#include <optional>
#include <regex>
#include "winui_widget.hpp"
#include "winui_layout.hpp"
#include "winui_accessory.hpp"
#include "winui_menu_model.hpp"
#include "winui_field_value.hpp"
#include "scheme.hpp"
#include "analyze.hpp"
#include "file.hpp"

using native_kind = winui_accessory::kind;
using menu_kind = winui_widget_menu::kind;

namespace {
class input_rep : public winui_widget_rep {
  command callback;
  string type, serial, width;
  array<string> proposals, completions;
  int history = 0, completion = 0, prefix = 0, caret = 0;
  bool focused = false, done = false, accepted = true;
  bool search_keys () {
    return starts (type, "search") || starts (type, "replace-") || starts (type, "spell");
  }
  bool continuous () { return search_keys () || starts (serial, "form-"); }
  void input_type (string t) {
    int colon = search_forwards (":", 0, t);
    type = colon < 0 ? t : t (colon + 1, N (t));
    name = colon < 0 ? type : t (0, colon);
    int hash = search_forwards ("#", 0, name);
    serial = hash < 0 ? name : name (hash + 1, N (name));
    if (hash >= 0)
      name = name (0, hash);
  }
  void receive (object value) {
    if (!is_nil (callback))
      callback (list_object (value));
  }
  void set_value (string s) {
    text = s;
    caret = N (s);
    if (menu_info)
      menu_info->text = s;
    changed ();
  }
  void edited (std::wstring value) {
    if (!host || (style & WIDGET_STYLE_INERT))
      return;
    auto old = winui_field_value (text);
    size_t a = 0, b = value.size (), c = old.size ();
    while (a < b && a < c && old[a] == value[a])
      ++a;
    if (a == b && a == c)
      return;
    while (b > a && c > a && old[c - 1] == value[b - 1]) {
      --b;
      --c;
    }
    if (a && a < value.size () && value[a] >= 0xdc00 && value[a] <= 0xdfff)
      --a;
    if (b && b < value.size () && value[b] >= 0xdc00 && value[b] <= 0xdfff)
      ++b;
    string key = b > a ? winui_field_string (value.substr (a, b - a)) : string ("backspace");
    accepted = true;
    done = false;
    completions = array<string> ();
    set_value (winui_field_string (value));
    if (changed_text)
      changed_text (text);
    if (continuous ())
      receive (list_object (object (text), object (key)));
  }
  void complete (bool backwards) {
    if (!N (completions)) {
      if (caret != N (text))
        return;
      auto options = proposals;
      if (ends (type, "file") || type == "directory") {
        url dir = (ends (text, "/") || ends (text, "\\")) ? url (text) : head (url (text));
        url search = type == "smart-file" && !is_rooted (dir) ? url ("$TEXMACS_FILE_PATH") : url_here ();
        options = file_completions (search, is_none (dir) ? url_here () : dir);
      }
      completions = close_completions (strip_completions (options, text));
      if (!N (completions))
        return;
      prefix = N (text);
      completion = 0;
    } else
      completion = (completion + (backwards ? N (completions) - 1 : 1)) % N (completions);
    set_value (text (0, prefix) * completions[completion]);
    if (N (completions) == 1)
      completions = array<string> ();
  }
  void pressed (string key) {
    if (style & WIDGET_STYLE_INERT)
      return;
    if (continuous ()) {
      receive (list_object (object (text), object (key)));
      return;
    }
    if (key == "tab" || key == "S-tab") {
      complete (key == "S-tab");
      return;
    }
    completions = array<string> ();
    if (key == "return") {
      accepted = done = true;
      if (submitted)
        submitted (true);
      else
        receive (object (text));
    } else if (key == "escape" || key == "C-g") {
      accepted = false;
      done = true;
      if (submitted)
        submitted (false);
      else
        receive (object (false));
    } else if ((key == "up" || key == "C-p" || key == "down" || key == "C-n") && N (proposals)) {
      history = (history + (key == "up" || key == "C-p" ? 1 : N (proposals) - 1)) % N (proposals);
      set_value (proposals[history]);
    } else if (key == "C-k")
      set_value (text (0, caret));
  }
  void focus (bool on) {
    if (on == focused)
      return;
    focused = on;
    if (on)
      done = false;
    else if (!done && !continuous () && !changed_text && !submitted) {
      done = true;
      accepted = false;
      receive (object (false));
    }
    changed ();
  }

public:
  std::function<void (string)> changed_text;
  std::function<void (bool)> submitted;
  input_rep (command cb, string t, array<string> defs, int flags, string size)
      : winui_widget_rep (winui_kind::input), callback (cb), width (size), proposals (defs) {
    style = flags;
    input_type (t);
    if (N (defs))
      text = defs[0];
    caret = N (text);
    pref_h = 32 * PIXEL;
    pref_w = winui_length (size, 160 * PIXEL, style);
    min_w = 32 * PIXEL;
    stretch_x = ends (size, "w");
    describe_native = [this] (winui_accessory &m) {
      m.type = type == "password" ? native_kind::password : native_kind::text;
      m.text = winui_field_value (text);
      m.name = winui_field_value (name);
      m.focused = focused;
      m.enabled = (style & WIDGET_STYLE_INERT) == 0;
      m.search_keys = search_keys ();
      m.form_input = (starts (serial, "form-") || bool (changed_text)) && !m.search_keys;
      m.spelling = starts (type, "spell");
      m.completion = N (completions) || ends (type, "file") || type == "directory";
      for (int i = 0; !m.completion && i < N (proposals); ++i)
        m.completion = proposals[i] != text && starts (proposals[i], text);
      m.edit = [this] (std::wstring s) { edited (std::move (s)); };
      m.key = [this] (std::wstring k) {
        if (host)
          pressed (winui_field_string (k));
      };
      m.caret = [this] (int at) {
        auto s = winui_field_value (text);
        if (at >= 0 && size_t (at) <= s.size ())
          caret = N (winui_field_string (s.substr (0, at)));
      };
      m.focus = [this] (bool on) {
        if (!host)
          return;
        if (on)
          send_keyboard_focus (this);
        focus (on);
      };
    };
  }
  void notify (slot s, blackbox v) override {
    if (s == SLOT_KEYBOARD_FOCUS)
      focus (open_box<bool> (v));
    winui_widget_rep::notify (s, v);
  }
  void send (slot s, blackbox v) override {
    switch (s.sid) {
    case SLOT_STRING_INPUT: {
      auto value = open_box<string> (v);
      accepted = value != "#f";
      set_value (value);
      return;
    }
    case SLOT_INPUT_TYPE:
      input_type (open_box<string> (v));
      changed ();
      return;
    case SLOT_INPUT_PROPOSAL:
      proposals << open_box<string> (v);
      return;
    case SLOT_KEYBOARD_FOCUS_ON: {
      auto field = open_box<string> (v);
      if (field == name || field == serial || field == type)
        send_keyboard_focus (this);
      return;
    }
    case SLOT_KEYBOARD:
      pressed (open_box<pair<string, time_t>> (v).x1);
      return;
    default:
      winui_widget_rep::send (s, v);
    }
  }
  blackbox query (slot s, int typ) override {
    if (s == SLOT_STRING_INPUT)
      return close_box (accepted ? scm_quote (text) : string ("#f"));
    return winui_widget_rep::query (s, typ);
  }
};

class enum_rep : public winui_widget_rep {
public:
  enum_rep (command cb, array<string> vals, string val, int flags, string width)
      : winui_widget_rep (winui_kind::choice) {
    style = flags;
    text = val;
    pref_w = winui_length (width, 140 * PIXEL, style);
    pref_h = 32 * PIXEL;
    stretch_x = ends (width, "w");
    auto &info = winui_tag (this, menu_kind::choice);
    info.text = text;
    info.style = style;
    info.width = width;
    info.action = cb;
    info.field = this;
    int n = N (vals);
    info.editable = !n || val == "" || vals[n - 1] == "";
    info.choices = n && vals[n - 1] == "" ? range (vals, 0, n - 1) : vals;
    describe_native = [this] (winui_accessory &m) {
      m.type = native_kind::combo;
      m.name = winui_field_value (name);
      m.text = winui_field_value (text);
      m.enabled = (style & WIDGET_STYLE_INERT) == 0;
      m.editable = menu_info->editable;
      for (int i = 0; i < N (menu_info->choices); ++i)
        m.choices.push_back (winui_field_value (menu_info->choices[i]));
      m.edit = [this] (std::wstring value) {
        if (!host)
          return;
        string v = winui_field_string (value);
        for (int i = 0; i < N (menu_info->choices); ++i)
          if (value == winui_field_value (menu_info->choices[i])) {
            v = menu_info->choices[i];
            break;
          }
        text = menu_info->text = v;
        changed ();
        if (!is_nil (menu_info->action))
          menu_info->action (list_object (object (v)));
      };
    };
  }
  void send (slot s, blackbox v) override {
    if (s == SLOT_STRING_INPUT) {
      text = menu_info->text = open_box<string> (v);
      changed ();
    } else
      winui_widget_rep::send (s, v);
  }
  blackbox query (slot s, int id) override {
    if (s == SLOT_STRING_INPUT)
      return close_box (scm_quote (text));
    return winui_widget_rep::query (s, id);
  }
};

class choice_list_rep : public winui_widget_rep {
  command cb;
  array<string> values, selected;
  bool multiple;

public:
  std::optional<string> filter;
  choice_list_rep (command cmd, array<string> vals, array<string> initial, bool multi, int flags)
      : winui_widget_rep (winui_kind::choice), cb (cmd), values (vals), selected (initial),
        multiple (multi) {
    style = flags;
    pref_w = 200 * PIXEL;
    pref_h = min (10, max (2, N (vals))) * 28 * PIXEL;
    stretch_x = stretch_y = true;
    describe_native = [this] (winui_accessory &m) {
      m.type = native_kind::list;
      m.name = L"Choices";
      m.multiple = multiple;
      m.enabled = (style & WIDGET_STYLE_INERT) == 0;
      std::vector<int> indices;
      std::wregex expression;
      bool restrict_choices = filter && *filter != "";
      if (restrict_choices)
        try {
          expression = std::wregex (winui_field_value (*filter));
        } catch (std::regex_error const &) {
          return;
        }
      for (int i = 0; i < N (values); ++i) {
        auto value = winui_field_value (values[i]);
        if (restrict_choices && !std::regex_search (value, expression))
          continue;
        for (int j = 0; j < N (selected); ++j)
          if (values[i] == selected[j]) {
            m.selection.push_back (int (indices.size ()));
            break;
          }
        indices.push_back (i);
        m.choices.push_back (std::move (value));
      }
      m.select = [this, indices = std::move (indices)] (std::vector<int> choice) {
        if (!host || (!multiple && choice.empty ()))
          return;
        selected = array<string> ();
        for (int i : choice)
          if (i >= 0 && size_t (i) < indices.size ())
            selected << values[indices[i]];
        changed ();
        if (is_nil (cb))
          return;
        if (multiple) {
          object a = null_object ();
          for (int i = N (selected) - 1; i >= 0; --i)
            a = cons (object (selected[i]), a);
          cb (list_object (a));
        } else if (N (selected)) {
          object answer (selected[0]);
          cb (filter ? list_object (answer, object (*filter)) : list_object (answer));
        }
      };
    };
  }
};
} // namespace

widget input_text_widget (command cb, string type, array<string> choices, int style, string width) {
  auto w = tm_new<input_rep> (cb, type, choices, style, width);
  if (type == "string" && N (choices) <= 1) {
    auto &d = winui_tag (w, menu_kind::input);
    d.text = w->text;
    d.action = cb;
    d.width = width;
    d.style = style;
    d.field = w;
  }
  return w;
}
widget winui_dialog_input (std::function<void (bool)> submitted) {
  auto w = tm_new<input_rep> (command (), "string", array<string> (), 0, "1w");
  w->submitted = std::move (submitted);
  return w;
}
widget enum_widget (command cb, array<string> vals, string val, int style, string width) {
  return tm_new<enum_rep> (cb, vals, val, style, width);
}
widget choice_widget (command cb, array<string> vals, string val, int style) {
  array<string> a;
  a << val;
  return tm_new<choice_list_rep> (cb, vals, a, false, style);
}
widget choice_widget (command cb, array<string> vals, array<string> sel, int style) {
  return tm_new<choice_list_rep> (cb, vals, sel, true, style);
}
widget choice_widget (command cb, array<string> vals, string val, string filter) {
  array<string> sel;
  sel << val;
  widget list = tm_new<choice_list_rep> (cb, vals, sel, false, 0);
  auto choices = static_cast<choice_list_rep *> (list.rep);
  choices->filter = filter;
  array<string> initial;
  initial << filter;
  auto field = tm_new<input_rep> (command (), "Filter:string", initial, 0, "1w");
  field->changed_text = [list, choices] (string value) {
    choices->filter = value;
    choices->changed ();
  };
  array<widget> a;
  a << widget (field) << list;
  return vertical_list (a);
}
