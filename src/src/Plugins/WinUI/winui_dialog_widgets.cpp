/******************************************************************************
 * WinUI implementations of the public TeXmacs dialog widget protocol.
 * Distributed under the GNU General Public License, version 3 or later.
 ******************************************************************************/
#include "winui_gui.hpp"
#include "winui_widget.hpp"
#include "winui_field_value.hpp"
#include "winui_print.hpp"
#include "brush.hpp"
#include "dictionary.hpp"
#include "analyze.hpp"
#include "file.hpp"
#include "scheme.hpp"

widget winui_dialog_input (std::function<void (bool)> submit);
bool winui_pick_file (string, string, string, url, std::function<void (url, object)>);

namespace {
class button_command : public command_rep {
  std::function<void ()> action;

public:
  explicit button_command (std::function<void ()> f) : action (std::move (f)) {}
  void apply () override { action (); }
};

class dialog_rep : public winui_widget_rep {
protected:
  command callback;
  std::shared_ptr<int> lifetime = std::make_shared<int> (0);
  explicit dialog_rep (command cb) : winui_widget_rep (winui_kind::column), callback (cb) {}
  widget button (string caption, std::function<void ()> action) {
    std::weak_ptr<int> alive = lifetime;
    command click = tm_new<button_command> ([alive, action = std::move (action)] {
      if (alive.lock ())
        action ();
    });
    return menu_button (text_widget (translate (caption), 0, black), click);
  }
  widget input (std::function<void (bool)> submit) {
    std::weak_ptr<int> alive = lifetime;
    return winui_dialog_input ([alive, submit = std::move (submit)] (bool ok) {
      if (alive.lock ())
        submit (ok);
    });
  }

public:
  virtual bool present () { return false; }
  virtual void shown () {}
};

class form_rep : public dialog_rep {
  array<widget> fields;
  bool accepted = true, finished = false;
  void finish (bool ok) {
    if (finished)
      return;
    finished = true;
    accepted = ok;
    if (!is_nil (callback))
      callback ();
  }

public:
  form_rep (command cb, array<string> prompts) : dialog_rep (cb) {
    array<widget> captions;
    for (int i = 0; i < N (prompts); ++i) {
      captions << text_widget (prompts[i], 0, black);
      fields << input ([this, i] (bool ok) {
        if (ok && i + 1 < N (fields))
          send_keyboard_focus (fields[i + 1]);
        else
          finish (ok);
      });
    }
    children << aligned_widget (captions, fields, 10 * PIXEL, 5 * PIXEL, 10 * PIXEL, 10 * PIXEL);
    array<widget> buttons;
    buttons << glue_widget (true, false) << button ("Cancel", [this] { finish (false); })
            << button ("Ok", [this] { finish (true); });
    children << horizontal_list (buttons);
  }
  widget read (slot s, blackbox i) override {
    if (s == SLOT_FORM_FIELD) {
      int at = open_box<int> (i);
      return at >= 0 && at < N (fields) ? fields[at] : widget ();
    }
    return dialog_rep::read (s, i);
  }
  blackbox query (slot s, int typ) override {
    if (s == SLOT_STRING_INPUT)
      return close_box (accepted && N (fields) ? get_string_input (fields[0]) : string ("#f"));
    return dialog_rep::query (s, typ);
  }
  void send (slot s, blackbox v) override {
    if (s == SLOT_DESTROY)
      finish (false);
    else
      dialog_rep::send (s, v);
  }
};

string field_value (widget w) {
  string value = get_string_input (w);
  return is_quoted (value) ? scm_unquote (value) : string ("");
}
url chooser_path (string s) {
  if (starts (s, "tmfs:") || occurs ("://", s))
    return url (s);
  return url_system_literal (s);
}
class chooser_rep : public dialog_rep {
  string type, prompt, result = "#f";
  widget directory, file;
  array<widget> image_fields;
  bool finished = false;
  url path () {
    url dir = chooser_path (field_value (directory));
    string filename = field_value (file);
    return type == "directory" || filename == "" ? dir : dir * chooser_path (filename);
  }
  void finish (bool ok) {
    if (finished)
      return;
    if (ok) {
      url chosen = path ();
      if (is_none (chosen))
        return;
      bool remote = is_rooted_tmfs (chosen) || is_rooted_web (chosen);
      result = string (remote ? "(string->url " : "(system-literal->url ") *
               scm_quote (as_string (chosen)) * ")";
      if (type == "image") {
        result = "(list " * result;
        for (int i = 0; i < N (image_fields); ++i)
          result << " " << get_string_input (image_fields[i]);
        result << ")";
      }
    }
    finished = true;
    if (!is_nil (callback))
      callback ();
  }
  url suggested_path () {
    url suggested= path ();
    if (field_value (file) == "" && field_value (directory) == ".") return url_none ();
    if (type == "directory" || field_value (file) == "")
      return suggested * url ("untitled");
    return suggested;
  }
  void choose (url chosen, object arg) {
    set_string_input (directory, as_string (type == "directory" ? chosen : head (chosen)));
    set_string_input (file, as_string (tail (chosen)));
    if (type == "image") {
      array<object> values= as_array_object (arg);
      for (int i= 0; i < N(image_fields) && i+1 < N(values); ++i)
        set_string_input (image_fields[i], as_string (values[i+1]));
    }
  }
  void browse () {
    url suggested= suggested_path ();
    if (is_rooted_tmfs (suggested) || is_rooted_web (suggested)) suggested= url_none ();
    widget keep= this;
    winui_pick_file (host ? host->title : string ("File"), type, prompt, suggested,
                     [this] (url chosen, object arg) { choose (chosen,arg); });
  }

public:
  chooser_rep (command cb, string t, string p) : dialog_rep (cb), type (t), prompt (p) {
    array<widget> caps, fields;
    auto submit = [this] (bool ok) { finish (ok); };
    directory = input (submit);
    file = input (submit);
    set_string_input (directory, as_string (url_pwd ()));
    caps << text_widget (translate ("Directory"), 0, black);
    fields << directory;
    if (type != "directory") {
      caps << text_widget (translate ("File"), 0, black);
      fields << file;
    }
    if (type == "image") {
      for (auto label : {"Width", "Height", "X-position", "Y-position"}) {
        widget value = input (submit);
        caps << text_widget (translate (label), 0, black);
        fields << value;
        image_fields << value;
      }
    }
    children << aligned_widget (caps, fields, 10 * PIXEL, 5 * PIXEL, 10 * PIXEL, 10 * PIXEL);
    array<widget> buttons;
    buttons << button ("Browse", [this] { browse (); }) << glue_widget (true, false)
            << button ("Cancel", [this] { finish (false); }) << button ("Ok", [this] { finish (true); });
    children << horizontal_list (buttons);
  }
  bool present () override {
    widget keep= this;
    bool handled= winui_pick_file (host->title, type, prompt, suggested_path (),
      [this] (url chosen, object arg) { choose (chosen,arg); finish (true); });
    if (handled && !finished) finish (false);
    return handled;
  }
  void send (slot s, blackbox v) override {
    if (s == SLOT_FILE || s == SLOT_DIRECTORY)
      set_string_input (s == SLOT_FILE ? file : directory, open_box<string> (v));
    else if (s == SLOT_DESTROY)
      finish (false);
    else
      dialog_rep::send (s, v);
  }
  widget read (slot s, blackbox v) override {
    if (s == SLOT_FILE || s == SLOT_DIRECTORY)
      return s == SLOT_FILE ? file : directory;
    if (s == SLOT_FORM_FIELD)
      return file;
    return dialog_rep::read (s, v);
  }
  blackbox query (slot s, int id) override {
    if (s == SLOT_STRING_INPUT)
      return close_box (result);
    return dialog_rep::query (s, id);
  }
};

class printer_rep : public dialog_rep {
  url document;

public:
  printer_rep (command cb, url u) : dialog_rep (cb), document (u) {
    // This form is visible only when the system picker or the print job fails.
    children << text_widget (translate ("Could not print the document"), 0, black);
    array<widget> actions;
    actions << button ("Cancel", [this] { if (!is_nil (callback)) callback (); })
            << button ("Print", [this] { present (); });
    children << horizontal_list (actions);
  }
  bool present () override {
    widget keep = this;
    auto owner= host->gui->focus_window;
    int status= winui_print_dialog (owner ? owner->hwnd : host->hwnd,
      texmacs_utf8_to_wide (concretize (document)), winui_field_value (host->title));
    if (status >= 0 && !is_nil (callback))
      callback ();
    return status >= 0;
  }
};

class color_rep : public dialog_rep {
  array<tree> proposals;
  bool background_picker, pending = false;
  int modal_owner= 0, modal_id= 0;
  void release_owner () {
    if (modal_owner && winui_windows->contains (modal_owner))
      winui_windows[modal_owner]->modal_children.erase (modal_id);
    modal_owner= 0;
  }
  string title () { return translate (background_picker ? "Background" : "Color"); }

public:
  color_rep (command cb, bool bg, array<tree> p) : dialog_rep (cb), proposals (copy (p)), background_picker (bg) {
    if (bg) {
      url directory= "$TEXMACS_PATH/misc/patterns";
      bool failed;
      auto files= read_directory (directory,failed);
      for (int i=0; !failed && i<N(files); ++i) {
        if (!ends(files[i],".png")) continue;
        tree pattern (_PATTERN,as_string(directory * files[i]),"","");
        if (!contains(pattern,proposals)) proposals << pattern;
      }
    }
    children << button (bg ? "Background" : "Color", [this] { shown (); });
  }
  ~color_rep () { release_owner (); }
  bool present () override {
    auto owner= host->gui->focus_window;
    return owner && owner != host && show_picker (owner);
  }
  void shown () override { show_picker (host); }
  bool show_picker (winui_window_rep* owner) {
    if (pending) return true;
    if (!owner || !owner->hwnd) return false;
    winui_prompt dialog;
    dialog.type = winui_prompt::kind::color;
    dialog.title = winui_field_value (host->title == "" ? title () : host->title);
    dialog.primary = winui_field_value (translate ("Ok"));
    dialog.close = winui_field_value (translate ("Cancel"));
    for (int i = 0; i < N (proposals); ++i) {
      tree t = proposals[i];
      string value = is_atomic (t) ? t->label : N (t) && is_atomic (t[0]) ? t[0]->label : as_string (L (t));
      int r = 0, g = 0, b = 0, a = 255;
      bool color = is_atomic (t) && is_color_name (value);
      if (color)
        get_rgb_color (named_color (value), r, g, b, a);
      unsigned rgba = (unsigned (r) << 24) | (unsigned (g) << 16) | (unsigned (b) << 8) | unsigned (a);
      winui_prompt::preset preset {winui_field_value (value), color, rgba, {}};
      if (is_func (t, _PATTERN) && N(t) && is_atomic (t[0])) {
        url source= url_system (value);
        preset.name= winui_field_value (as_string (tail (source)));
        if (!is_rooted (source) || is_rooted (source, "default") || is_rooted (source, "file")) {
          url file= brush (t)->get_pattern_url ();
          if ((is_rooted (file, "default") || is_rooted (file, "file")) && is_regular (file))
            preset.image_path= texmacs_utf8_to_wide (concretize (file));
        }
      }
      dialog.presets.push_back (std::move (preset));
      if (i == 0 && color)
        dialog.rgba = rgba;
    }
    std::weak_ptr<int> alive = lifetime;
    auto reply = [this, alive] (object arg) {
      if (!alive.lock () || !pending)
        return;
      widget keep= this;
      pending = false;
      release_owner ();
      if (!is_nil (callback))
        callback (list_object (arg));
    };
    dialog.select = [reply, values = proposals] (unsigned i) mutable {
      if (i < unsigned (N (values)))
        reply (object (values[i]));
    };
    dialog.answer = [reply] (std::wstring s) { reply (object (tree (winui_field_string (s)))); };
    dialog.cancel = [reply] { reply (object (false)); };
    auto cancelled= dialog.cancel;
    pending= owner->page.show_prompt (std::move (dialog));
    if (pending && owner != host) {
      modal_owner= owner->id; modal_id= host->id;
      owner->modal_children[modal_id]= std::move (cancelled);
    }
    return pending;
  }
};
} // namespace

bool winui_present_dialog (widget w) {
  auto dialog= dynamic_cast<dialog_rep*> (w.rep);
  return dialog && dialog->present ();
}
void winui_dialog_shown (widget w) {
  if (auto dialog = dynamic_cast<dialog_rep *> (w.rep))
    dialog->shown ();
}
widget inputs_list_widget (command cb, array<string> labels) {
  return tm_new<form_rep> (cb, labels);
}
widget file_chooser_widget (command cb, string type, string prompt) {
  return tm_new<chooser_rep> (cb, type, prompt);
}
widget color_picker_widget (command cb, bool bg, array<tree> proposals) {
  return tm_new<color_rep> (cb, bg, proposals);
}
widget printer_widget (command cb, url file) {
  return tm_new<printer_rep> (cb, file);
}
