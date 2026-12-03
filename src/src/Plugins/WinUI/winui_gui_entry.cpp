/******************************************************************************
* MODULE     : winui_gui_entry.cpp
* DESCRIPTION: the entry points of Graphics/Gui/gui.hpp, for the WinUI port
* COPYRIGHT  : (C) 2026  TeXmacs Upsilon contributors
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "config.h"

#if defined (WINUI_TEXMACS)

#include "winrt_includes.hpp"
#include <shlobj.h>
#include <shobjidl.h>
#include "winui_gui.hpp"
#include "boot.hpp"
#include "winui_print.hpp"
#include "gui.hpp"
#include "message.hpp"
#include "iterator.hpp"
#include "font.hpp"
#include "analyze.hpp"
#include "scheme.hpp"
#include "file.hpp"
#include "convert.hpp"
#include "dictionary.hpp"
#include "colors.hpp"
#include "image_files.hpp"
#include "editor.hpp"
#include "sys_utils.hpp"
#include "windows64_encoding.hpp"
#include "winui_texmacs.hpp"

int nr_windows= 0;
bool char_clip= true;
font the_default_wait_font;
static string interface_font;

void
gui_open (int& argc, char** argv) {
  (void) argc; (void) argv;
  if (the_winui_gui) return;
  SetProcessDpiAwarenessContext (DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2);
  winrt::init_apartment (is_headless () ? winrt::apartment_type::multi_threaded :
                                          winrt::apartment_type::single_threaded);
  initialize_colors ();
  tm_new<winui_gui_rep> ();
}

void
gui_interpose (void (*routine) ()) {
  if (the_winui_gui) the_winui_gui->interpose= routine;
}

void
gui_start_loop () {
  if (the_winui_gui) the_winui_gui->event_loop ();
}

void
gui_close () {
  if (!the_winui_gui) return;
  the_winui_gui->dismiss_balloon ();
  array<int> ids;
  for (iterator<int> it= iterate (winui_windows); it->busy (); )
    ids << it->next ();
  for (int i= 0; i < N(ids); ++i)
    if (winui_windows->contains (ids[i])) tm_delete (winui_windows[ids[i]]);
  tm_delete (the_winui_gui);
  winui_surface::shutdown ();
  winrt::uninit_apartment ();
}

void
gui_root_extents (SI& width, SI& height) {
  if (the_winui_gui) the_winui_gui->get_extents (width, height);
  else {
    width= 800 * PIXEL;
    height= 600 * PIXEL;
  }
}

void
gui_maximal_extents (SI& width, SI& height) {
  gui_root_extents (width, height);
}

void
gui_refresh () {
  array<int> ids;
  for (iterator<int> it= iterate (winui_windows); it->busy (); ) ids << it->next ();
  for (int i= 0; i < N(ids); ++i)
    if (winui_windows->contains (ids[i])) send_update (winui_windows[ids[i]]->w);
}

string
gui_version () {
  return "winui";
}

void
set_default_font (string name) {
  interface_font= name;
}

font
get_default_font (bool tt, bool mini, bool bold) {
  // Typeset interface artwork uses the default TeXmacs shrinking factor.
  string family= tt? "Consolas": "Segoe UI";
  int size= mini? 8: 11, dpi= 300;
  if (N(interface_font)) {
    int split= search_forwards ("@", interface_font);
    int last= split < 0? N(interface_font): split;
    int start= last;
    while (start > 0 && is_digit (interface_font[start-1])) --start;
    if (start > 0) family= interface_font (0, start);
    if (start < last) {
      int requested= as_int (interface_font (start, last));
      if (requested > 0) size= mini? max (1, 3 * requested / 4): requested;
    }
    if (split >= 0) {
      int requested= as_int (interface_font (split+1, N(interface_font)));
      if (requested > 0) dpi= requested;
    }
  }
  font fn= smart_font (family, tt? "tt": "ss", bold? "bold": "medium",
                       "right", size, dpi);
  if (!mini && !tt && !bold) the_default_wait_font= fn;
  return fn;
}

void
beep () { MessageBeep (MB_OK); }

void
needs_update () {
  if (the_winui_gui) the_winui_gui->need_update ();
}

bool
check_event (int type) {
  return the_winui_gui && the_winui_gui->check_event (type);
}

void
image_gc (string name) { (void) name; }

void
show_help_balloon (widget balloon, SI x, SI y) {
  if (the_winui_gui) the_winui_gui->show_help_balloon (balloon, x, y);
}

void
show_wait_indicator (widget w, string message, string arg) {
  if (the_winui_gui) the_winui_gui->show_wait_indicator (w, message, arg);
}

void
external_event (string type, time_t t) {
  if (!the_winui_gui || !the_winui_gui->focus_window) return;
  widget focused= the_winui_gui->focus_window->kbd_focus;
  if (!is_nil (focused)) send_keyboard (focused, type, t);
}

bool
set_selection (string key, tree t, string s, string sv, string sh, string format) {
  return the_winui_gui && the_winui_gui->set_selection (key, t, s, sv, sh, format);
}

bool
get_selection (string key, tree& t, string& s, string format) {
  return the_winui_gui && the_winui_gui->get_selection (key, t, s, format);
}

void
clear_selection (string key) {
  if (the_winui_gui) the_winui_gui->clear_selection (key);
}

bool
winui_print_buffer (editor_rep* ed, string first, string last) {
  if (get_printing_cmd () != get_printing_default ()) return false;
  url file= url_temp (".pdf");
  if (!ed->print_doc (file, false, as_int (first), as_int (last)))
    ed->set_message ("Could not print: the document could not be written", "print buffer");
  else {
    auto owner= the_winui_gui ? the_winui_gui->focus_window : nullptr;
    int result= is_headless () || !the_winui_gui ? -1 :
      winui_print_dialog (owner ? owner->hwnd : nullptr,
                          texmacs_utf8_to_wide (concretize (file)),
                          texmacs_utf8_to_wide (as_string (tail (ed->get_name ()))));
    if (result > 0) ed->set_message ("Done printing", "print buffer");
    else if (result < 0) ed->set_message ("Could not print the document", "print buffer");
  }
  ::remove (file);
  return true;
}

bool
winui_interactive_prompt (widget base, object callback, string prompt,
                          string type, array<string> choices) {
  if (type != "color" && type != "message" &&
      !(type == "question" && get_preference ("interactive questions") == "popup"))
    return false;
  if (is_headless () || !the_winui_gui || is_nil (base)) return false;
  auto owner= static_cast<winui_window_rep*> (get_window (get_identifier (base)));
  if (!owner || !owner->hwnd) return false;
  auto text= [] (string s) { return texmacs_utf8_to_wide (cork_to_utf8 (s)); };
  winui_prompt dialog;
  dialog.close= text (translate ("Cancel"));
  if (type == "color") {
    dialog.type= winui_prompt::kind::color;
    dialog.title= text (prompt);
    dialog.primary= text (translate ("Ok"));
    for (int i= 0; i < N(choices); ++i) {
      int r,g,b,a;
      get_rgb_color (named_color (choices[i]), r,g,b,a);
      unsigned rgba= (unsigned (r)<<24) | (unsigned (g)<<16) | (unsigned (b)<<8) | unsigned (a);
      bool color_value= is_color_name (choices[i]);
      if (i == 0 && color_value) dialog.rgba= rgba;
      dialog.presets.push_back ({text (choices[i]), color_value, rgba});
    }
    dialog.select= [callback, choices] (unsigned i) mutable {
      object arg (choices[i]);
      exec_delayed (scheme_cmd (list_object (callback, arg)));
    };
  }
  else if (type == "message" && N(choices) == 1) {
    dialog.type= winui_prompt::kind::message;
    dialog.title= text (prompt);
    dialog.text= text (choices[0]);
    dialog.close= text (translate ("Ok"));
    return owner->page.show_prompt (std::move (dialog));
  }
  else if (type == "question" && N(choices) > 0) {
    dialog.type= winui_prompt::kind::question;
    dialog.title= text (translate ("Question"));
    dialog.text= text (prompt);
    if (N(choices) <= 2) {
      dialog.primary= text (choices[0]);
      if (N(choices) == 2) dialog.secondary= text (choices[1]);
    }
    else {
      dialog.primary= text (translate ("Ok"));
      for (int i=0; i<N(choices); ++i) dialog.choices.push_back (text (choices[i]));
    }
  }
  else return false;
  dialog.answer= [callback] (std::wstring answer) {
    object arg (utf8_to_cork (texmacs_wide_to_utf8 (answer)));
    call ("learn-interactive", callback, cons (cons (object ("0"), arg), null_object ()));
    exec_delayed (scheme_cmd (list_object (callback, arg)));
  };
  return owner->page.show_prompt (std::move (dialog));
}

// A cancelled shell dialog consumes the request.
bool
winui_pick_file (string title, string type, string prompt, url name,
                 std::function<void(url,object)> accept) {
  extern bool headless_mode;
  if (headless_mode) return true;
  if (!the_winui_gui || is_rooted_tmfs (name) || is_rooted_web (name)) return false;
  bool folder= type == "directory", save= !folder && N(prompt) > 0;
  winrt::com_ptr<IFileDialog> dialog;
  if (FAILED (CoCreateInstance (save? CLSID_FileSaveDialog: CLSID_FileOpenDialog,
              NULL, CLSCTX_INPROC_SERVER, IID_PPV_ARGS (dialog.put ())))) return false;

  FILEOPENDIALOGOPTIONS options;
  if (FAILED (dialog->GetOptions (&options)) ||
      FAILED (dialog->SetOptions (options | FOS_FORCEFILESYSTEM | FOS_NOCHANGEDIR |
                (folder? FOS_PICKFOLDERS: save? FOS_OVERWRITEPROMPT: FOS_FILEMUSTEXIST))))
    return false;
  auto wide_title= texmacs_utf8_to_wide (cork_to_utf8 (translate (title)));
  dialog->SetTitle (wide_title.c_str ());
  array<string> extensions;
  string description;
  if (type == "image") {
    description= translate ("Image file");
    extensions= tokenize ("png,jpg,jpeg,bmp,gif,pdf,eps,ps,svg,tif,tiff", ",");
  }
  else if (!folder && N(type) && format_exists (type)) {
    description= translate (as_string (call ("format-get-name", type)) * " file");
    auto values= as_array_object (call ("format-get-suffixes*", type));
    for (int i= 1; i < N(values); ++i) extensions << as_string (values[i]);
  }
  if (N(extensions)) {
    string patterns;
    for (int i= 0; i < N(extensions); ++i) {
      if (i) patterns << ";";
      patterns << "*." << extensions[i];
    }
    auto kind= texmacs_utf8_to_wide (cork_to_utf8 (description));
    auto filter= texmacs_utf8_to_wide (patterns);
    auto all= texmacs_utf8_to_wide (cork_to_utf8 (translate ("All files")));
    COMDLG_FILTERSPEC filters[]= {{kind.c_str (), filter.c_str ()}, {all.c_str (), L"*.*"}};
    dialog->SetFileTypes (2, filters);
    if (save) dialog->SetDefaultExtension (texmacs_utf8_to_wide (extensions[0]).c_str ());
  }
  if (!is_scratch (name) && !is_none (name)) {
    winrt::com_ptr<IShellItem> parent;
    auto path= texmacs_utf8_to_wide (concretize (head (name)));
    if (SUCCEEDED (SHCreateItemFromParsingName (path.c_str (), NULL,
                                                IID_PPV_ARGS (parent.put ()))))
      dialog->SetFolder (parent.get ());
    if (save) {
      url file= tail (name);
      string ext= suffix (file);
      if (N(ext) && N(extensions) && suffix_to_format (ext) != type)
        file= glue (unglue (file, N(ext) + 1), "." * extensions[0]);
      dialog->SetFileName (texmacs_utf8_to_wide (as_string (file)).c_str ());
    }
  }
  HWND owner= the_winui_gui->focus_window? the_winui_gui->focus_window->hwnd: NULL;
  HRESULT result= dialog->Show (owner);
  if (result == HRESULT_FROM_WIN32 (ERROR_CANCELLED)) return true;
  winrt::com_ptr<IShellItem> item;
  PWSTR path= NULL;
  if (FAILED (result) || FAILED (dialog->GetResult (item.put ())) ||
      FAILED (item->GetDisplayName (SIGDN_FILESYSPATH, &path))) return false;
  url chosen= url_system_literal (texmacs_wide_to_utf8 (path));
  CoTaskMemFree (path);
  object arg (chosen);
  if (type == "image") {
    string w, h, ext= locase_all (suffix (chosen));
    if (ext != "ps" && ext != "eps" && ext != "pdf") {
      int ww= 0, hh= 0;
      native_image_size (chosen, ww, hh);
      if (ww > 0 && hh > 0) winui_image_dimensions (ww, hh, w, h);
    }
    array<object> fields;
    fields << arg << object (w) << object (h) << object ("") << object ("");
    arg= as_list_object (fields);
  }
  accept (chosen,arg);
  return true;
}

static window
make_winui_window (widget w, string name, bool popup, SI min_w, SI min_h,
                   SI def_w, SI def_h, SI max_w, SI max_h) {
  auto win= tm_new<winui_window_rep> (w, the_winui_gui, name, popup,
                                      min_w, min_h, def_w, def_h, max_w, max_h);
  try { win->initialize (); }
  catch (...) {
    tm_delete (win);
    throw;
  }
  return win;
}

window
plain_window (widget w, string name, SI min_w, SI min_h,
              SI def_w, SI def_h, SI max_w, SI max_h) {
  return make_winui_window (w, name, false, min_w, min_h, def_w, def_h, max_w, max_h);
}

window
popup_window (widget w, string name, SI min_w, SI min_h,
              SI def_w, SI def_h, SI max_w, SI max_h) {
  return make_winui_window (w, name, true, min_w, min_h, def_w, def_h, max_w, max_h);
}

int
get_identifier (window w) {
  return w? ((winui_window_rep*) w)->id: 0;
}

window
get_window (int id) {
  return winui_windows->contains (id)? winui_windows[id]: NULL;
}

#endif // WINUI_TEXMACS
