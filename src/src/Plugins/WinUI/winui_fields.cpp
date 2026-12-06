/******************************************************************************
* Preserve native text editing and IME while sharing TeXmacs form commands.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_fields.hpp"
#include "winui_toolbars.hpp"
#include <algorithm>
#include <map>
#include <winrt/Windows.Foundation.Collections.h>
#include <winrt/Windows.System.h>
#include <winrt/Windows.UI.Text.h>
#include <winrt/Microsoft.UI.Dispatching.h>
#include <winrt/Microsoft.UI.Xaml.Automation.h>
#include <winrt/Microsoft.UI.Xaml.Controls.Primitives.h>
#include <winrt/Microsoft.UI.Xaml.Input.h>
#include <winrt/Microsoft.UI.Xaml.Media.h>

namespace xaml= winrt::Microsoft::UI::Xaml;
namespace xc= xaml::Controls;
using kind= winui_accessory::kind;
using key= winrt::Windows::System::VirtualKey;
using automation= xaml::Automation::AutomationProperties;

namespace {
  void edited (std::shared_ptr<winui_accessory> const& model, winrt::hstring const& text) {
    if (model->syncing || !model->edit || text == model->text) return;
    model->text= std::wstring (text);
    auto edit= model->edit;
    edit (model->text);
  }

  void finish_composition (xc::TextBox const& box, std::shared_ptr<winui_accessory> const& model) {
    auto tag= box.Tag ();
    if (!tag || winrt::unbox_value<bool> (tag)) return;
    box.Tag (nullptr);
    edited (model,box.Text ());
  }

  std::wstring field_key (winui_accessory const& m, key k) {
    // A form-input callback stores the value on edit. The native field
    // handles focus traversal, selection and caret navigation itself.
    if (m.form_input) return {};
    bool shift= (GetKeyState (VK_SHIFT) & 0x8000) != 0;
    bool ctrl= (GetKeyState (VK_CONTROL) & 0x8000) != 0;
    bool alt= (GetKeyState (VK_MENU) & 0x8000) != 0;
    if (m.search_keys && ctrl != alt &&
        (k == key::F || k == key::G || k == key::R || k == key::S)) {
      wchar_t ch= wchar_t (k);
      return std::wstring (ctrl ? L"C-" : L"A-") + (shift ? ch : wchar_t (ch-L'A'+L'a'));
    }
    if (alt) return {};
    if (ctrl) {
      if (m.search_keys && k == key::Enter) return L"C-return";
      if (k == key::G) return L"C-g";
      if (k == key::P) return L"C-p";
      if (k == key::N) return L"C-n";
      if (k == key::K) return L"C-k";
      return {};
    }
    switch (k) {
    case key::Enter:  return shift && m.search_keys ? L"S-return" : L"return";
    case key::Escape: return L"escape";
    case key::Tab:    if (m.search_keys || m.completion) return shift ? L"S-tab" : L"tab"; break;
    case key::Up:     return L"up";
    case key::Down:   return L"down";
    case key::Home:   if (m.search_keys) return L"home"; break;
    case key::End:    if (m.search_keys) return L"end"; break;
    case key::PageUp:   if (m.search_keys) return L"pageup"; break;
    case key::PageDown: if (m.search_keys) return L"pagedown"; break;
    case key::F3: if (m.search_keys) return shift ? L"S-F3" : L"F3"; break;
    default: break;
    }
    if (m.spelling && !shift && k >= key::Number1 && k <= key::Number9)
      return std::wstring (1, wchar_t (k));
    if (m.spelling && (k == key::Add || (int (k) == VK_OEM_PLUS && shift)))
      return L"+";
    return {};
  }

  std::vector<int> selected (xc::ListView const& list) {
    std::vector<int> indices;
    for (auto v: list.SelectedItems ()) {
      uint32_t i;
      if (list.Items ().IndexOf (v,i)) indices.push_back (int (i));
    }
    return indices;
  }

  struct native_tree {
    std::map<void*,winui_tree_item> rows;
    void* pressed= nullptr;

    xc::TreeViewNode node (winui_tree_item row) {
      xc::TreeViewNode n;
      if (row.icon.empty () && row.tooltip.empty ()) n.Content (winrt::box_value (row.label));
      else {
        xc::StackPanel panel;
        panel.Orientation (xc::Orientation::Horizontal);
        panel.Spacing (4);
        xc::TextBlock text;
        text.Text (row.label);
        panel.Children ().Append (text);
        panel.Loaded ([label= row.label,tip= row.tooltip] (auto const& sender,auto&&) {
          auto panel= sender.template as<xc::StackPanel> ();
          xaml::DependencyObject parent= panel;
          while (parent) {
            if (auto item= parent.try_as<xc::TreeViewItem> ()) {
              automation::SetName (item,label);
              if (!tip.empty ()) xc::ToolTipService::SetToolTip (item,winrt::box_value (tip));
              break;
            }
            parent= xaml::Media::VisualTreeHelper::GetParent (parent);
          }
        });
        if (!row.icon.empty ()) {
          xc::ContentPresenter graphic;
          graphic.VerticalAlignment (xaml::VerticalAlignment::Center);
          panel.Children ().InsertAt (0, graphic);
          auto update= [icon=row.icon] (winrt::Windows::Foundation::IInspectable const& sender,auto&&) {
            auto graphic= sender.as<xc::ContentPresenter> ();
            if (!graphic.XamlRoot ()) return;
            winui_toolbar_item item;
            item.icon= icon;
            unsigned dpi= unsigned (96*graphic.XamlRoot ().RasterizationScale ()+0.5);
            graphic.Content (winui_toolbar_image (item,dpi,graphic.ActualTheme () == xaml::ElementTheme::Dark));
          };
          graphic.Loaded (update);
          graphic.ActualThemeChanged (update);
        }
        n.Content (panel);
      }
      n.HasUnrealizedChildren (bool (row.children));
      rows.emplace (winrt::get_abi (n),std::move (row));
      return n;
    }
    void activate (xc::TreeViewNode const& node, int buttons) {
      auto it= rows.find (winrt::get_abi (node));
      if (it != rows.end () && it->second.activate) it->second.activate (buttons);
    }
  };

  int pointer_buttons () {
    return ((GetKeyState (VK_LBUTTON) < 0) ? 1 : 0) |
           ((GetKeyState (VK_RBUTTON) < 0) ? 2 : 0) |
           ((GetKeyState (VK_MBUTTON) < 0) ? 4 : 0) |
           ((GetKeyState (VK_XBUTTON1) < 0) ? 8 : 0) |
           ((GetKeyState (VK_XBUTTON2) < 0) ? 16 : 0);
  }

  xc::TreeView tree_field (std::shared_ptr<winui_accessory> const& model) {
    xc::TreeView view;
    view.SelectionMode (xc::TreeViewSelectionMode::Single);
    auto state= std::make_shared<native_tree> ();
    auto const& root= model->tree_root;
    if (root && root->children)
      for (auto row: root->children ()) view.RootNodes ().Append (state->node (std::move (row)));
    view.Expanding ([state] (auto&&,xc::TreeViewExpandingEventArgs const& e) {
      auto node= e.Node ();
      if (!node.HasUnrealizedChildren ()) return;
      auto it= state->rows.find (winrt::get_abi (node));
      if (it != state->rows.end () && it->second.children)
        for (auto row: it->second.children ())
          node.Children ().Append (state->node (std::move (row)));
      node.HasUnrealizedChildren (false);
    });
    view.AddHandler (xaml::UIElement::PointerPressedEvent (),winrt::box_value (xaml::Input::PointerEventHandler (
      [state,model] (auto const& sender,xaml::Input::PointerRoutedEventArgs const& e) {
        if (model->syncing) return;
        auto view= sender.template as<xc::TreeView> ();
        auto hit= e.OriginalSource ().try_as<xaml::DependencyObject> ();
        while (hit && hit != view) {
          if (auto item= hit.try_as<xc::TreeViewItem> ()) {
            auto node= view.NodeFromContainer (item);
            state->pressed= winrt::get_abi (node);
            int buttons= pointer_buttons ();
            state->activate (node,buttons ? buttons : 1);
            break;
          }
          hit= xaml::Media::VisualTreeHelper::GetParent (hit);
        }
      })),true);
    view.PreviewKeyDown ([state] (auto&&,auto&&) { state->pressed= nullptr; });
    view.SelectionChanged ([state,model] (xc::TreeView const& sender,auto&&) {
      if (model->syncing) return;
      auto selected= sender.SelectedNode ();
      if (selected && !pointer_buttons () && state->pressed != winrt::get_abi (selected))
        state->activate (selected,-1);
    });
    return view;
  }
}

xaml::FrameworkElement
winui_create_field (winui_accessory const& m, std::shared_ptr<winui_accessory> current) {
  xc::Control field {nullptr};
  if (m.type == kind::tree) field= tree_field (current);
  else if (m.type == kind::combo) {
    xc::ComboBox combo;
    combo.HorizontalAlignment (xaml::HorizontalAlignment::Stretch);
    combo.SelectionChanged ([current] (auto const& sender,auto&&) {
      auto value= sender.template as<xc::ComboBox> ().SelectedItem ();
      if (value) edited (current,winrt::unbox_value<winrt::hstring> (value));
    });
    combo.TextSubmitted ([current] (auto const&,xc::ComboBoxTextSubmittedEventArgs const& e) {
      e.Handled (true);
      edited (current,e.Text ());
    });
    field= combo;
  }
  else if (m.type == kind::list) {
    xc::ListView list;
    list.Loaded ([] (auto const& sender, auto&&) {
      auto view= sender.template as<xc::ListView> ();
      if (view.SelectionMode () == xc::ListViewSelectionMode::Single && view.SelectedItem ())
        view.ScrollIntoView (view.SelectedItem ());
    });
    list.SelectionChanged ([current] (auto const& sender, auto&&) {
      if (current->syncing || !current->select) return;
      auto select= current->select;
      select (selected (sender.template as<xc::ListView> ()));
    });
    field= list;
  }
  else if (m.type == kind::password) {
    xc::PasswordBox password;
    password.PasswordChanged ([current] (auto const& sender, auto&&) {
      edited (current,sender.template as<xc::PasswordBox> ().Password ());
    });
    field= password;
  }
  else {
    xc::TextBox text;
    text.IsSpellCheckEnabled (false);
    // Retain the native composition string, selection and candidate window
    // until the IME commits. Scheme callbacks may repaint the entire panel.
    text.TextCompositionStarted ([current] (xc::TextBox const& box,auto&&) {
      finish_composition (box,current);
      box.Tag (winrt::box_value (true));
    });
    text.TextChanging ([current] (xc::TextBox const& box,auto&&) {
      if (!box.Tag ()) edited (current,box.Text ());
    });
    text.TextCompositionEnded ([current] (xc::TextBox const& box,auto&&) {
      // Microsoft Pinyin can end the composition with the phonetic spelling
      // still in Text, then replace it with the candidate in TextChanging.
      // Keep both notifications inside this composition until input settles.
      box.Tag (winrt::box_value (false));
      auto weak= winrt::make_weak (box);
      using priority= winrt::Microsoft::UI::Dispatching::DispatcherQueuePriority;
      if (!box.DispatcherQueue ().TryEnqueue (priority::Low,[weak,current] {
          if (auto text= weak.get ()) finish_composition (text,current);
        })) box.Tag (nullptr);
    });
    field= text;
  }
  field.MinWidth (0);
  if (m.mini) field.FontSize (12);
  if (m.monospace) field.FontFamily (xaml::Media::FontFamily (L"Consolas"));
  if (m.bold) field.FontWeight ({700});
  if (m.type == kind::text || m.type == kind::password) {
    field.PreviewKeyDown ([current] (auto const& sender, xaml::Input::KeyRoutedEventArgs const& e) {
      if (current->syncing || !current->key) return;
      auto box= sender.template try_as<xc::TextBox> ();
      auto k= field_key (*current,e.Key ());
      if (k.empty ()) return;
      if (box && box.Tag ()) {
        if (winrt::unbox_value<bool> (box.Tag ())) return;
        finish_composition (box,current);
      }
      if (box && current->caret) current->caret (box.SelectionStart ());
      auto invoke= current->key;
      e.Handled (true);
      invoke (k);
    });
  }
  field.GotFocus ([current] (auto&&,auto&&) {
    if (!current->syncing && current->focus) current->focus (true);
  });
  field.LostFocus ([current] (auto&&,auto&&) {
    if (!current->syncing && current->focus) current->focus (false);
  });
  return field;
}

void
winui_update_field (xaml::FrameworkElement const& element, winui_accessory const& m) {
  auto field= element.as<xc::Control> ();
  field.IsEnabled (m.enabled);
  automation::SetName (field,m.field_label.empty () ? m.name : m.field_label);
  automation::SetAutomationId (field,m.name);
  if (auto text= field.try_as<xc::TextBox> ()) {
    if (!text.Tag () && text.Text () != m.text) {
      text.Text (m.text);
      text.Select (int (m.text.size ()),0);
    }
  }
  else if (auto password= field.try_as<xc::PasswordBox> ()) {
    if (password.Password () != m.text) password.Password (m.text);
  }
  else if (auto combo= field.try_as<xc::ComboBox> ()) {
    combo.IsEditable (m.editable);
    auto options= combo.Items ();
    bool same= options.Size () == m.choices.size ();
    for (uint32_t i=0; same && i<options.Size (); ++i)
      same= winrt::unbox_value<winrt::hstring> (options.GetAt (i)) == m.choices[i];
    if (!same) {
      options.Clear ();
      for (auto const& s: m.choices) options.Append (winrt::box_value (s));
    }
    auto at= std::find (m.choices.begin (),m.choices.end (),m.text);
    int index= at == m.choices.end () ? -1 : int(at-m.choices.begin ());
    if (combo.SelectedIndex () != index) combo.SelectedIndex (index);
    if (m.editable && index < 0 && combo.FocusState () == xaml::FocusState::Unfocused &&
        combo.Text () != m.text) combo.Text (m.text);
  }
  else if (auto list= field.try_as<xc::ListView> ()) {
    auto mode= m.multiple ? xc::ListViewSelectionMode::Multiple : xc::ListViewSelectionMode::Single;
    if (list.SelectionMode () != mode) list.SelectionMode (mode);
    auto items= list.Items ();
    bool same= items.Size () == m.choices.size ();
    for (uint32_t i= 0; same && i < items.Size (); ++i)
      same= winrt::unbox_value<winrt::hstring> (items.GetAt (i)) == m.choices[i];
    if (!same) {
      items.Clear ();
      for (auto const& v: m.choices) items.Append (winrt::box_value (v));
    }
    auto indices= selected (list);
    std::sort (indices.begin (),indices.end ());
    if (indices != m.selection) {
      if (!m.multiple) {
        list.SelectedIndex (m.selection.empty () ? -1 : m.selection.front ());
        if (list.IsLoaded () && list.SelectedItem ())
          list.ScrollIntoView (list.SelectedItem ());
      }
      else {
        auto values= list.SelectedItems ();
        values.Clear ();
        for (int i: m.selection)
          if (i >= 0 && unsigned (i) < items.Size ()) values.Append (items.GetAt (unsigned (i)));
      }
    }
  }
  if (m.focused && field.FocusState () == xaml::FocusState::Unfocused)
    field.Focus (xaml::FocusState::Programmatic);
}
