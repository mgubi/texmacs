/******************************************************************************
* XAML controls for document scrollbars, status, panels and dialog contents.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_accessories.hpp"
#include "winui_toolbars.hpp"
#include "winui_fields.hpp"
#include <algorithm>
#include <set>
#include <winrt/Windows.Foundation.Collections.h>
#include <winrt/Windows.System.h>
#include <winrt/Windows.UI.h>
#include <winrt/Windows.UI.Text.h>
#include <winrt/Microsoft.UI.Xaml.Automation.h>
#include <winrt/Microsoft.UI.Xaml.Controls.Primitives.h>
#include <winrt/Microsoft.UI.Xaml.Input.h>
#include <winrt/Microsoft.UI.Xaml.Markup.h>
#include <winrt/Microsoft.UI.Xaml.Media.h>

namespace xaml= winrt::Microsoft::UI::Xaml;
namespace xc= xaml::Controls;
namespace xp= xc::Primitives;
using automation= xaml::Automation::AutomationProperties;
using kind= winui_accessory::kind;
using element= xaml::FrameworkElement;

struct winui_accessory_element {
  std::shared_ptr<winui_accessory> model= std::make_shared<winui_accessory> ();
  xc::Border frame {nullptr};
  element content {nullptr};
  bool open= false;
  int order= -1;
  unsigned icon_dpi= 0;
  bool icon_dark= false;
};

namespace {
  bool is_field (kind type) {
    return type == kind::text || type == kind::password || type == kind::combo ||
           type == kind::list || type == kind::tree;
  }

  xc::IconElement tab_icon (winui_toolbar_item const& tab, bool settings,
                            winui_action_owner owner, bool dark) {
    if (settings) {
      // The Scheme widget supplies these asset names independently of its language.
      static constexpr struct { wchar_t const* asset; wchar_t const* glyph; } icons[]= {
        {L"tm_prefs_general.xpm", L"\uE713"},   // Settings
        {L"tm_prefs_keyboard.xpm", L"\uE765"},  // Keyboard
        {L"tm_math_preferences.xpm", L"\uE8EF"}, // Calculator
        {L"tm_prefs_convert.xpm", L"\uE8AB"},   // Switch
        {L"tm_prefs_security.xpm", L"\uE72E"},  // Lock
        {L"tm_program.xpm", L"\uE756"},         // Command prompt
        {L"tm_prefs_other.xpm", L"\uE712"}      // More
      };
      auto name= tab.icon.substr (tab.icon.find_last_of (L"/\\") + 1);
      for (auto const& item: icons)
        if (name == item.asset) {
          xc::FontIcon icon;
          icon.Glyph (item.glyph);
          icon.FontSize (16);
          return icon;
        }
    }
    if (auto ctx= owner.lock ())
      return winui_toolbar_image (tab,GetDpiForWindow (ctx->host),dark);
    return nullptr;
  }

  void select_tab (std::shared_ptr<winui_accessory> const& model, int index) {
    if (model->syncing || index < 0 || size_t (index) >= model->tabs.size ()) return;
    auto select= model->select;
    auto keep= model->lifetime; // changing pages can invalidate the form during the callback
    if (select) select ({index});
  }

  xaml::FocusState tab_focus (element const& tabs) {
    auto root= tabs.XamlRoot ();
    if (root) {
      auto focused= xaml::Input::FocusManager::GetFocusedElement (root).try_as<xc::Control> ();
      for (auto node= focused.try_as<xaml::DependencyObject> (); node;
           node= xaml::Media::VisualTreeHelper::GetParent (node))
        if (node == tabs) return focused.FocusState ();
    }
    return xaml::FocusState::Unfocused;
  }

  element make_control (std::shared_ptr<winui_accessory_element> const& slot,
                        winui_action_owner owner) {
    auto model= slot->model;
    auto& m= *model;
    if (is_field (m.type)) return winui_create_field (m, model);
    if (m.type == kind::background) return nullptr;
    if (m.type == kind::image) {
      xc::Image image;
      image.HorizontalAlignment (xaml::HorizontalAlignment::Center);
      image.VerticalAlignment (xaml::VerticalAlignment::Center);
      return image;
    }
    if (m.type == kind::horizontal_splitter || m.type == kind::vertical_splitter) {
      bool horizontal= m.type == kind::horizontal_splitter;
      std::wstring markup= LR"(
        <Thumb xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation"
               MinWidth="0" MinHeight="0" IsTabStop="False">
          <Thumb.Template>
            <ControlTemplate TargetType="Thumb">
              <Grid Background="Transparent">
                <Border )";
      markup+= horizontal ? L"Width=\"3\" Height=\"22\"" : L"Width=\"22\" Height=\"3\"";
      markup+= LR"( CornerRadius="1.5"
                        Background="{ThemeResource TextFillColorSecondaryBrush}"/>
              </Grid>
            </ControlTemplate>
          </Thumb.Template>
        </Thumb>)";
      auto thumb= xaml::Markup::XamlReader::Load (markup).as<xp::Thumb> ();
      automation::SetAutomationId (thumb,m.name);
      thumb.DragDelta ([model,horizontal] (auto&&, xp::DragDeltaEventArgs const& e) {
        auto change= model->change;
        if (!model->syncing && change) change (horizontal ? e.HorizontalChange () : e.VerticalChange ());
      });
      return thumb;
    }
    if (m.type == kind::horizontal_separator || m.type == kind::vertical_separator) {
      auto line= xaml::Markup::XamlReader::Load (
        LR"(<Border xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation"
                    Background="{ThemeResource DividerStrokeColorDefaultBrush}"/>)").as<xc::Border> ();
      if (m.type == kind::horizontal_separator) {
        line.Height (1); line.VerticalAlignment (xaml::VerticalAlignment::Top);
        line.Margin ({0,m.value,0,0});
      }
      else {
        line.Width (1); line.HorizontalAlignment (xaml::HorizontalAlignment::Left);
        line.Margin ({m.value,0,0,0});
      }
      automation::SetAutomationId (line,m.name);
      return line;
    }
    if (m.type == kind::tabs) {
      if (m.sidebar) {
        xc::ListView list;
        automation::SetAutomationId (list,L"TeXmacsSettingsNavigation");
        list.SelectionMode (xc::ListViewSelectionMode::Single);
        list.SingleSelectionFollowsFocus (true);
        list.Padding ({4,4,4,4});
        for (auto const& tab: m.tabs) {
          xc::ListViewItem entry;
          automation::SetName (entry,tab.label);
          entry.HorizontalContentAlignment (xaml::HorizontalAlignment::Stretch);
          xc::Grid row;
          xc::TextBlock label;
          if (auto icon= tab_icon (tab,m.settings_tabs,owner,list.ActualTheme () == xaml::ElementTheme::Dark)) {
            icon.Width (16); icon.Height (16);
            icon.HorizontalAlignment (xaml::HorizontalAlignment::Left);
            row.Children ().Append (icon);
            label.Margin ({28,0,0,0});
          }
          label.Text (tab.label);
          label.TextTrimming (xaml::TextTrimming::CharacterEllipsis);
          label.VerticalAlignment (xaml::VerticalAlignment::Center);
          row.Children ().Append (label);
          entry.Content (row);
          list.Items ().Append (entry);
        }
        list.SelectionChanged ([model] (auto const& sender,auto&&) {
          select_tab (model,sender.template as<xc::ListView> ().SelectedIndex ());
        });
        return list;
      }
      xc::SelectorBar bar;
      automation::SetAutomationId (bar,L"TeXmacsTabs");
      // The WinUI template binds its hit-test grid to Background. With a
      // null brush, the gap between the icon and text passes clicks through.
      xaml::Media::SolidColorBrush hit_area (winrt::Windows::UI::Color {0,0,0,0});
      for (auto const& tab: m.tabs) {
        xc::SelectorBarItem entry;
        entry.Background (hit_area);
        entry.Text (tab.label);
        if (!tab.icon.empty () || tab.render_icon) {
          auto update_icon= [tab,settings=m.settings_tabs,owner] (
              winrt::Windows::Foundation::IInspectable const& sender, auto&&) {
            auto item= sender.as<xc::SelectorBarItem> ();
            if (item.XamlRoot ())
              item.Icon (tab_icon (tab,settings,owner,item.ActualTheme () == xaml::ElementTheme::Dark));
          };
          entry.Loaded (update_icon);
          entry.ActualThemeChanged (update_icon);
        }
        bar.Items ().Append (entry);
      }
      bar.SelectionChanged ([model] (xc::SelectorBar const& sender,auto&&) {
        uint32_t i;
        auto entry= sender.SelectedItem ();
        if (entry && sender.Items ().IndexOf (entry,i)) select_tab (model,int (i));
      });
      return bar;
    }
    if (m.type == kind::label) {
      xc::TextBlock text;
      if (!m.custom_color && (m.secondary || !m.enabled)) {
        auto markup= m.secondary ?
          LR"(<TextBlock xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation" Foreground="{ThemeResource TextFillColorSecondaryBrush}"/>)" :
          LR"(<TextBlock xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation" Foreground="{ThemeResource TextFillColorDisabledBrush}"/>)";
        text= xaml::Markup::XamlReader::Load (markup).as<xc::TextBlock> ();
      }
      text.VerticalAlignment (xaml::VerticalAlignment::Center);
      text.Margin ({4,0,3,0});
      text.TextTrimming (xaml::TextTrimming::CharacterEllipsis);
      return text;
    }
    if (m.type == kind::vertical_scroll || m.type == kind::horizontal_scroll) {
      xp::ScrollBar bar;
      bar.MinWidth (0);
      bar.MinHeight (0);
      bar.IsTabStop (false);
      bar.Orientation (m.type == kind::vertical_scroll ?
                       xc::Orientation::Vertical : xc::Orientation::Horizontal);
      bar.SmallChange (5);
      bar.ValueChanged ([model] (auto&&, auto const& e) {
        auto change= model->change;
        if (!model->syncing && change) change (e.NewValue ());
      });
      return bar;
    }
    std::weak_ptr<winui_accessory_element> weak= slot;
    if (m.item.presentation == winui_toolbar_item::control::choice) {
      xc::ComboBox box;
      box.MinWidth (0); box.MinHeight (0); box.Padding ({4,0,2,0});
      box.IsEditable (m.item.editable);
      for (auto const& v: m.item.choices) box.Items ().Append (winrt::box_value (v));
      box.SelectionChanged ([model,owner] (auto const& sender, auto&&) {
        auto index= sender.template as<xc::ComboBox> ().SelectedIndex ();
        if (model->syncing || index < 0 || size_t (index) >= model->item.choices.size ()) return;
        auto cmd= model->item.commit;
        auto value= model->item.choices[index];
        if (cmd) winui_queue_action (owner, [cmd,value] { cmd (value); });
      });
      if (m.item.editable)
        box.TextSubmitted ([model,owner] (auto&&, xc::ComboBoxTextSubmittedEventArgs const& e) {
          std::wstring value= e.Text ().c_str ();
          auto cmd= model->item.commit;
          if (!model->syncing && cmd) winui_queue_action (owner, [cmd,value] { cmd (value); });
          e.Handled (true);
        });
      box.DropDownOpened ([weak] (auto&&,auto&&) { if (auto s= weak.lock ()) s->open= true; });
      box.DropDownClosed ([weak] (auto&&,auto&&) { if (auto s= weak.lock ()) s->open= false; });
      return box;
    }
    xp::ButtonBase button {nullptr};
    if (m.type == kind::checkbox) button= xc::CheckBox ();
    else if (m.item.type == winui_menu_item::kind::submenu) {
      xc::DropDownButton dropdown;
      dropdown.Flyout (winui_command_flyout (owner, [model] {
        return model->item.children ? model->item.children () : winui_menu {};
      }, [weak] (bool open) { if (auto s= weak.lock ()) s->open= open; }));
      button= dropdown;
    }
    else if (m.item.checkable) button= xp::ToggleButton ();
    else button= xc::Button ();
    button.VerticalAlignment (xaml::VerticalAlignment::Center);
    if (m.type == kind::checkbox) {
      // The CheckBox template has a minimum width even for an empty caption.
      button.MinWidth (0);
      button.HorizontalAlignment (xaml::HorizontalAlignment::Left);
    }
    else if (m.item.label.empty () || m.item.render_icon || !m.item.icon.empty ()) {
      button.MinWidth (0);
      button.Padding ({4,0,4,0});
    }
    if (m.item.type != winui_menu_item::kind::submenu)
      button.Click ([weak,owner] (auto&& sender, auto&&) {
        if (auto s= weak.lock ()) {
          if (s->model->syncing) return;
          auto change= s->model->change;
          if (change) change (!s->model->checked);
          else winui_activate_tool (owner, s->model->item, sender.template as<element> ());
        }
      });
    return button;
  }

  void place (xc::Border const& frame, winui_accessory const& m, int order) {
    xc::Canvas::SetLeft (frame, m.x); xc::Canvas::SetTop (frame, m.y);
    xc::Canvas::SetZIndex (frame, order);
    frame.Width (m.width); frame.Height (m.height);
    if (m.clip_left || m.clip_top || m.clip_right || m.clip_bottom) {
      xaml::Media::RectangleGeometry clip;
      clip.Rect ({float (m.clip_left),float (m.clip_top),
        float (m.width-m.clip_left-m.clip_right),float (m.height-m.clip_top-m.clip_bottom)});
      frame.Clip (clip);
    }
    else if (frame.Clip ()) frame.Clip (nullptr);
  }

  void update_graphic (winui_accessory_element& slot, HWND host, bool changed) {
    const auto& item= slot.model->item;
    bool dark= slot.content.ActualTheme () == xaml::ElementTheme::Dark;
    unsigned dpi= GetDpiForWindow (host);
    if (!changed && slot.icon_dpi == dpi && slot.icon_dark == dark) return;
    auto icon= winui_toolbar_image (item,dpi,dark);
    if (auto image= slot.content.try_as<xc::Image> ()) {
      auto artwork= icon.try_as<xc::ImageIcon> ();
      image.Source (artwork ? artwork.Source () : nullptr);
      if (artwork) {
        image.Width (artwork.Width ());
        image.Height (artwork.Height ());
      }
    }
    else if (auto button= slot.content.try_as<xp::ButtonBase> ()) {
      if (icon) button.Content (icon);
      else button.Content (winrt::box_value (item.label));
    }
    slot.icon_dpi= dpi;
    slot.icon_dark= dark;
  }

  void detach (xc::Canvas const& overlay, winui_accessory_element& slot) {
    // Removing a focused control raises LostFocus and may clear selection.
    // The retired visual no longer represents a field that can answer.
    slot.model->syncing= true;
    if (auto password= slot.content.try_as<xc::PasswordBox> ()) password.Password (L"");
    if (auto text= slot.content.try_as<xc::TextBox> ()) text.Text (L"");
    slot.model->text.clear ();
    uint32_t i;
    if (overlay.Children ().IndexOf (slot.frame,i)) overlay.Children ().RemoveAt (i);
  }
}

void winui_accessories::attach (xc::Grid const& root, HWND host,
                                xaml::Input::PointerEventHandler const& wheel) {
  owner= std::make_shared<winui_action_context> (winui_action_context {host});
  // Native fields sit above the document image. Let lists handle their own
  // wheel input first, then scroll the enclosing viewport on unhandled input.
  overlay.PointerWheelChanged (wheel);
  root.Children ().Append (overlay);
}

void winui_accessories::set (winui_accessory_list items, double top) {
  if (overlay.Margin ().Top != top) overlay.Margin ({0,top,0,0});
  std::set<std::uintptr_t> visible;
  int order= 0;
  for (auto& next: items) {
    visible.insert (next.id);
    auto& slot= elements[next.id];
    bool switch_tabs= slot && slot->model->type == kind::tabs && next.type == kind::tabs &&
      (slot->model->sidebar != next.sidebar || slot->model->settings_tabs != next.settings_tabs);
    auto restore_focus= switch_tabs ? tab_focus (slot->content) : xaml::FocusState::Unfocused;
    if (slot && (switch_tabs || slot->model->type != next.type || slot->model->tree_root != next.tree_root)) {
      detach (overlay,*slot);
      slot.reset ();
    }
    bool fresh= !slot;
    if (fresh) slot= std::make_shared<winui_accessory_element> ();
    auto& m= *slot->model;
    bool geometry_changed= fresh || m.x != next.x || m.y != next.y ||
      m.width != next.width || m.height != next.height ||
      m.clip_left != next.clip_left || m.clip_right != next.clip_right ||
      m.clip_top != next.clip_top || m.clip_bottom != next.clip_bottom || slot->order != order;
    bool name_changed= fresh || m.name != next.name;
    bool tooltip_changed= fresh || m.item.tooltip != next.item.tooltip;
    bool range_changed= fresh || m.maximum != next.maximum || m.viewport != next.viewport;
    bool image_changed= fresh || m.item.icon != next.item.icon ||
      m.item.preview_key != next.item.preview_key || m.item.label != next.item.label;
    bool text_style_changed= fresh || m.bold != next.bold || m.mini != next.mini ||
      m.monospace != next.monospace || m.centered != next.centered ||
      m.enabled != next.enabled || m.custom_color != next.custom_color || m.argb != next.argb;
    m= std::move (next);
    m.syncing= true;
    if (fresh) {
      slot->frame= xaml::Markup::XamlReader::Load (
        LR"(<Border xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation" Background="{ThemeResource SolidBackgroundFillColorBaseBrush}"/>)").as<xc::Border> ();
      slot->content= make_control (slot, owner);
      if (m.type == kind::image || slot->content.try_as<xp::ButtonBase> ()) {
        auto update= [weak=std::weak_ptr<winui_accessory_element> (slot),host=owner->host] (auto&&,auto&&) {
          if (auto live= weak.lock ()) update_graphic (*live,host,false);
        };
        slot->content.Loaded (update);
        slot->content.ActualThemeChanged (update);
      }
      slot->frame.Child (slot->content);
      slot->frame.IsHitTestVisible (m.type != kind::label && m.type != kind::image && m.type != kind::background &&
          m.type != kind::horizontal_separator && m.type != kind::vertical_separator);
      overlay.Children ().Append (slot->frame);
    }
    if (geometry_changed) place (slot->frame, m, order);
    slot->order= order++;
    element control= slot->content;
    if (!control) {
      if (name_changed) automation::SetAutomationId (slot->frame,
        m.name.empty () ? std::wstring () : m.name + L"Area");
    }
    else if (m.type == kind::image) update_graphic (*slot,owner->host,image_changed);
    else if (is_field (m.type)) {
      if (!winui_owns_foreground (owner->host)) m.focused= false;
      winui_update_field (control, m);
    }
    else if (auto tabs= control.try_as<xc::SelectorBar> ()) {
      // The native ItemsView template uses MaxWidth to constrain its
      // horizontally scrolling strip inside the auto-sized grid column.
      if (geometry_changed) tabs.MaxWidth (m.width);
      if (!m.selection.empty () && unsigned (m.selection[0]) < tabs.Items ().Size ()) {
        auto selected= tabs.Items ().GetAt (m.selection[0]);
        if (tabs.SelectedItem () != selected) tabs.SelectedItem (selected);
        if (restore_focus != xaml::FocusState::Unfocused) {
          tabs.UpdateLayout ();
          if (!selected.Focus (restore_focus)) tabs.Focus (restore_focus);
        }
      }
    }
    else if (auto list= control.try_as<xc::ListView> ()) {
      if (!m.selection.empty () && unsigned (m.selection[0]) < list.Items ().Size ()) {
        int i= m.selection[0];
        if (list.SelectedIndex () != i) {
          list.SelectedIndex (i);
          list.ScrollIntoView (list.SelectedItem ());
        }
        if (restore_focus != xaml::FocusState::Unfocused) {
          list.UpdateLayout ();
          auto selected= list.SelectedItem ().as<xc::ListViewItem> ();
          if (!selected.Focus (restore_focus)) list.Focus (restore_focus);
        }
      }
    }
    else if (auto label= control.try_as<xc::TextBlock> ()) {
      if (label.Text () != m.text) label.Text (m.text);
      if (text_style_changed) {
        label.FontSize (m.mini ? 11 : 14);
        label.FontWeight ({static_cast<uint16_t>(m.bold ? 700 : 400)});
        if (m.monospace) label.FontFamily (xaml::Media::FontFamily (L"Consolas"));
        else label.ClearValue (xc::TextBlock::FontFamilyProperty ());
        label.TextAlignment (m.centered ? xaml::TextAlignment::Center : xaml::TextAlignment::Left);
        if (m.custom_color) {
          winrt::Windows::UI::Color color {uint8_t(m.argb>>24),uint8_t(m.argb>>16),
                                           uint8_t(m.argb>>8),uint8_t(m.argb)};
          label.Foreground (xaml::Media::SolidColorBrush (color));
        }
        else if (!m.secondary && m.enabled) label.ClearValue (xc::TextBlock::ForegroundProperty ());
      }
      if (name_changed) automation::SetAutomationId (label,m.name);
    }
    else if (auto bar= control.try_as<xp::ScrollBar> ()) {
      if (name_changed) automation::SetAutomationId (bar,m.name);
      if (range_changed) {
        bar.Maximum (m.maximum); bar.ViewportSize (m.viewport); bar.LargeChange (m.viewport);
      }
      double value= std::clamp (m.value,0.0,m.maximum);
      if (bar.Value () != value) bar.Value (value);
    }
    else if (auto box= control.try_as<xc::ComboBox> ()) {
      auto it= std::find (m.item.choices.begin (),m.item.choices.end (),m.item.value);
      int idx= it == m.item.choices.end () ? -1 : int (it - m.item.choices.begin ());
      if (box.SelectedIndex () != idx) box.SelectedIndex (idx);
      if (box.IsEditable () && box.FocusState () == xaml::FocusState::Unfocused)
        box.Text (m.item.value);
      box.IsEnabled (m.enabled);
    }
    else if (auto button= control.try_as<xp::ButtonBase> ()) {
      update_graphic (*slot,owner->host,image_changed);
      if (auto toggle= button.try_as<xp::ToggleButton> ()) toggle.IsChecked (m.checked);
      button.IsEnabled (m.enabled);
      if (name_changed || m.type == kind::checkbox)
        automation::SetName (button,m.field_label.empty () ? m.name : m.field_label);
      if (tooltip_changed) xc::ToolTipService::SetToolTip (button,
        m.item.tooltip.empty () ? nullptr : winrt::box_value (m.item.tooltip));
    }
    m.syncing= false;
  }
  for (auto it= elements.begin (); it != elements.end (); ) {
    if (visible.count (it->first)) { ++it; continue; }
    detach (overlay,*it->second);
    it= elements.erase (it);
  }
}

bool winui_accessories::active () const {
  for (auto const& i: elements) {
    auto const& slot= i.second;
    if (slot->open) return true;
    if (slot->model->type == kind::tabs &&
        tab_focus (slot->content) != xaml::FocusState::Unfocused)
      return true;
    auto c= slot->content.try_as<xc::Control> ();
    if (c && c.FocusState () != xaml::FocusState::Unfocused &&
        (is_field (slot->model->type) || c.try_as<xc::ComboBox> ())) return true;
  }
  return false;
}
