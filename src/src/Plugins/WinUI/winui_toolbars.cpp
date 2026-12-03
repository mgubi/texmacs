/******************************************************************************
* Native XAML command bars for the four editor toolbars.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_toolbars.hpp"
#include <algorithm>
#include <cmath>
#include <cstring>
#include <optional>
#include <winrt/Windows.Foundation.Collections.h>
#include <winrt/Windows.Storage.Streams.h>
#include <winrt/Windows.System.h>
#include <winrt/Microsoft.UI.Dispatching.h>
#include <winrt/Microsoft.UI.Xaml.Automation.h>
#include <winrt/Microsoft.UI.Xaml.Automation.Peers.h>
#include <winrt/Microsoft.UI.Xaml.Controls.Primitives.h>
#include <winrt/Microsoft.UI.Xaml.Data.h>
#include <winrt/Microsoft.UI.Xaml.Input.h>
#include <winrt/Microsoft.UI.Xaml.Markup.h>
#include <winrt/Microsoft.UI.Xaml.Media.h>
#include <winrt/Microsoft.UI.Xaml.Media.Imaging.h>

namespace ui= winrt::Microsoft::UI;
namespace xaml= ui::Xaml;
namespace xc= xaml::Controls;
using automation= xaml::Automation::AutomationProperties;
using key= winrt::Windows::System::VirtualKey;
using toolbar_control= winui_toolbar_item::control;
using kind= winui_menu_item::kind;
using inspectable= winrt::Windows::Foundation::IInspectable;

namespace {
  constexpr int row_height= 40;
  const wchar_t* row_id[]= {L"Main", L"Mode", L"Focus", L"User"};

  // WinUI right-aligns PrimaryItemsControl within a full-width CommandBar.
  // Editor toolbars begin at the leading edge of the document.
  xaml::FrameworkElement named_part (xaml::DependencyObject const& root, wchar_t const* name) {
    auto element= root.try_as<xaml::FrameworkElement> ();
    if (element && element.Name () == name) return element;
    using tree= xaml::Media::VisualTreeHelper;
    for (int i= 0; i < tree::GetChildrenCount (root); ++i)
      if (auto part= named_part (tree::GetChild (root, i), name)) return part;
    return nullptr;
  }

  struct tool_slot {
    winui_toolbar_item model;
    xc::Control control {nullptr};
    xc::ICommandBarElement command {nullptr};
    winrt::weak_ref<xc::TextBlock> caption, stock_caption;
    bool secondary= false;
    double primary_width= 36;
    bool syncing= false, editing= false;
  };

  void label_position (tool_slot const& slot, bool has_caption) {
    bool centered= has_caption && !slot.secondary;
    if (auto caption= slot.caption.get ())
      caption.Visibility (centered ? xaml::Visibility::Visible : xaml::Visibility::Collapsed);
    // WinUI may re-apply its LabelOnRight visual state when moving the same
    // command out of an overflow popup. Its separate overflow label stays native.
    if (auto stock= slot.stock_caption.get ()) stock.Opacity (centered ? 0 : 1);
    bool graphic= !slot.model.icon.empty () || slot.model.render_icon;
    auto position= !slot.secondary && (graphic || has_caption) ?
      xc::CommandBarLabelPosition::Collapsed : xc::CommandBarLabelPosition::Default;
    if (auto button= slot.control.try_as<xc::AppBarButton> ()) button.LabelPosition (position);
    if (auto toggle= slot.control.try_as<xc::AppBarToggleButton> ()) toggle.LabelPosition (position);
  }

  void center_caption (tool_slot& slot) {
    auto grid= named_part (slot.control,L"ContentRoot").try_as<xc::Grid> ();
    if (!grid) { label_position (slot,false); return; }
    auto caption= slot.caption.get ();
    if (!caption || caption.Parent () != grid) {
      auto label= named_part (grid,L"TextLabel").try_as<xc::TextBlock> ();
      if (!label) { label_position (slot,false); return; }
      slot.stock_caption= winrt::make_weak (label);
      // WinUI's LabelOnRight state positions the stock text using a fixed
      // top margin. Keep its theme typography and state-dependent foreground.
      caption= xc::TextBlock ();
      caption.Text (slot.model.label.empty () ? slot.model.tooltip : slot.model.label);
      caption.FontFamily (label.FontFamily ());
      caption.FontSize (label.FontSize ());
      caption.TextLineBounds (xaml::TextLineBounds::Tight);
      xaml::Data::Binding ink;
      ink.Source (label);
      ink.Path (xaml::PropertyPath (L"Foreground"));
      caption.SetBinding (xc::TextBlock::ForegroundProperty (),ink);
      caption.HorizontalAlignment (xaml::HorizontalAlignment::Center);
      caption.VerticalAlignment (xaml::VerticalAlignment::Center);
      caption.IsHitTestVisible (false);
      automation::SetAccessibilityView (caption,xaml::Automation::Peers::AccessibilityView::Raw);
      xc::Grid::SetColumnSpan (caption,3);
      xc::Grid::SetRowSpan (caption,2);
      slot.caption= winrt::make_weak (caption);
      grid.Children ().Append (caption);
    }
    label_position (slot,true);
  }

  bool same_shape (winui_toolbar_item const& a, winui_toolbar_item const& b) {
    return a.presentation == b.presentation && a.type == b.type &&
      a.icon == b.icon && a.preview_key == b.preview_key && a.label == b.label &&
      a.tooltip == b.tooltip && a.checkable == b.checkable && a.editable == b.editable &&
      a.width == b.width && a.choices == b.choices;
  }

}

xc::IconElement winui_toolbar_image (winui_menu_item const& item, unsigned dpi, bool dark) {
    winui_toolbar_bitmap image;
    if (item.render_icon) image= item.render_icon (dpi, dark);
    else if (!item.icon.empty ()) image= winui_toolbar_icon (item.icon, dpi, dark);
    if (image.width <= 0 || image.height <= 0 ||
        image.bgra.size () != size_t (image.width) * image.height * 4) return nullptr;
    xaml::Media::Imaging::WriteableBitmap bitmap (image.width, image.height);
    auto buffer= bitmap.PixelBuffer ();
    if (buffer.Capacity () < image.bgra.size ()) return nullptr;
    std::memcpy (buffer.data (), image.bgra.data (), image.bgra.size ());
    bitmap.Invalidate ();
    xc::ImageIcon icon;
    icon.Source (bitmap);
    if (image.dip_width > 0 && image.dip_height > 0) {
      icon.Width (image.dip_width);
      icon.Height (image.dip_height);
    }
    return icon;
}

struct winui_toolbar_row: winui_action_context, std::enable_shared_from_this<winui_toolbar_row> {
  xc::CommandBar bar {nullptr};
  std::vector<std::shared_ptr<tool_slot>> slots;
  std::optional<winui_toolbar> pending;
  unsigned open_flyouts= 0, dpi= 0;
  bool dark= false;

  winui_toolbar_row (HWND h, int index): winui_action_context {h} {
    // Compact measurements are local to editor command bars. Secondary items
    // keep WinUI's normal overflow styles and their descriptive labels.
    bar= xaml::Markup::XamlReader::Load (LR"(
      <CommandBar xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation"
          xmlns:x="http://schemas.microsoft.com/winfx/2006/xaml"
          Height="40" MinHeight="0" DefaultLabelPosition="Right"
          IsDynamicOverflowEnabled="False" OverflowButtonVisibility="Collapsed"
          Background="{ThemeResource SolidBackgroundFillColorBaseBrush}">
        <CommandBar.Resources>
          <x:Double x:Key="AppBarThemeCompactHeight">40</x:Double>
          <x:Double x:Key="AppBarThemeMinHeight">40</x:Double>
          <x:Double x:Key="AppBarButtonContentHeight">20</x:Double>
          <Thickness x:Key="AppBarButtonContentViewboxCollapsedMargin">0,10,0,10</Thickness>
          <Thickness x:Key="AppBarButtonContentViewboxCompactMargin">0,10,0,10</Thickness>
          <Style TargetType="AppBarButton" BasedOn="{StaticResource DefaultAppBarButtonStyle}">
            <Setter Property="Width" Value="36"/>
          </Style>
          <Style TargetType="AppBarToggleButton" BasedOn="{StaticResource DefaultAppBarToggleButtonStyle}">
            <Setter Property="Width" Value="36"/>
          </Style>
        </CommandBar.Resources>
      </CommandBar>)").as<xc::CommandBar> ();
    automation::SetAutomationId (bar, std::wstring (L"TeXmacsToolbar") + row_id[index]);
    automation::SetName (bar, std::wstring (row_id[index]) + L" toolbar");
  }

  bool active () const {
    if (open_flyouts || bar.IsOpen ()) return true;
    for (auto const& slot: slots) if (slot->editing) return true;
    return false;
  }

  void presentation (tool_slot& slot, bool secondary) {
    slot.secondary= secondary;
    auto command= slot.command.as<xaml::FrameworkElement> ();
    command.Width (secondary ? NAN : slot.primary_width);
    if (slot.control) label_position (slot,static_cast<bool> (slot.caption.get ()));
  }

  void arrange (bool new_items= false) {
    if (!new_items && active ()) return;
    double room= std::max (0.0, bar.Width () - 8); // template side padding
    double total= 0;
    for (auto const& slot: slots) total += slot->primary_width;
    size_t count= slots.size ();
    if (total > room) {
      room= std::max (0.0, room - 48); // native More button
      count= 0;
      while (count < slots.size () && slots[count]->primary_width <= room)
        room -= slots[count++]->primary_width;
    }
    auto first= bar.PrimaryCommands (), more= bar.SecondaryCommands ();
    if (!new_items && first.Size () == count) return;
    using visibility= xc::CommandBarOverflowButtonVisibility;
    bar.OverflowButtonVisibility (count < slots.size () ? visibility::Visible : visibility::Collapsed);
    if (new_items) {
      for (size_t i= 0; i < slots.size (); ++i) {
        presentation (*slots[i], i >= count);
        (i < count ? first : more).Append (slots[i]->command);
      }
    }
    else {
      // Keep the controls and their actions when the window changes size.
      while (first.Size () > count) {
        auto& slot= *slots[first.Size ()-1];
        first.RemoveAtEnd ();
        presentation (slot, true);
        more.InsertAt (0, slot.command);
      }
      while (first.Size () < count) {
        auto& slot= *slots[first.Size ()];
        more.RemoveAt (0);
        presentation (slot, false);
        first.Append (slot.command);
      }
    }
  }

  void after_close (bool restore) {
    auto weak= weak_from_this ();
    bar.DispatcherQueue ().TryEnqueue (ui::Dispatching::DispatcherQueuePriority::Low, [weak,restore] {
      if (auto row= weak.lock ()) {
        if (row->active ()) return;
        if (row->pending) {
          auto entries= std::move (*row->pending);
          row->pending.reset ();
          row->update (std::move (entries));
        }
        row->arrange ();
        if (restore) winui_focus_editor (row->host);
      }
    });
  }

  void initialize () {
    auto weak= weak_from_this ();
    bar.Loaded ([weak] (auto&&, auto&&) {
      if (auto row= weak.lock ()) {
        if (auto primary= named_part (row->bar, L"PrimaryItemsControl")) {
          // CommandBar reserves a leading star column for optional Content;
          // editor rows use that whole area for their commands.
          xc::Grid::SetColumn (primary, 0);
          xc::Grid::SetColumnSpan (primary, 2);
          primary.HorizontalAlignment (xaml::HorizontalAlignment::Left);
        }
        if (auto more= named_part (row->bar, L"MoreButton"))
          automation::SetAutomationId (more, automation::GetAutomationId (row->bar) + L"More");
        row->refresh_images ();
      }
    });
    bar.ActualThemeChanged ([weak] (auto&&, auto&&) {
      if (auto row= weak.lock ()) row->refresh_images ();
    });
    bar.RegisterPropertyChangedCallback (xc::AppBar::IsOpenProperty (), [weak] (auto&&, auto&&) {
      if (auto row= weak.lock ())
        if (!row->bar.IsOpen ()) row->after_close (true);
    });
  }

  void set_icon (tool_slot const& slot) {
    if (!slot.control || (slot.model.icon.empty () && !slot.model.render_icon)) return;
    auto icon= winui_toolbar_image (slot.model, dpi, dark);
    if (auto button= slot.control.try_as<xc::AppBarButton> ()) button.Icon (icon);
    else if (auto toggle= slot.control.try_as<xc::AppBarToggleButton> ()) toggle.Icon (icon);
  }

  void refresh_images () {
    auto new_dpi= GetDpiForWindow (host);
    bool new_dark= bar.ActualTheme () == xaml::ElementTheme::Dark;
    if (dpi == new_dpi && dark == new_dark) return;
    dpi= new_dpi;
    dark= new_dark;
    for (auto const& slot: slots) set_icon (*slot);
  }

  void sync (tool_slot& slot) {
    if (!slot.control) return;
    slot.syncing= true;
    auto const& item= slot.model;
    slot.control.IsEnabled (item.enabled && item.type != kind::heading);
    if (auto toggle= slot.control.try_as<xc::AppBarToggleButton> ())
      toggle.IsChecked (item.checked);
    else if (!slot.editing) {
      if (auto input= slot.control.try_as<xc::TextBox> ()) {
        if (input.Text () != item.value) input.Text (item.value);
      }
      else if (auto combo= slot.control.try_as<xc::ComboBox> ()) {
        auto i= std::find (item.choices.begin (), item.choices.end (), item.value);
        combo.SelectedIndex (i == item.choices.end () ? -1 : int (i - item.choices.begin ()));
        if (item.editable && combo.Text () != item.value) combo.Text (item.value);
      }
    }
    slot.syncing= false;
  }

  void field (std::shared_ptr<tool_slot> const& slot) {
    auto const& item= slot->model;
    auto weak= weak_from_this ();
    auto model= std::weak_ptr<tool_slot> (slot);
    auto commit= [weak,model] (std::wstring value) {
      auto row= weak.lock (); auto live= model.lock ();
      if (!row || !live || live->syncing || !live->model.commit) return;
      winui_queue_action (row, [callback= live->model.commit, value] { callback (value); });
    };
    if (item.presentation == toolbar_control::input) {
      xc::TextBox input;
      slot->control= input;
      input.KeyDown ([model,weak,commit] (inspectable const& sender, xaml::Input::KeyRoutedEventArgs const& e) {
        if (e.Key () == key::Enter) {
          e.Handled (true);
          commit (std::wstring (sender.as<xc::TextBox> ().Text ()));
        }
        if (e.Key () == key::Escape) {
          e.Handled (true);
          if (auto live= model.lock ()) winui_queue_action (weak, live->model.cancel);
        }
      });
    }
    else {
      xc::ComboBox combo;
      slot->control= combo;
      combo.IsEditable (item.editable);
      for (auto const& choice: item.choices) combo.Items ().Append (winrt::box_value (winrt::hstring (choice)));
      combo.SelectionChanged ([model,commit] (inspectable const& sender, auto&&) {
        if (auto live= model.lock ()) {
          auto idx= sender.as<xc::ComboBox> ().SelectedIndex ();
          if (idx >= 0 && size_t (idx) < live->model.choices.size ()) commit (live->model.choices[idx]);
        }
      });
      if (item.editable)
        combo.TextSubmitted ([commit] (auto&&, xc::ComboBoxTextSubmittedEventArgs const& e) {
          e.Handled (true);
          commit (std::wstring (e.Text ()));
        });
    }
    slot->control.GotFocus ([model] (auto&&, auto&&) {
      if (auto live= model.lock ()) live->editing= true;
    });
    slot->control.LostFocus ([weak,model] (auto&&, auto&&) {
      if (auto live= model.lock ()) live->editing= false;
      if (auto row= weak.lock ()) row->after_close (false);
    });
    slot->control.Width (item.width > 0 ? item.width : 112);
    slot->control.MinHeight (0);
    slot->control.Height (32);
    slot->control.VerticalAlignment (xaml::VerticalAlignment::Center);
    xc::AppBarElementContainer container;
    container.Content (slot->control);
    slot->command= container;
  }

  template<typename Button>
  void button (Button const& button, std::shared_ptr<tool_slot> const& slot) {
    auto const& item= slot->model;
    auto name= item.label.empty () ? item.tooltip : item.label;
    button.Label (name);
    if (item.icon.empty () && !item.render_icon) {
      xc::TextBlock label;
      label.Text (name);
      label.FontSize (bar.FontSize ());
      label.Measure ({INFINITY, float (row_height)});
      slot->primary_width= std::max (36.0, std::ceil (double (label.DesiredSize ().Width)) + 32.0);
      button.Loaded ([model= std::weak_ptr<tool_slot> (slot)] (auto&&,auto&&) {
        if (auto live= model.lock ()) center_caption (*live);
      });
      button.RegisterPropertyChangedCallback (xc::Control::TemplateProperty (),
        [model= std::weak_ptr<tool_slot> (slot)] (auto&&,auto&&) {
          if (auto live= model.lock ()) label_position (*live,false);
        });
    }
    slot->control= button;
    slot->command= button;
    set_icon (*slot);
    auto weak= weak_from_this ();
    auto model= std::weak_ptr<tool_slot> (slot);
    if (item.type == kind::submenu) {
      auto source= [model] {
        auto live= model.lock ();
        auto children= live ? live->model.children : decltype (item.children) {};
        return children ? children () : winui_menu {};
      };
      auto notify= [weak] (bool opened) {
        if (auto row= weak.lock ()) {
          if (opened) ++row->open_flyouts;
          else {
            if (row->open_flyouts) --row->open_flyouts;
            row->after_close (true);
          }
        }
      };
      slot->control.as<xc::AppBarButton> ().Flyout (winui_command_flyout (weak, source, notify));
    }
    else button.Click ([weak,model] (inspectable const& sender, auto&&) {
      if (auto live= model.lock ()) winui_activate_tool (weak, live->model, sender.as<xaml::FrameworkElement> ());
    });
  }

  std::shared_ptr<tool_slot> create (winui_toolbar_item item) {
    auto slot= std::make_shared<tool_slot> ();
    slot->model= std::move (item);
    auto const& m= slot->model;
    if (m.presentation == toolbar_control::spacer) {
      xc::AppBarElementContainer spacer;
      slot->primary_width= m.width;
      spacer.IsTabStop (false);
      slot->command= spacer;
    }
    else if (m.type == kind::separator) {
      slot->command= xc::AppBarSeparator ();
      slot->primary_width= 12;
    }
    else if (m.presentation != toolbar_control::normal) {
      field (slot);
      slot->primary_width= slot->control.Width ();
    }
    else if (m.checkable && m.type == kind::command) button (xc::AppBarToggleButton (), slot);
    else button (xc::AppBarButton (), slot);
    if (slot->control) {
      auto name= !m.tooltip.empty () ? m.tooltip : m.label;
      automation::SetName (slot->control, name);
      if (!m.icon.empty ()) automation::SetAutomationId (slot->control, L"TeXmacsTool_" + m.icon);
      if (!m.tooltip.empty ()) xc::ToolTipService::SetToolTip (slot->control, winrt::box_value (winrt::hstring (m.tooltip)));
    }
    sync (*slot);
    return slot;
  }

  void update (winui_toolbar entries) {
    bool same= entries.size () == slots.size ();
    for (size_t i= 0; same && i < entries.size (); ++i) same= same_shape (slots[i]->model, entries[i]);
    if (same) {
      pending.reset ();
      for (size_t i= 0; i < entries.size (); ++i) {
        slots[i]->model= std::move (entries[i]);
        sync (*slots[i]);
      }
    }
    else if (active ()) pending= std::move (entries);
    else {
      pending.reset ();
      bar.PrimaryCommands ().Clear ();
      bar.SecondaryCommands ().Clear ();
      slots.clear ();
      for (auto& entry: entries) slots.push_back (create (std::move (entry)));
      arrange (true);
    }
  }
};

winui_toolbars::winui_toolbars (HWND hwnd): host (hwnd) {}

bool winui_toolbars::set (int index, winui_toolbar items) {
  if (index < 0 || index >= int (rows.size ())) return false;
  auto& row= rows[index];
  unsigned position= 0;
  for (int i= 0; i < index; ++i) if (rows[i]) ++position;
  if (items.empty ()) {
    if (row) {
      panel.Children ().RemoveAt (position);
      row.reset ();
    }
    return false;
  }
  if (!row) {
    row= std::make_shared<winui_toolbar_row> (host, index);
    row->bar.Width (width);
    row->initialize ();
    panel.Children ().InsertAt (position, row->bar);
    row->refresh_images ();
  }
  row->update (std::move (items));
  return true;
}

int winui_toolbars::height () const {
  return row_height * int (panel.Children ().Size ());
}

bool winui_toolbars::active () const {
  for (auto const& row: rows) if (row && row->active ()) return true;
  return false;
}

void winui_toolbars::resize (double client_width) {
  if (width == client_width) return;
  width= client_width;
  panel.Width (width);
  panel.HorizontalAlignment (xaml::HorizontalAlignment::Left);
  for (auto const& row: rows) if (row) {
    row->bar.Width (width);
    row->arrange ();
  }
}

void winui_toolbars::refresh_images () {
  for (auto const& row: rows) if (row) row->refresh_images ();
}
