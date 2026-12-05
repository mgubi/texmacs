/******************************************************************************
* Native buttons in a tiled WinUI menu, preserving original Scheme actions.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_palette.hpp"
#include "winui_toolbars.hpp"
#include <algorithm>
#include <winrt/Windows.Foundation.Collections.h>
#include <winrt/Windows.System.h>
#include <winrt/Microsoft.UI.Xaml.Automation.h>
#include <winrt/Microsoft.UI.Xaml.Controls.Primitives.h>
#include <winrt/Microsoft.UI.Xaml.Input.h>
#include <winrt/Microsoft.UI.Xaml.Markup.h>

namespace xaml= winrt::Microsoft::UI::Xaml;
namespace xc= xaml::Controls;
namespace xp= xc::Primitives;
using automation= xaml::Automation::AutomationProperties;
using kind= winui_menu_item::kind;
using inspectable= winrt::Windows::Foundation::IInspectable;

namespace {
  void focus_cell (xc::Grid const& grid, int index, int step) {
    int size= int (grid.Children ().Size ());
    for (; index >= 0 && index < size; index += step) {
      auto cell= grid.Children ().GetAt (index).try_as<xc::Control> ();
      if (cell && cell.IsEnabled () && cell.Focus (xaml::FocusState::Keyboard)) return;
    }
  }
}

xc::MenuFlyoutItem winui_palette (winui_menu_item entry, winui_action_owner owner,
                                 std::function<void()> dismiss) {
  // MenuFlyout accepts MenuFlyoutItemBase children. The item hosts a grid
  // through its template so cells retain native button input and UIA peers.
  auto row= xaml::Markup::XamlReader::Load (LR"(
    <MenuFlyoutItem xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation"
        xmlns:x="http://schemas.microsoft.com/winfx/2006/xaml" Padding="0" MinHeight="0">
      <MenuFlyoutItem.Template>
        <ControlTemplate TargetType="MenuFlyoutItem">
          <ContentPresenter Content="{TemplateBinding Tag}" HorizontalAlignment="Left"/>
        </ControlTemplate>
      </MenuFlyoutItem.Template>
    </MenuFlyoutItem>)").as<xc::MenuFlyoutItem> ();
  automation::SetAutomationId (row, L"TeXmacsPalette");
  if (!entry.label.empty ()) automation::SetName (row, entry.label);
  xc::Grid grid;
  grid.Padding ({4,3,4,3});
  int columns= std::max (1, std::min (entry.columns, int (entry.cells.size ())));
  for (int i= 0; i < columns; ++i) {
    xc::ColumnDefinition column;
    column.Width ({1,xaml::GridUnitType::Auto});
    grid.ColumnDefinitions ().Append (column);
  }
  auto weak= winrt::make_weak (grid);
  auto live= owner.lock ();
  if (!live) return row;
  auto dpi= GetDpiForWindow (live->host);
  auto resources= xaml::Application::Current ().Resources ();
  auto subtle= winrt::box_value (L"SubtleButtonStyle");
  for (int i= 0; i < int (entry.cells.size ()); ++i) {
    auto item= std::move (entry.cells[i]);
    if (i % columns == 0) {
      xc::RowDefinition line;
      line.Height ({1,xaml::GridUnitType::Auto});
      grid.RowDefinitions ().Append (line);
    }
    xp::ButtonBase button {nullptr};
    if (item.checkable && item.type == kind::command) {
      xp::ToggleButton toggle;
      toggle.IsChecked (item.checked);
      button= toggle;
    }
    else {
      xc::Button action;
      if (resources.HasKey (subtle)) action.Style (resources.Lookup (subtle).as<xaml::Style> ());
      if (item.type == kind::submenu && item.children)
        action.Flyout (winui_command_flyout (owner, item.children, [] (bool) {}));
      button= action;
    }
    button.MinWidth (26); button.MinHeight (26);
    button.Padding ({3,2,3,2});
    button.CornerRadius ({3,3,3,3});
    button.IsEnabled (item.enabled && item.type != kind::heading && item.type != kind::separator);
    std::wstring name= item.tooltip.empty () ? item.label : item.tooltip;
    automation::SetName (button, name);
    automation::SetAutomationId (button, std::wstring (L"TeXmacsPaletteCell_") + std::to_wstring (i));
    if (!name.empty ()) xc::ToolTipService::SetToolTip (button, winrt::box_value (winrt::hstring (name)));
    if (!item.icon.empty () || item.render_icon) {
      // Use the cell's final inherited theme once it is in the flyout tree.
      auto update_image= [icon= item.icon, preview= item.render_icon, dpi] (inspectable const& sender, auto&&) {
        auto cell= sender.as<xp::ButtonBase> ();
        if (!cell.IsLoaded ()) return;
        winui_menu_item graphic;
        graphic.icon= icon; graphic.render_icon= preview;
        if (auto image= winui_toolbar_image (graphic, dpi, cell.ActualTheme () == xaml::ElementTheme::Dark))
          cell.Content (image);
      };
      button.Loaded (update_image);
      button.ActualThemeChanged (update_image);
    }
    if (item.icon.empty () && !item.render_icon)
      button.Content (winrt::box_value (winrt::hstring (item.label)));
    if (item.type != kind::submenu)
      button.Click ([item= std::move (item), owner, dismiss] (inspectable const& sender, auto&&) {
        if (dismiss) dismiss ();
        winui_activate_tool (owner, item, sender.as<xaml::FrameworkElement> ());
      });
    button.KeyDown ([weak,i,columns] (auto&&, xaml::Input::KeyRoutedEventArgs const& e) {
      using key= winrt::Windows::System::VirtualKey;
      int step= 0;
      if (e.Key () == key::Left) step= -1;
      if (e.Key () == key::Right) step= 1;
      if (e.Key () == key::Up) step= -columns;
      if (e.Key () == key::Down) step= columns;
      if (!step) return;
      if (auto grid= weak.get ()) {
        int next= i+step;
        if (next < 0 || next >= int (grid.Children ().Size ())) return;
        e.Handled (true);
        focus_cell (grid, next, step);
      }
    });
    xc::Grid::SetColumn (button,i % columns);
    xc::Grid::SetRow (button,i / columns);
    grid.Children ().Append (button);
  }
  row.Tag (grid);
  row.GotFocus ([weak] (inspectable const& sender, xaml::RoutedEventArgs const& e) {
    if (sender != e.OriginalSource ()) return;
    if (auto grid= weak.get ()) focus_cell (grid, 0, 1);
  });
  return row;
}
