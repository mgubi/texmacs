/******************************************************************************
* Native window prompts and transient feedback.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_popups.hpp"
#include <cwchar>
#include <deque>
#include <shcore.h>
#include <winrt/Windows.Foundation.Collections.h>
#include <winrt/Windows.Storage.h>
#include <winrt/Windows.Storage.Streams.h>
#include <winrt/Windows.UI.h>
#include <winrt/Microsoft.UI.Dispatching.h>
#include <winrt/Microsoft.UI.Xaml.Automation.h>
#include <winrt/Microsoft.UI.Xaml.Controls.Primitives.h>
#include <winrt/Microsoft.UI.Xaml.Input.h>
#include <winrt/Microsoft.UI.Xaml.Markup.h>
#include <winrt/Microsoft.UI.Xaml.Media.h>
#include <winrt/Microsoft.UI.Xaml.Media.Imaging.h>

namespace ui= winrt::Microsoft::UI;
namespace xaml= ui::Xaml;
namespace xc= xaml::Controls;

namespace {
  using native_color= winrt::Windows::UI::Color;
  native_color unpack_rgba (unsigned c) {
    return {uint8_t (c), uint8_t (c>>24), uint8_t (c>>16), uint8_t (c>>8)};
  }

  struct selected_preset { int index= -1; native_color color {}; };

  winrt::fire_and_forget load_pattern_preview (xc::Image image, std::wstring path) {
    if (image.Source ()) co_return;
    try {
      using namespace winrt::Windows::Storage;
      Streams::IRandomAccessStream stream {nullptr};
      winrt::check_hresult (CreateRandomAccessStreamOnFile (path.c_str (),
        DWORD (FileAccessMode::Read), winrt::guid_of<Streams::IRandomAccessStream> (),
        winrt::put_abi (stream)));
      xaml::Media::Imaging::BitmapImage thumbnail;
      thumbnail.DecodePixelType (xaml::Media::Imaging::DecodePixelType::Logical);
      thumbnail.DecodePixelWidth (24);
      image.Source (thumbnail);
      co_await thumbnail.SetSourceAsync (stream);
    }
    catch (winrt::hresult_error const&) {
      // A missing or unsupported preview still leaves the named preset usable.
      image.Visibility (xaml::Visibility::Collapsed);
    }
  }

  xc::StackPanel color_panel (xc::ColorPicker const& picker,
                              std::vector<winui_prompt::preset> const& presets,
                              std::shared_ptr<selected_preset> selected) {
    xc::StackPanel panel;
    panel.Spacing (6);
    if (!presets.empty ()) {
      xc::ComboBox box;
      box.HorizontalAlignment (xaml::HorizontalAlignment::Stretch);
      xaml::Automation::AutomationProperties::SetAutomationId (box, L"TeXmacsColorPresets");
      for (auto const& preset: presets) {
        xc::ComboBoxItem choice;
        xc::StackPanel swatch;
        swatch.Orientation (xc::Orientation::Horizontal);
        swatch.Spacing (8);
        if (preset.color) {
          xc::Border chip;
          chip.Width (16); chip.Height (16);
          chip.Background (xaml::Media::SolidColorBrush (unpack_rgba (preset.rgba)));
          chip.CornerRadius ({2,2,2,2});
          swatch.Children ().Append (chip);
        }
        else if (!preset.image_path.empty ()) {
          xc::Image image;
          image.Width (24); image.Height (20);
          // Show the full color range even for long, narrow gradient presets.
          image.Stretch (xaml::Media::Stretch::Fill);
          image.Loaded ([path= preset.image_path] (auto const& sender, auto&&) {
            load_pattern_preview (sender.template as<xc::Image> (), path);
          });
          swatch.Children ().Append (image);
        }
        xc::TextBlock text;
        text.Text (preset.name);
        swatch.Children ().Append (text);
        choice.Content (swatch);
        xaml::Automation::AutomationProperties::SetName (choice, preset.name);
        box.Items ().Append (choice);
      }
      auto weak_picker= winrt::make_weak (picker);
      box.SelectionChanged ([weak_picker,selected,presets] (winrt::Windows::Foundation::IInspectable const& sender, auto&&) {
        auto current= weak_picker.get ();
        int index= sender.as<xc::ComboBox> ().SelectedIndex ();
        selected->index= index;
        if (!current || index < 0) return;
        auto const& choice= presets[index];
        selected->color= choice.color ? unpack_rgba (choice.rgba) : current.Color ();
        if (choice.color) current.Color (selected->color);
      });
      picker.ColorChanged ([weak= winrt::make_weak (box), selected] (auto&&, xc::ColorChangedEventArgs const& args) {
        if (selected->index >= 0 && args.NewColor () != selected->color)
          if (auto box= weak.get ()) box.SelectedIndex (-1);
      });
      if (presets[0].color) box.SelectedIndex (0);
      panel.Children ().Append (box);
    }
    panel.Children ().Append (picker);
    return panel;
  }
}

struct winui_popups::state: winui_action_context, std::enable_shared_from_this<state> {
  xc::Grid root;
  xc::MenuFlyout context {nullptr};
  xc::ContentDialog dialog {nullptr};
  xc::ToolTip tip {nullptr};
  xc::Border progress {nullptr};
  xc::TextBlock progress_label {nullptr};
  xaml::FrameworkElement::ActualThemeChanged_revoker theme_changed;
  std::deque<winui_prompt> queue;
  std::vector<std::wstring> waits;
  unsigned open_menus= 0;
  static inline thread_local std::weak_ptr<state> shortcut_target;
  UINT held_shortcut= 0;
  bool closing= false;
  bool reopen= false;

  bool field_has_focus () const {
    auto xaml_root= root.XamlRoot ();
    if (!xaml_root) return false;
    auto node= xaml::Input::FocusManager::GetFocusedElement (xaml_root).try_as<xaml::DependencyObject> ();
    for (; node; node= xaml::Media::VisualTreeHelper::GetParent (node))
      if (node.try_as<xc::TextBox> () || node.try_as<xc::PasswordBox> () ||
          node.try_as<xc::RichEditBox> () || node.try_as<xc::ComboBox> () ||
          node.try_as<xc::ContentDialog> ()) return true;
    return false;
  }

  void open_at_restored_caret () {
    if (!held_shortcut && !reopen) return;
    HWND edit= FindWindowExW (host, nullptr, L"EDIT", nullptr);
    if (dialog || open_menus || !edit || GetFocus () != edit || !winui_owns_foreground (host)) {
      held_shortcut= 0;
      reopen= false;
    }
    if (reopen) {
      reopen= false;
      SendMessageW (host, WM_CONTEXTMENU, reinterpret_cast<WPARAM> (edit), -1);
    }
  }

  state (HWND hwnd, xc::Grid const& panel): winui_action_context {hwnd}, root (panel) {}

  void next () {
    if (dialog || queue.empty () || !root.XamlRoot ()) return;
    auto item= std::move (queue.front ());
    queue.pop_front ();
    dialog= xc::ContentDialog ();
    dialog.XamlRoot (root.XamlRoot ());
    dialog.RequestedTheme (root.ActualTheme ());
    dialog.Title (winrt::box_value (winrt::hstring (item.title)));
    dialog.PrimaryButtonText (item.primary);
    dialog.SecondaryButtonText (item.secondary);
    dialog.CloseButtonText (item.close);
    dialog.DefaultButton (item.primary.empty () ? xc::ContentDialogButton::Close : xc::ContentDialogButton::Primary);
    xc::ColorPicker color {nullptr};
    xc::RadioButtons choices {nullptr};
    auto selected= std::make_shared<selected_preset> ();
    if (item.type == winui_prompt::kind::color) {
      color= xc::ColorPicker ();
      color.IsAlphaEnabled (true);
      xaml::Automation::AutomationProperties::SetAutomationId (color, L"TeXmacsColorPicker");
      color.Color (unpack_rgba (item.rgba));
      dialog.Content (color_panel (color, item.presets, selected));
    }
    else if (!item.choices.empty ()) {
      choices= xc::RadioButtons ();
      choices.Header (winrt::box_value (winrt::hstring (item.text)));
      choices.MaxColumns (1);
      for (auto const& choice: item.choices)
        choices.Items ().Append (winrt::box_value (winrt::hstring (choice)));
      choices.SelectedIndex (0);
      dialog.Content (choices);
    }
    else {
      xc::TextBlock text;
      text.Text (item.text);
      text.TextWrapping (xaml::TextWrapping::Wrap);
      dialog.Content (text);
    }
    xaml::Automation::AutomationProperties::SetAutomationId (dialog, L"TeXmacsDialog");
    auto weak= weak_from_this ();
    dialog.Closed ([weak, item= std::move (item), color, selected, choices] (auto&&, xc::ContentDialogClosedEventArgs const& e) {
      auto live= weak.lock ();
      if (!live) return;
      live->dialog= nullptr;
      auto result= e.Result ();
      std::function<void()> callback;
      if (result == xc::ContentDialogResult::None || (choices && choices.SelectedIndex () < 0))
        callback= item.cancel;
      else if (result == xc::ContentDialogResult::Primary && selected->index >= 0 && item.select)
        callback= [reply= item.select, i= unsigned (selected->index)] { reply (i); };
      else if (item.answer && result != xc::ContentDialogResult::None) {
        std::wstring answer= result == xc::ContentDialogResult::Primary ? item.primary : item.secondary;
        if (choices) answer= item.choices.at (choices.SelectedIndex ());
        else if (color) {
          auto c= color.Color ();
          wchar_t hex[10];
          swprintf_s (hex, L"#%02x%02x%02x%02x", c.R, c.G, c.B, c.A);
          answer= std::wstring (hex, c.A == 255 ? 7 : 9);
        }
        callback= [reply= item.answer, answer] { reply (answer); };
      }
      winui_queue_action (weak, [weak, callback] {
        if (callback) callback ();
        if (auto owner= weak.lock ()) owner->next ();
      });
    });
    dialog.ShowAsync ();
  }
};

winui_popups::winui_popups (HWND hwnd, xc::Grid const& root):
  view (std::make_shared<state> (hwnd, root)) {
  // Dialogs and manually opened tooltips live in the popup root of the island.
  view->theme_changed= root.ActualThemeChanged (winrt::auto_revoke,
    [weak= std::weak_ptr<state> (view)] (auto const& sender, auto&&) {
      if (auto live= weak.lock ()) {
        auto theme= sender.template as<xaml::FrameworkElement> ().ActualTheme ();
        if (live->dialog) live->dialog.RequestedTheme (theme);
        if (live->tip) live->tip.RequestedTheme (theme);
      }
    });
}

winui_popups::~winui_popups ()= default;

bool winui_popups::menu (winui_menu items, int x, int y) {
  if (items.empty () || !view->root.XamlRoot ()) return false;
  if (view->context && view->context.IsOpen ()) view->context.Hide ();
  auto weak= std::weak_ptr<state> (view);
  view->dismiss= [weak] {
    if (auto owner= weak.lock ())
      if (owner->context.IsOpen ()) owner->context.Hide ();
  };
  view->context= winui_command_flyout (view, [items= std::move (items)] { return items; },
    [weak] (bool opened) {
      if (auto owner= weak.lock ()) {
        if (opened) ++owner->open_menus;
        else {
          if (owner->open_menus) --owner->open_menus;
          owner->root.DispatcherQueue ().TryEnqueue (
            ui::Dispatching::DispatcherQueuePriority::Low, [weak] {
              auto window= weak.lock ();
              if (!window || window->open_menus) return;
              window->dismiss= {};
              window->closing= false;
              // The XAML popup may restore its input-site HWND after Click.
              // Return to the document's IME child after Closed has unwound.
              if (!window->dialog && !window->field_has_focus ()) winui_focus_editor (window->host);
              window->open_at_restored_caret ();
            });
        }
      }
    });
  xc::Primitives::FlyoutShowOptions options;
  float scale= GetDpiForWindow (view->host) / 96.f;
  options.Position (winrt::Windows::Foundation::Point {x / scale, y / scale});
  view->context.Closing ([weak] (auto const& sender, auto&&) {
    if (auto owner= weak.lock ()) {
      if (sender.template as<xc::MenuFlyout> () == owner->context) {
        owner->closing= true;
        state::shortcut_target= owner;
      }
    }
  });
  view->closing= false;
  view->held_shortcut= 0;
  view->reopen= false;
  view->context.ShowAt (view->root, options);
  return true;
}

bool winui_popups::route_closing_shortcut (const MSG& msg) {
  if (msg.wParam != VK_APPS && msg.wParam != VK_F10) return false;
  bool down= msg.message == WM_KEYDOWN || msg.message == WM_SYSKEYDOWN;
  bool up= msg.message == WM_KEYUP || msg.message == WM_SYSKEYUP;
  if (!down && !up) return false;
  auto window= state::shortcut_target.lock ();
  if (!window) return false;
  bool closing= window->closing;
  if (!closing && !window->held_shortcut) return false;
  // XAML can return focus through either the popup or the document island.
  HWND host= window->host, root= GetAncestor (msg.hwnd, GA_ROOT);
  HWND edit= FindWindowExW (host, nullptr, L"EDIT", nullptr);
  wchar_t cls[64] {};
  bool popup= winui_owns_popup_site (host, msg.hwnd);
  bool island= root == host && GetClassNameW (msg.hwnd, cls, 64) &&
    wcscmp (cls, L"InputSiteWindowClass") == 0;
  if (window->dialog || (msg.hwnd != edit && msg.hwnd != host && !popup && !island) ||
      ((popup || island) && window->field_has_focus ()) ||
      (GetAncestor (GetForegroundWindow (), GA_ROOT) != root && !winui_owns_foreground (host))) {
    window->held_shortcut= 0;
    window->reopen= false;
    return false;
  }
  UINT key= UINT (msg.wParam);
  if (down) {
    if ((msg.lParam & (LPARAM(1) << 30)) != 0) return window->held_shortcut == key;
    window->held_shortcut= 0;
    if (!closing || GetKeyState (VK_MENU) < 0 || GetKeyState (VK_CONTROL) < 0 ||
        (GetKeyState (VK_SHIFT) < 0) != (key == VK_F10)) return false;
    window->held_shortcut= key;
  }
  else {
    if (window->held_shortcut != key) return false;
    window->held_shortcut= 0;
    window->reopen= true;
    if (!closing) window->open_at_restored_caret ();
  }
  return true;
}

bool winui_popups::prompt (winui_prompt request) {
  if (!view->root.XamlRoot ()) return false;
  view->queue.push_back (std::move (request));
  view->next ();
  return true;
}

void winui_popups::tooltip (std::wstring const& text) {
  if (view->tip) {
    view->tip.IsOpen (false);
    xc::ToolTipService::SetToolTip (view->root, nullptr);
    view->tip= nullptr;
  }
  if (text.empty () || !view->root.XamlRoot ()) return;
  view->tip= xc::ToolTip ();
  view->tip.RequestedTheme (view->root.ActualTheme ());
  view->tip.Placement (xc::Primitives::PlacementMode::Mouse);
  view->tip.Content (winrt::box_value (winrt::hstring (text)));
  xc::ToolTipService::SetToolTip (view->root, view->tip);
  view->tip.IsOpen (true);
}

void winui_popups::progress (std::wstring const& text) {
  // Wait indicators nest while, for example, a file conversion loads fonts.
  if (!text.empty ()) view->waits.push_back (text);
  else if (!view->waits.empty ()) view->waits.pop_back ();
  if (view->waits.empty ()) {
    if (view->progress) view->progress.Visibility (xaml::Visibility::Collapsed);
    return;
  }
  if (!view->progress) {
    view->progress= xaml::Markup::XamlReader::Load (LR"(
      <Border xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation"
          xmlns:x="http://schemas.microsoft.com/winfx/2006/xaml"
          Background="{ThemeResource SolidBackgroundFillColorBaseBrush}"
          BorderBrush="{ThemeResource CardStrokeColorDefaultBrush}" BorderThickness="1"
          CornerRadius="8" Padding="16,10" IsHitTestVisible="False"
          HorizontalAlignment="Center" VerticalAlignment="Center">
        <StackPanel Orientation="Horizontal" Spacing="10">
          <ProgressRing Width="24" Height="24" IsActive="True"/>
          <TextBlock x:Name="StatusText" VerticalAlignment="Center" TextWrapping="Wrap"/>
        </StackPanel>
      </Border>)").as<xc::Border> ();
    view->progress_label= view->progress.FindName (L"StatusText").as<xc::TextBlock> ();
    view->root.Children ().Append (view->progress);
  }
  auto message= view->waits.front ();
  if (view->waits.size () > 1) message += L"\n" + view->waits.back ();
  view->progress_label.Text (message);
  view->progress.Visibility (xaml::Visibility::Visible);
  view->root.UpdateLayout ();
}

bool winui_popups::active () const {
  return view->dialog || owns_context_focus ();
}

bool winui_popups::owns_context_focus () const {
  return bool (view->dismiss);
}
