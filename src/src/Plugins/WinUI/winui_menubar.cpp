/******************************************************************************
* Populate native XAML flyouts from the editor's current menu.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_menubar.hpp"
#include "winui_palette.hpp"
#include "winui_toolbars.hpp"
#include <cmath>
#include <cwchar>
#include <limits>
#include <winrt/Windows.Foundation.Collections.h>
#include <winrt/Windows.System.h>
#include <winrt/Microsoft.UI.Dispatching.h>
#include <winrt/Microsoft.UI.Xaml.Automation.h>
#include <winrt/Microsoft.UI.Xaml.Automation.Peers.h>
#include <winrt/Microsoft.UI.Xaml.Controls.Primitives.h>
#include <winrt/Microsoft.UI.Xaml.Input.h>
#include <optional>
#include <winrt/Microsoft.UI.Xaml.Markup.h>
#include <winrt/Microsoft.UI.Xaml.Media.h>

namespace ui= winrt::Microsoft::UI;
namespace xaml= ui::Xaml;
namespace xc= xaml::Controls;
using inspectable= winrt::Windows::Foundation::IInspectable;
using items_vector= winrt::Windows::Foundation::Collections::IVector<xc::MenuFlyoutItemBase>;
using menu_kind= winui_menu_item::kind;

struct winui_menu_context: winui_action_context {
  struct heading {
    std::shared_ptr<winui_menu_item> source;
    xc::MenuBarItem control {nullptr};
  };
  unsigned open_flyouts= 0;
  winrt::weak_ref<xc::MenuBar> bar;
  std::vector<heading> headings;
  heading overflow;
  size_t visible= 0;
  double available= std::numeric_limits<double>::infinity ();
  std::optional<winui_menu> pending;
  winui_menu extra_commands;
};

bool winui_owns_foreground (HWND host) {
  // A XAML island's InputSiteWindowClass may itself be activated by UIA.
  // Keep a separately owned dialog or another document in the foreground.
  return host && GetAncestor (GetForegroundWindow (), GA_ROOT) == host;
}

bool winui_owns_popup_site (HWND host, HWND target) {
  // During dismissal WinUI can activate the flyout's top-level popup site.
  HWND popup= GetAncestor (target, GA_ROOT);
  wchar_t name[80] {};
  return host && popup && GetAncestor (popup, GA_ROOTOWNER) == host &&
    GetClassNameW (popup, name, 80) &&
    wcscmp (name, L"Microsoft.UI.Content.PopupWindowSiteBridge") == 0;
}

void winui_focus_editor (HWND host) {
  if (!winui_owns_foreground (host) && !winui_owns_popup_site (host, GetForegroundWindow ()))
    return;
  // A child XAML site can still be the active window after UIA invokes a
  // button. Activate its document before focusing the sibling IME child.
  if (GetActiveWindow () != host) SetActiveWindow (host);
  HWND edit= FindWindowExW (host, nullptr, L"EDIT", nullptr);
  SetFocus (edit ? edit : host);
}

namespace {
  using menu_context= std::weak_ptr<winui_menu_context>;

  void return_focus (HWND host) {
    if (IsChild (host, GetFocus ())) winui_focus_editor (host);
  }

  void restore_after_menu (xc::MenuBar const& bar, HWND host) {
    auto root= bar.XamlRoot ();
    if (!root) return;
    auto focused= xaml::Input::FocusManager::GetFocusedElement (root)
      .try_as<xaml::DependencyObject> ();
    // A dismissed submenu can leave XAML focus on the first AppBarButton
    // and Win32 focus in that button's tooltip popup. Preserve focus when
    // the command or a light-dismiss click gave it to a dialog or field.
    bool chrome= !focused;
    for (auto node= focused; node; node= xaml::Media::VisualTreeHelper::GetParent (node)) {
      if (node.try_as<xc::ContentDialog> ()) return;
      if (node == bar || node.try_as<xc::ToolTip> () || node.try_as<xc::MenuFlyoutItemBase> () ||
          node.try_as<xc::AppBarButton> () || node.try_as<xc::AppBarToggleButton> ())
        chrome= true;
    }
    if (chrome) winui_focus_editor (host);
  }

}

void winui_queue_action (winui_action_owner context, std::function<void()> action) {
    // A command can close this window or replace the control raising Click.
    ui::Dispatching::DispatcherQueue::GetForCurrentThread ().TryEnqueue (
      [context, action= std::move (action)] {
        if (auto live= context.lock ()) {
          // Context flyouts restore their document after Closed. Moving
          // focus earlier races the native popup's saved focus target.
          if (action && live->dismiss) live->dismiss ();
          else return_focus (live->host);
          if (action) action ();
        }
      });
  }

namespace {
  void fill_menu (items_vector const& items, winui_menu entries, winui_action_owner context,
                  std::function<void()> dismiss= {});
  void update_headings (std::shared_ptr<winui_menu_context> const& context,
                        xc::MenuBar const& bar, winui_menu entries);
  void fit_headings (winui_menu_context& context, xc::MenuBar const& bar);

  template<typename Item>
  void set_menu_image (Item const& item, winui_menu_item const& entry, winui_action_owner owner) {
    if (entry.icon.empty () && !entry.render_icon) return;
    winui_menu_item graphic;
    graphic.icon= entry.icon;
    graphic.render_icon= entry.render_icon;
    // Set the icon before the presenter measures its icon column. A detached
    // row may inherit a different theme when the flyout is shown.
    auto update= [owner,graphic=std::move (graphic)] (inspectable const& sender, auto&&) {
      if (auto live= owner.lock ()) {
        auto row= sender.as<Item> ();
        row.Icon (winui_toolbar_image (graphic, GetDpiForWindow (live->host),
                                       row.ActualTheme () == xaml::ElementTheme::Dark));
      }
    };
    update (item, nullptr);
    item.ActualThemeChanged (update);
  }

  void append_submenu (items_vector const& items, winui_menu_item entry,
                       winui_action_owner context, std::function<void()> dismiss) {
    xc::MenuFlyoutSubItem sub;
    sub.Text (entry.label);
    set_menu_image (sub, entry, context);
    sub.IsEnabled (entry.enabled && !!entry.children);
    xc::MenuFlyoutSeparator placeholder;
    sub.Items ().Append (placeholder);
    // Pointer and keyboard navigation can populate before the flyout is
    // shown. The placeholder's Loaded event also covers UI Automation.
    auto weak= winrt::make_weak (sub);
    auto source= std::make_shared<decltype(entry.children)> (std::move (entry.children));
    auto populate= [weak, source, context, dismiss] {
      auto item= weak.get ();
      if (!item || !*source || context.expired ()) return;
      auto make_items= std::move (*source);
      auto children= make_items ();
      if (children.empty ()) item.IsEnabled (false);
      else fill_menu (item.Items (), std::move (children), context, dismiss);
    };
    sub.PointerEntered ([populate] (auto&&, auto&&) { populate (); });
    sub.GotFocus ([populate] (auto&&, auto&&) { populate (); });
    placeholder.Loaded ([populate] (auto&&, auto&&) {
      ui::Dispatching::DispatcherQueue::GetForCurrentThread ().TryEnqueue (populate);
    });
    items.Append (sub);
  }

  void fill_menu (items_vector const& items, winui_menu entries, winui_action_owner context,
                  std::function<void()> dismiss) {
    items.Clear ();
    for (auto& entry: entries) {
      if (entry.type == menu_kind::separator) {
        items.Append (xc::MenuFlyoutSeparator ());
        continue;
      }
      if (entry.type == menu_kind::submenu) {
        append_submenu (items, std::move (entry), context, dismiss);
        continue;
      }
      if (entry.type == menu_kind::palette) {
        items.Append (winui_palette (std::move (entry), context, dismiss));
        continue;
      }
      xc::MenuFlyoutItem row {nullptr};
      if (entry.checkable) {
        xc::ToggleMenuFlyoutItem toggle;
        toggle.IsChecked (entry.checked);
        row= toggle;
      }
      else row= xc::MenuFlyoutItem ();
      row.Text (entry.label);
      set_menu_image (row, entry, context);
      if (!entry.shortcut.empty ()) row.KeyboardAcceleratorTextOverride (entry.shortcut);
      bool enabled= entry.enabled && entry.type != menu_kind::heading;
      row.IsEnabled (enabled);
      if (enabled && entry.type == menu_kind::fallback && entry.fallback) {
        row.Click ([context, entry= std::move (entry)] (inspectable const& sender, auto&&) {
          winui_activate_tool (context, entry, sender.as<xaml::FrameworkElement> ());
        });
      }
      else if (enabled && entry.invoke) {
        row.Click ([context, invoke= std::move (entry.invoke)] (auto&&, auto&&) {
          winui_queue_action (context, invoke);
        });
      }
      items.Append (row);
    }
  }

  xc::MenuFlyout find_menu_flyout (xaml::DependencyObject const& parent) {
    // WinUI's MenuBarItem::PopulateContent puts the MenuBarItemFlyout on
    // its template's content button. Its Opening event covers all input paths.
    if (auto button= parent.try_as<xc::Button> ())
      if (auto menu= button.ContextFlyout ().try_as<xc::MenuFlyout> ()) return menu;
    using visual= xaml::Media::VisualTreeHelper;
    for (int i= 0; i < visual::GetChildrenCount (parent); ++i)
      if (auto menu= find_menu_flyout (visual::GetChild (parent, i))) return menu;
    return nullptr;
  }

  xc::MenuBarItem top_menu (std::shared_ptr<winui_menu_item> entry, menu_context context) {
    xc::MenuBarItem item;
    item.Title (entry->label);
    item.IsEnabled (entry->enabled);
    item.Items ().Append (xc::MenuFlyoutSeparator ());
    auto bound= std::make_shared<winrt::weak_ref<xc::MenuFlyout>> ();
    item.Loaded ([entry, context, bound]
                 (inspectable const& sender, auto&&) {
      auto top= sender.as<xc::MenuBarItem> ();
      auto flyout= find_menu_flyout (top);
      if (!flyout) {
        auto children= entry->children;
        fill_menu (top.Items (), children (), context);
        return;
      }
      if (bound->get () == flyout) return;
      *bound= winrt::make_weak (flyout);
      flyout.Opening ([context, entry] (inspectable const& sender, auto&&) {
        if (auto live= context.lock ()) {
          ++live->open_flyouts;
          auto children= entry->children;
          // The heading's Items is mirrored by MenuBarItem. Keep its
          // placeholder for ShowMenuFlyout's nonempty check, and replace
          // the actual presenter's source directly on every opening.
          auto fly= sender.as<xc::MenuFlyout> ();
          fill_menu (fly.Items (), children (), context, [weak= winrt::make_weak (fly)] {
            if (auto own= weak.get ()) own.Hide ();
          });
        }
      });
      flyout.Closed ([context] (auto&&, auto&&) {
        if (auto live= context.lock ()) {
          if (live->open_flyouts) --live->open_flyouts;
          ui::Dispatching::DispatcherQueue::GetForCurrentThread ().TryEnqueue (
            ui::Dispatching::DispatcherQueuePriority::Low, [context] {
              if (auto owner= context.lock ()) {
                if (owner->open_flyouts) return;
                if (auto bar= owner->bar.get ()) {
                  if (owner->pending)
                    update_headings (owner, bar, std::move (*owner->pending));
                  else fit_headings (*owner, bar);
                  restore_after_menu (bar, owner->host);
                }
              }
            });
        }
      });
    });
    return item;
  }

  double heading_width (xc::MenuBarItem const& item) {
    // Include the active template's button padding, scaled text and margins.
    item.ApplyTemplate ();
    item.Measure ({INFINITY, INFINITY});
    return item.DesiredSize ().Width;
  }

  void fit_headings (winui_menu_context& context, xc::MenuBar const& bar) {
    if (context.open_flyouts || !context.overflow.control) return;
    auto& headings= context.headings;
    double used= 0;
    size_t count= 0;
    for (; count < headings.size (); ++count) {
      double w= heading_width (headings[count].control);
      if (used + w > context.available) break;
      used += w;
    }
    bool need_overflow= count < headings.size () || !context.extra_commands.empty ();
    if (need_overflow) {
      double more= heading_width (context.overflow.control);
      while (count && used + more > context.available)
        used -= heading_width (headings[--count].control);
    }
    context.visible= count;
    auto items= bar.Items ();
    auto materialized= count + (need_overflow ? 1 : 0);
    size_t i= 0;
    for (; i < materialized; ++i) {
      auto const& item= i < count ? headings[i].control : context.overflow.control;
      if (i < items.Size () && items.GetAt (uint32_t (i)) == item) continue;
      while (items.Size () > i) items.RemoveAtEnd ();
      items.Append (item);
    }
    while (items.Size () > materialized) items.RemoveAtEnd ();
  }

  void update_headings (std::shared_ptr<winui_menu_context> const& context,
                        xc::MenuBar const& bar, winui_menu entries) {
    // Scheme refreshes the menus when the editor context changes. Removing
    // an existing MenuBarItem also dismisses the flyout anchored on it.
    auto& headings= context->headings;
    bool same= context->overflow.control && entries.size () == headings.size ();
    for (size_t i= 0; same && i < headings.size (); ++i)
      same= entries[i].label == headings[i].source->label;
    if (same) {
      context->pending.reset ();
      for (size_t i= 0; i < headings.size (); ++i) {
        headings[i].control.IsEnabled (entries[i].enabled);
        *headings[i].source= std::move (entries[i]);
      }
      fit_headings (*context, bar);
      return;
    }
    if (context->open_flyouts) {
      context->pending= std::move (entries);
      return;
    }
    context->pending.reset ();
    headings.clear ();
    for (auto& entry: entries) {
      auto heading= std::make_shared<winui_menu_item> (std::move (entry));
      headings.push_back ({heading, top_menu (heading, context)});
    }
    if (!context->overflow.control) {
      auto more= std::make_shared<winui_menu_item> ();
      more->type= menu_kind::submenu;
      more->label= L"\u2026";
      more->children= [weak= menu_context (context)] {
        winui_menu result;
        if (auto live= weak.lock ()) {
          for (size_t i= live->visible; i < live->headings.size (); ++i)
            result.push_back (*live->headings[i].source);
          result.insert (result.end (), live->extra_commands.begin (), live->extra_commands.end ());
        }
        return result;
      };
      context->overflow= {more, top_menu (more, context)};
      auto const& button= context->overflow.control;
      xaml::Automation::AutomationProperties::SetAutomationId (button, L"TeXmacsMenuOverflow");
      auto name= winui_menu_overflow_name ();
      xaml::Automation::AutomationProperties::SetName (button, name);
      xc::ToolTipService::SetToolTip (button, winrt::box_value (winrt::hstring (name)));
    }
    fit_headings (*context, bar);
  }
}

xc::MenuFlyout winui_command_flyout (winui_action_owner context,
                                     std::function<winui_menu()> source,
                                     std::function<void(bool)> on_open) {
  xc::MenuFlyout flyout;
  flyout.Opening ([context, source= std::move (source), on_open]
                  (inspectable const& sender, auto&&) {
    if (!context.expired ()) {
      on_open (true);
      auto fly= sender.as<xc::MenuFlyout> ();
      fill_menu (fly.Items (), source (), context, [weak= winrt::make_weak (fly)] {
        if (auto own= weak.get ()) own.Hide ();
      });
    }
  });
  flyout.Closed ([on_open] (auto&&, auto&&) { on_open (false); });
  return flyout;
}

void winui_activate_tool (winui_action_owner context, winui_menu_item const& item,
                          xaml::FrameworkElement const& anchor) {
  if (item.type != menu_kind::fallback) {
    if (item.invoke) winui_queue_action (context, item.invoke);
    return;
  }
  if (!item.fallback) return;
  POINT p {};
  GetCursorPos (&p);
  auto peer= xaml::Automation::Peers::FrameworkElementAutomationPeer::CreatePeerForElement (anchor);
  if (peer) {
    auto bounds= peer.GetBoundingRectangle ();
    if (bounds.Width > 0 && bounds.Height > 0)
      p= {LONG (bounds.X), LONG (bounds.Y + bounds.Height)};
  }
  winui_queue_action (context, [show= item.fallback, p] { show (p.x,p.y); });
}

winui_menubar::winui_menubar (HWND hwnd):
  context (std::make_shared<winui_menu_context> (winui_menu_context {hwnd})) {}

bool winui_menubar::set (winui_menu entries) {
  if (entries.empty ()) {
    if (control) context= std::make_shared<winui_menu_context> (winui_menu_context {context->host});
    return false;
  }
  if (!control) {
    // The default menu background is transparent. The island has no page
    // behind it, so bind it to the opaque base for the active system theme.
    control= xaml::Markup::XamlReader::Load (
      LR"(<MenuBar xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation" Background="{ThemeResource SolidBackgroundFillColorBaseBrush}"/>)"
    ).as<xc::MenuBar> ();
    context->bar= winrt::make_weak (control);
    control.KeyDown ([weak= menu_context (context)] (auto&&, xaml::Input::KeyRoutedEventArgs const& e) {
      using key= winrt::Windows::System::VirtualKey;
      if (e.Key () == key::Escape || e.Key () == key::F10) {
        if (auto live= weak.lock ()) {
          if (live->open_flyouts) return;
          e.Handled (true);
          return_focus (live->host);
        }
      }
    });
  }
  // WinUI's MenuBar only accepts headings. Keep direct Scheme extension
  // commands in the same native overflow flyout used at narrow widths.
  winui_menu headings;
  context->extra_commands.clear ();
  for (auto& item: entries) {
    if (item.type == menu_kind::submenu && item.children && !item.label.empty ())
      headings.push_back (std::move (item));
    else context->extra_commands.push_back (std::move (item));
  }
  update_headings (context, control, std::move (headings));
  return true;
}

bool winui_menubar::is_open () const {
  return context->open_flyouts != 0;
}

void winui_menubar::resize (double available) {
  context->available= available;
  if (control) fit_headings (*context, control);
}

bool winui_menubar::focus () {
  if (control)
    for (auto const& item: control.Items ())
      if (item.IsEnabled () && item.Focus (xaml::FocusState::Keyboard)) return true;
  return false;
}
