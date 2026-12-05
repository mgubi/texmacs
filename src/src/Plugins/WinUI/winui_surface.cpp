/******************************************************************************
* Native WinUI 3 XAML hosting and Direct2D drawing.
* Copyright (C) 2026 TeXmacs Upsilon contributors
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include "winui_surface.hpp"

#include <d2d1_1.h>
#include <d3d11.h>
#include <dwmapi.h>
#include <cmath>
#undef GetCurrentTime
#include <winrt/Windows.Foundation.h>
#include <winrt/Windows.Foundation.Collections.h>
#include <winrt/Windows.Graphics.h>
#include <winrt/Windows.System.h>
#include <winrt/Windows.UI.Xaml.Interop.h>
#include <winrt/Microsoft.UI.Content.h>
#include <winrt/Microsoft.UI.Dispatching.h>
#include <winrt/Microsoft.UI.Input.h>
#include <winrt/Microsoft.UI.Xaml.Controls.h>
#include <winrt/Microsoft.UI.Xaml.Hosting.h>
#include <winrt/Microsoft.UI.Xaml.Input.h>
#include <winrt/Microsoft.UI.Xaml.Markup.h>
#include <winrt/Microsoft.UI.Xaml.Media.Imaging.h>
#include <winrt/Microsoft.UI.Xaml.XamlTypeInfo.h>
#include <winrt/Microsoft.UI.Interop.h>
#include <microsoft.ui.xaml.media.dxinterop.h>
#include <Microsoft.UI.Dispatching.Interop.h>
#include <MddBootstrap.h>
#include "winui_draw.hpp"
#include "winui_menubar.hpp"
#include "winui_toolbars.hpp"
#include "winui_popups.hpp"
#include "winui_accessories.hpp"

namespace ui= winrt::Microsoft::UI;
namespace xaml= ui::Xaml;
using winrt::check_hresult;
using winrt::com_ptr;

namespace {
  ui::Dispatching::DispatcherQueueController dispatcher {nullptr};
  xaml::Hosting::WindowsXamlManager manager {nullptr};
  xaml::Application application {nullptr};
  bool bootstrapped= false;

  // Islands need the WinUI control metadata and theme dictionary for
  // templated controls. The application must precede WindowsXamlManager.
  struct island_application:
    xaml::ApplicationT<island_application, xaml::Markup::IXamlMetadataProvider> {
    xaml::XamlTypeInfo::XamlControlsXamlMetaDataProvider provider;
    island_application () {
      manager= xaml::Hosting::WindowsXamlManager::InitializeForCurrentThread ();
    }
    void OnLaunched (xaml::LaunchActivatedEventArgs const&) {
      Resources ().MergedDictionaries ().Append (xaml::Controls::XamlControlsResources ());
    }
    xaml::Markup::IXamlType GetXamlType (winrt::hstring const& name) {
      return provider.GetXamlType (name);
    }
    xaml::Markup::IXamlType GetXamlType (winrt::Windows::UI::Xaml::Interop::TypeName const& type) {
      return provider.GetXamlType (type);
    }
    winrt::com_array<xaml::Markup::XmlnsDefinition> GetXmlnsDefinitions () {
      return provider.GetXmlnsDefinitions ();
    }
  };

  void forward_pointer (HWND host, xaml::UIElement const& source,
                        xaml::Input::PointerRoutedEventArgs const& event, UINT message) {
    auto point= event.GetCurrentPoint (source);
    auto properties= point.Properties ();
    using update= ui::Input::PointerUpdateKind;
    // A layout change can put the canvas under a stationary pointer. XAML's
    // PointerMoved then reports the previous button update, even when the
    // press and release took place on a toolbar. Only button events can
    // start or finish an editor gesture.
    if (message == WM_LBUTTONDOWN || message == WM_LBUTTONUP) {
      switch (properties.PointerUpdateKind ()) {
      case update::LeftButtonPressed:     message= WM_LBUTTONDOWN; break;
      case update::LeftButtonReleased:    message= WM_LBUTTONUP; break;
      case update::RightButtonPressed:    message= WM_RBUTTONDOWN; break;
      case update::RightButtonReleased:   message= WM_RBUTTONUP; break;
      case update::MiddleButtonPressed:   message= WM_MBUTTONDOWN; break;
      case update::MiddleButtonReleased:  message= WM_MBUTTONUP; break;
      case update::XButton1Pressed: case update::XButton1Released:
      case update::XButton2Pressed: case update::XButton2Released: return;
      default: break;
      }
    }
    unsigned state= (properties.IsLeftButtonPressed () ? MK_LBUTTON : 0) |
                    (properties.IsMiddleButtonPressed () ? MK_MBUTTON : 0) |
                    (properties.IsRightButtonPressed () ? MK_RBUTTON : 0) |
                    (GetKeyState (VK_SHIFT) < 0 ? MK_SHIFT : 0) |
                    (GetKeyState (VK_CONTROL) < 0 ? MK_CONTROL : 0);
    auto pos= point.Position ();
    double scale= GetDpiForWindow (host) / 96.0;
    POINT pt {LONG (std::lround (pos.X * scale)), LONG (std::lround (pos.Y * scale))};
    WPARAM buttons= state;
    if (message == WM_MOUSEWHEEL) {
      if (properties.IsHorizontalMouseWheel ()) message= WM_MOUSEHWHEEL;
      ClientToScreen (host, &pt);
      buttons= MAKEWPARAM (state, properties.MouseWheelDelta ());
    }
    event.Handled (true);
    SendMessageW (host, message, buttons, MAKELPARAM (pt.x, pt.y));
  }

  void initialize_xaml () {
    if (!bootstrapped) {
      // Stable Windows App SDK 2.x runtimes share the 2.0 release family.
      check_hresult (MddBootstrapInitialize (0x00020000, nullptr, {}));
      bootstrapped= true;
    }
    if (!ui::Dispatching::DispatcherQueue::GetForCurrentThread ())
      dispatcher= ui::Dispatching::DispatcherQueueController::CreateOnCurrentThread ();
    if (!application) application= winrt::make<island_application> ().as<xaml::Application> ();
  }

  com_ptr<ID2D1Device> make_device () {
    com_ptr<ID3D11Device> d3d;
    HRESULT hr= D3D11CreateDevice (nullptr, D3D_DRIVER_TYPE_HARDWARE, nullptr,
      D3D11_CREATE_DEVICE_BGRA_SUPPORT, nullptr, 0, D3D11_SDK_VERSION,
      d3d.put (), nullptr, nullptr);
    if (hr < 0)
      check_hresult (D3D11CreateDevice (nullptr, D3D_DRIVER_TYPE_WARP, nullptr,
        D3D11_CREATE_DEVICE_BGRA_SUPPORT, nullptr, 0, D3D11_SDK_VERSION,
        d3d.put (), nullptr, nullptr));
    com_ptr<ID2D1Factory1> factory;
    check_hresult (D2D1CreateFactory (D2D1_FACTORY_TYPE_SINGLE_THREADED,
                                      factory.put ()));
    com_ptr<ID2D1Device> device;
    check_hresult (factory->CreateDevice (d3d.as<IDXGIDevice> ().get (), device.put ()));
    return device;
  }
}

struct winui_surface::state {
  HWND host;
  xaml::Hosting::DesktopWindowXamlSource island;
  xaml::Controls::Grid root= xaml::Markup::XamlReader::Load (
    LR"(<Grid xmlns="http://schemas.microsoft.com/winfx/2006/xaml/presentation" Background="{ThemeResource SolidBackgroundFillColorBaseBrush}"/>)"
  ).as<xaml::Controls::Grid> ();
  xaml::Controls::Image image;
  xaml::Controls::StackPanel chrome;
  winui_menubar menu;
  winui_toolbars toolbars;
  winui_popups popups;
  winui_accessories accessories;
  bool menu_visible= false;
  bool editor_at_reflow= false;
  double menu_height= 0;
  xaml::FrameworkElement::SizeChanged_revoker menu_size_changed;
  xaml::UIElement::KeyDown_revoker toolbar_key;
  xaml::UIElement::GettingFocus_revoker reflow_focus;
  com_ptr<ID2D1Device> device;
  com_ptr<ISurfaceImageSourceNativeWithD2D> bitmap;
  int width= 0, height= 0, client_height= 0;

  state (HWND hwnd, theme preference): host (hwnd), menu (hwnd), toolbars (hwnd),
    popups (hwnd, root) {
    if (preference == theme::light) root.RequestedTheme (xaml::ElementTheme::Light);
    if (preference == theme::dark) root.RequestedTheme (xaml::ElementTheme::Dark);
    if (GetWindowLongPtrW (hwnd, GWL_STYLE) & WS_CAPTION) {
      auto caption_theme= [hwnd] (winrt::Windows::Foundation::IInspectable const& sender, auto&&) {
        BOOL dark= sender.as<xaml::FrameworkElement> ().ActualTheme () == xaml::ElementTheme::Dark;
        DwmSetWindowAttribute (hwnd, DWMWA_USE_IMMERSIVE_DARK_MODE, &dark, sizeof (dark));
      };
      root.Loaded (caption_theme);
      root.ActualThemeChanged (caption_theme);
    }
    island.Initialize (ui::GetWindowIdFromWindow (hwnd));
    image.Stretch (xaml::Media::Stretch::Fill);
    // The visual owns compositor hit testing. Route its pointer events to the
    // same host window that receives native capture and keyboard events.
    auto route= [hwnd, weak= winrt::make_weak (root)] (UINT msg) {
      return [hwnd,msg,weak] (auto&&, xaml::Input::PointerRoutedEventArgs const& e) {
        if (auto panel= weak.get ()) forward_pointer (hwnd, panel, e, msg);
      };
    };
    image.PointerMoved (route (WM_MOUSEMOVE));
    image.PointerPressed (route (WM_LBUTTONDOWN));
    image.PointerReleased (route (WM_LBUTTONUP));
    image.PointerWheelChanged (route (WM_MOUSEWHEEL));
    image.PointerExited (route (WM_MOUSELEAVE));
    root.Children ().Append (image);
    chrome.VerticalAlignment (xaml::VerticalAlignment::Top);
    chrome.Children ().Append (toolbars.panel);
    reflow_focus= root.GettingFocus (winrt::auto_revoke,
      [this] (auto&&, xaml::Input::GettingFocusEventArgs const& event) {
        if (!editor_at_reflow) return;
        auto next= event.NewFocusedElement ().try_as<xaml::Controls::Control> ();
        if (!next || event.FocusState () != xaml::FocusState::Keyboard ||
            (!next.try_as<xaml::Controls::AppBarButton> () &&
             !next.try_as<xaml::Controls::AppBarToggleButton> () && next.Name () != L"MoreButton")) {
          editor_at_reflow= false;
          return;
        }
        // Each command bar can move logical focus as its controls reflow.
        // Keep the document's Win32 keyboard focus through these updates.
        next.DispatcherQueue ().TryEnqueue ([hwnd=host, weak=winrt::make_weak (next)] {
          auto button= weak.get ();
          if (button && button.XamlRoot () &&
              xaml::Input::FocusManager::GetFocusedElement (button.XamlRoot ()) == button)
            winui_focus_editor (hwnd);
        });
      });
    toolbar_key= toolbars.panel.KeyDown (winrt::auto_revoke,
      [this] (auto&&, xaml::Input::KeyRoutedEventArgs const& event) {
        editor_at_reflow= false;
        if (!menu_visible || event.Key () != winrt::Windows::System::VirtualKey::F10 ||
            (GetKeyState (VK_SHIFT) | GetKeyState (VK_CONTROL) | GetKeyState (VK_MENU)) < 0 ||
            toolbars.active () || popups.active () || accessories.active ()) return;
        if (menu.focus ()) event.Handled (true);
      });
    root.Children ().Append (chrome);
    accessories.attach (root, hwnd, route (WM_MOUSEWHEEL));
    island.Content (root);
    island.SiteBridge ().Show ();
  }

  void make_bitmap () {
    if (!device) device= make_device ();
    xaml::Media::Imaging::SurfaceImageSource source (width, height, false);
    auto interop= source.as<ISurfaceImageSourceNativeWithD2D> ();
    check_hresult (interop->SetDevice (device.get ()));
    image.Source (source);
    bitmap= std::move (interop);
  }
};

winui_surface::winui_surface ()= default;
winui_surface::~winui_surface () { close (); }

void winui_surface::attach (HWND parent, theme preference) {
  initialize_xaml ();
  view= std::make_unique<state> (parent, preference);
  RECT client;
  if (GetClientRect (parent, &client)) resize (client.right, client.bottom);
}

void winui_surface::resize (int width, int height) {
  if (!view) return;
  if (width != view->width) {
    HWND edit= FindWindowExW (view->host, nullptr, L"EDIT", nullptr);
    if (edit && GetFocus () == edit) view->editor_at_reflow= true;
  }
  double available= width * 96.0 / GetDpiForWindow (view->host);
  view->menu.resize (available);
  view->toolbars.resize (available);
  view->toolbars.refresh_images ();
  view->menu_height= 0;
  if (view->menu_visible) {
    auto bar= view->menu.control;
    view->menu_height= bar.ActualHeight ();
    // On insertion, the editor asks for its canvas size before XAML's first
    // arrange pass. Measure the themed control with room for scaled text.
    if (view->menu_height == 0) {
      bar.Measure ({float (available), INFINITY});
      view->menu_height= bar.DesiredSize ().Height;
    }
  }
  double top= view->menu_height + view->toolbars.height ();
  if (view->image.Margin ().Top != top) view->image.Margin ({0,top,0,0});
  int content_height= std::max (0, height - chrome_pixels ());
  if (width == view->width && height == view->client_height && content_height == view->height) return;
  if (width != view->width || height != view->client_height)
    view->island.SiteBridge ().MoveAndResize ({0, 0, width, height});
  view->width= width;
  view->height= content_height;
  view->client_height= height;
  view->bitmap= nullptr;
}

bool winui_surface::set_menu (winui_menu items) {
  if (!view) return false;
  bool visible= view->menu.set (std::move (items));
  if (visible != view->menu_visible) {
    view->menu_visible= visible;
    if (visible) {
      auto bar= view->menu.control;
      bar.VerticalAlignment (xaml::VerticalAlignment::Top);
      view->menu_size_changed= bar.SizeChanged (winrt::auto_revoke,
        [host=view->host] (auto&&, xaml::SizeChangedEventArgs const& e) {
          // Finish the XAML layout pass before resizing the editor and IME.
          if (e.NewSize ().Height != e.PreviousSize ().Height)
            PostMessageW (host, chrome_size_changed, 0, 0);
        });
      view->chrome.Children ().InsertAt (0, bar);
    }
    else {
      view->menu_size_changed.revoke ();
      view->chrome.Children ().RemoveAt (0);
      view->menu.control= nullptr;
    }
    resize (view->width, view->client_height);
  }
  return visible;
}

bool winui_surface::set_toolbar (int row, winui_toolbar items) {
  if (!view) return false;
  auto before= view->toolbars.height ();
  bool visible= view->toolbars.set (row, std::move (items));
  if (before != view->toolbars.height ())
    resize (view->width, view->client_height);
  return visible;
}

int winui_surface::menu_pixels () const {
  return view && view->menu_visible ?
    int (std::lround (view->menu_height * GetDpiForWindow (view->host) / 96.0)) : 0;
}

int winui_surface::chrome_pixels () const {
  if (!view) return 0;
  double top= view->image.Margin ().Top;
  return int (std::lround (top * GetDpiForWindow (view->host) / 96.0));
}

bool winui_surface::show_context_menu (winui_menu items, int x, int y) {
  return view && view->popups.menu (std::move (items), x, y);
}

bool winui_surface::show_prompt (winui_prompt request) {
  return view && view->popups.prompt (std::move (request));
}

void winui_surface::show_progress (std::wstring const& text) {
  if (view) view->popups.progress (text);
}

void winui_surface::show_tooltip (std::wstring const& text) {
  if (view) view->popups.tooltip (text);
}

bool winui_surface::menu_open () const {
  return view && ((view->menu_visible && view->menu.is_open ()) ||
                  view->toolbars.active () || view->popups.active () ||
                  view->accessories.active ());
}

bool winui_surface::context_menu_owns_focus () const {
  return view && view->popups.owns_context_focus ();
}

bool winui_surface::focus_menu () {
  if (!view || !view->menu_visible) return false;
  view->editor_at_reflow= false;
  using namespace xaml::Hosting;
  view->island.NavigateFocus (XamlSourceFocusNavigationRequest (
    XamlSourceFocusNavigationReason::First));
  return view->menu.focus ();
}

bool winui_surface::draw (array<winui_op>& ops, double scale) {
  if (!view || view->width <= 0 || view->height <= 0) return false;
  for (int attempt= 0; attempt < 2; ++attempt) {
    if (!view->bitmap) view->make_bitmap ();
    com_ptr<ID2D1DeviceContext> dc;
    POINT offset {};
    RECT bounds {0, 0, view->width, view->height};
    HRESULT hr= view->bitmap->BeginDraw (bounds, __uuidof (ID2D1DeviceContext),
                                         dc.put_void (), &offset);
    if (hr >= 0) {
      // BeginDraw's atlas offset is in physical pixels. Operations and
      // their clip rectangles are in DIPs on the window's current monitor.
      dc->SetDpi (float (96 * scale), float (96 * scale));
      dc->SetTransform (D2D1::Matrix3x2F::Translation (
        float (offset.x / scale), float (offset.y / scale)));
      com_ptr<ID2D1Factory> factory;
      dc->GetFactory (factory.put ());
      // TeXmacs paints each document's paper and artwork. Unpainted panel
      // space shows the XAML root's background, including in dark mode.
      try { winui_draw_ops (dc.get (), factory.get (), ops, true); }
      catch (...) { view->bitmap->EndDraw (); throw; }
      hr= view->bitmap->EndDraw ();
    }
    if (hr >= 0) return true;
    if (hr != DXGI_ERROR_DEVICE_REMOVED && hr != DXGI_ERROR_DEVICE_RESET &&
        hr != D2DERR_RECREATE_TARGET && hr != E_SURFACE_CONTENTS_LOST) check_hresult (hr);
    view->bitmap= nullptr;
    view->device= nullptr;
  }
  return false;
}

void winui_surface::set_accessories (winui_accessory_list controls) {
  if (view) view->accessories.set (std::move (controls), view->image.Margin ().Top);
}

bool winui_surface::accessory_active () const {
  return view && view->accessories.active ();
}

void winui_surface::close () {
  if (view) {
    view->menu_size_changed.revoke ();
    view->island.Close ();
    view.reset ();
  }
}

bool winui_surface::pretranslate (const MSG& message, bool editor_context) {
  return winui_popups::route_closing_shortcut (message) ||
    (!editor_context && manager && ContentPreTranslateMessage (&message));
}

void winui_surface::shutdown () {
  if (manager) { manager.Close (); manager= nullptr; }
  application= nullptr;
  if (dispatcher) { dispatcher.ShutdownQueue (); dispatcher= nullptr; }
  if (bootstrapped) { MddBootstrapShutdown (); bootstrapped= false; }
}
