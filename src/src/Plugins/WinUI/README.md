# WinUI 3 on Windows

Build from an x64 Visual Studio developer prompt with CMake, Ninja and the
Windows SDK installed. The unpackaged executable uses the Windows App SDK
2.x runtime. The following commands use SDK 2.7.0 and a static vcpkg triplet.
Run them from the repository root. Set `VCPKG_ROOT` to your vcpkg checkout.

```bat
"%VCPKG_ROOT%\vcpkg" install freetype:x64-windows-static libpng:x64-windows-static zlib:x64-windows-static
nuget install Microsoft.WindowsAppSDK.WinUI -Version 2.7.0 -OutputDirectory deps -ExcludeVersion
cmake -S src -B build -G Ninja -DTEXMACS_GUI=WinUI -DTEXMACS_BUILD_TESTS=ON ^
  -DCMAKE_TOOLCHAIN_FILE="%VCPKG_ROOT%/scripts/buildsystems/vcpkg.cmake" ^
  -DVCPKG_TARGET_TRIPLET=x64-windows-static -DCMAKE_MSVC_RUNTIME_LIBRARY=MultiThreaded ^
  -DWINUI_FOUNDATION=deps/Microsoft.WindowsAppSDK.Foundation ^
  -DWINUI_INTERACTIVE=deps/Microsoft.WindowsAppSDK.InteractiveExperiences ^
  -DWINUI_XAML=deps/Microsoft.WindowsAppSDK.WinUI ^
  -DWINUI_WEBVIEW2=deps/Microsoft.Web.WebView2/lib/Microsoft.Web.WebView2.Core.winmd
cmake --build build
build\TeXmacs\bin\texmacs.exe
```

CMake generates the C++/WinRT headers from the NuGet metadata and copies
the bootstrap DLL next to the executable. Keep the `TeXmacs` directory
together when moving a build.

The WinUI port implements the public TeXmacs widget and editor canvas interfaces
in `src/src/Plugins/WinUI`. The menus, keyboard bindings and file
formats use the same Scheme code as the other editor backends. The native
WinUI menu bar, context menus and four command bars use these commands and
their original submenu providers. The mode and focus bars respond to the
insertion point, and the user bar accepts plugin commands. Each bar has an
overflow menu. Toolbar icons use SVGs, bundled high-resolution bitmaps or
TeXmacs-rendered mathematical previews at the monitor’s display scale.

Status text, scrollbars, fields, lists, tree views and tabs use XAML.
Messages, confirmations and color selection use native dialogs. The color
picker accepts the original TeXmacs presets, background patterns and custom
RGBA values. Editable fields keep the editor’s completion and command
callbacks. Mathematical palettes use native buttons with TeXmacs-rendered
previews. Embedded document editors use the TeXmacs renderer.

Run the headless tests with `ctest --test-dir build --output-on-failure`.
These tests run without a desktop and cover Direct2D drawing, bundled icons,
PDF and raster image conversion, Explorer file-drop data, and headless
opening, PDF export and formula rendering in HTML.
From a logged-in PowerShell desktop, the following test opens an isolated
document, resizes the window and clicks the menu and document with the system
mouse. It opens the native File and Export menus, checks F10 and Escape
navigation and verifies the insertion point by saving through the File menu.
The test compares the visible and overflow icons with the live Scheme menus,
switches between text and math, invokes a custom toolbar command, and checks
the original callbacks for native form controls.
It reports the directory containing the saved document and window captures.

```powershell
.\src\src\Plugins\WinUI\tests\gui\winui-smoke.ps1 -Executable .\build\TeXmacs\bin\texmacs.exe
```

The window-state test uses temporary documents and a private profile. It
checks horizontal wheel input, mouse capture across documents, and window
settings after canceling or confirming a close.

```powershell
.\src\src\Plugins\WinUI\tests\gui\winui-window-state.ps1 -Executable .\build\TeXmacs\bin\texmacs.exe
```

The geometry test restarts the editor and verifies the restored position on
an available display and the fallback when a saved display is unavailable.

```powershell
.\src\src\Plugins\WinUI\tests\gui\winui-geometry.ps1 -Executable .\build\TeXmacs\bin\texmacs.exe
```

With Microsoft Pinyin selected on the Windows desktop, run the following
test to click in the document, type `nihao`, select 你好 with Space and verify
the saved text. It also checks inline composition, Escape cancellation,
keyboard editing and Chinese input in the native footer and search fields. The
search check verifies that only committed text reaches the search command. Add
`-Capture` to save images of the candidate list and the committed text.

```powershell
.\src\src\Plugins\WinUI\tests\gui\winui-pinyin.ps1 -Executable .\build\TeXmacs\bin\texmacs.exe
```

## Windows desktop at 200% display scaling

<img src="screenshots/winui.png" alt="TeXmacs displaying the Gaussian integral in a WinUI 3 window" width="800">

The WinUI 3 menu bar and command bars follow the document and cursor. Each
toolbar retains its TeXmacs icons, commands and dropdowns. Commands that
do not fit are available from that row’s overflow menu. WinUI also provides
the status text, scrollbars and form controls. Direct2D draws the page.
Opening, saving and printing use Windows dialogs.
