# Run from an interactive Windows session. All documents and preferences are temporary.
param([Parameter(Mandatory)][string]$Executable, [string]$ScratchRoot = $env:TEMP)
$ErrorActionPreference = 'Stop'
$Executable = (Get-Item $Executable).FullName
$run = [IO.Directory]::CreateDirectory((Join-Path $ScratchRoot ("winui-state-" + [guid]::NewGuid().ToString('N')))).FullName
Write-Output "Window state test files: $run"
Add-Type -AssemblyName UIAutomationTypes, UIAutomationClient
if (!('WinUIWindowState' -as [type])) {
    Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
public static class WinUIWindowState {
    [StructLayout(LayoutKind.Sequential)] struct Rect { public int left, top, right, bottom; }
    [StructLayout(LayoutKind.Sequential)] struct Point { public int x, y; }
    [StructLayout(LayoutKind.Sequential)] struct GuiInfo {
        public int size, flags;
        public IntPtr active, focus, capture, menu, move, caret;
        public Rect caretRect;
    }
    [DllImport("user32")] public static extern IntPtr SetThreadDpiAwarenessContext(IntPtr value);
    [DllImport("user32")] public static extern bool PostMessage(IntPtr h, uint msg, IntPtr w, IntPtr l);
    [DllImport("user32")] static extern IntPtr SendMessage(IntPtr h, uint msg, IntPtr w, IntPtr l);
    public static void TypeChar(IntPtr h, char value) {
        SendMessage(h, 0x102, new IntPtr((int)value), new IntPtr(1)); // WM_CHAR
    }
    [DllImport("user32")] static extern bool GetClientRect(IntPtr h, out Rect r);
    [DllImport("user32")] static extern bool GetWindowRect(IntPtr h, out Rect r);
    [DllImport("user32")] static extern bool ClientToScreen(IntPtr h, ref Point p);
    [DllImport("user32")] static extern bool GetCursorPos(out Point p);
    [DllImport("user32")] static extern bool SetCursorPos(int x, int y);
    [DllImport("user32")] static extern IntPtr WindowFromPoint(Point p);
    [DllImport("user32")] static extern IntPtr GetAncestor(IntPtr h, uint flags);
    [DllImport("user32", CharSet=CharSet.Unicode)] public static extern IntPtr FindWindowEx(IntPtr parent, IntPtr after, string type, string title);
    [DllImport("user32")] static extern void mouse_event(uint flags, int x, int y, int data, UIntPtr extra);
    [DllImport("user32")] static extern uint GetDpiForWindow(IntPtr h);
    [DllImport("user32")] static extern bool SetWindowPos(IntPtr h, IntPtr after, int x, int y, int w, int height, uint flags);
    [DllImport("user32")] static extern uint GetWindowThreadProcessId(IntPtr h, IntPtr pid);
    [DllImport("user32")] static extern bool GetGUIThreadInfo(uint thread, ref GuiInfo info);
    public static IntPtr Captured(IntPtr h) {
        GuiInfo info = new GuiInfo(); info.size = Marshal.SizeOf(info);
        if (!GetGUIThreadInfo(GetWindowThreadProcessId(h, IntPtr.Zero), ref info)) throw new Exception("GetGUIThreadInfo");
        return info.capture;
    }
    public static void Mouse(IntPtr h, uint msg, int delta) {
        Mouse(h, msg, delta, 0);
    }
    public static void Mouse(IntPtr h, uint msg, int delta, int modifiers) {
        Rect r; GetClientRect(h, out r);
        Point p; p.x = r.right / 2; p.y = r.bottom * 2 / 3;
        bool wheel = msg == 0x20a || msg == 0x20e;
        if (wheel) ClientToScreen(h, ref p);
        SendMessage(h, msg, new IntPtr(wheel ? ((delta << 16) | modifiers) : msg == 0x201 ? 1 : 0),
                    new IntPtr((p.y << 16) | (p.x & 0xffff)));
    }
    public static int Width(IntPtr h, int dip) {
        Rect r, c; GetWindowRect(h, out r); GetClientRect(h, out c);
        int px = (int)Math.Round(dip * GetDpiForWindow(h) / 96.0);
        if (!SetWindowPos(h, IntPtr.Zero, 0, 0, px + r.right-r.left-c.right, r.bottom-r.top, 0x16))
            throw new Exception("SetWindowPos");
        GetClientRect(h, out c); return (int)Math.Round(c.right * 96.0 / GetDpiForWindow(h));
    }
    public static void WheelOverCanvas(IntPtr h, int delta) {
        Rect r; GetClientRect(h, out r);
        Point old, p; GetCursorPos(out old);
        p.x = r.right / 2; p.y = r.bottom * 2 / 3; ClientToScreen(h, ref p);
        if (GetAncestor(WindowFromPoint(p), 2) != h) throw new Exception("Test canvas is obscured");
        try {
            SetCursorPos(p.x, p.y);
            mouse_event(0x1000, 0, 0, delta, UIntPtr.Zero);
            System.Threading.Thread.Sleep(100);
        } finally { SetCursorPos(old.x, old.y); }
    }
}
'@
}
$ae = [Windows.Automation.AutomationElement]
function Wait-State([string]$label, [scriptblock]$condition) {
    $deadline = (Get-Date).AddSeconds(25)
    do {
        $value = & $condition
        if ($value) { return $value }
        if ($editor.HasExited) { throw "Editor exited waiting for $label" }
        Start-Sleep -Milliseconds 60
    } while ((Get-Date) -lt $deadline)
    throw "Timed out waiting for $label in $run"
}
function Window-For([string]$title) {
    foreach ($root in $ae::RootElement.FindAll([Windows.Automation.TreeScope]::Children, $owned)) {
        if ($root.Current.ClassName -eq 'TeXmacsWinUI' -and $root.Current.Name.Contains($title)) {
            return [IntPtr]$root.Current.NativeWindowHandle
        }
    }
}
$step = 0
function Request-Step([string]$command) {
    $script:step++
    $prefix = Join-Path $run $script:step
    [IO.File]::WriteAllText("$prefix.tmp", $command)
    [IO.File]::Move("$prefix.tmp", "$prefix.request")
    return Wait-State $command { if ([IO.File]::Exists("$prefix.answer")) { [IO.File]::ReadAllText("$prefix.answer") } }
}
function Width-Slot([IntPtr]$window, [int]$width) {
    $actual = [WinUIWindowState]::Width($window, $width)
    $list = (Request-Step 'widths').Trim('(',')').Replace('"','').Split(' ')
    $slot = [array]::IndexOf($list, [string]$actual)
    if ($slot -lt 0) { throw "Missing saved width $actual in $list" }
    return $slot
}
foreach ($suffix in 'A','B','C') {
    [IO.File]::WriteAllText("$run\Window$suffix.tm", "<TeXmacs|2.1.5>`n`n<style|generic>`n`n<\body>`n  abcCUTxyz`n</body>")
}
$vars = @{
    TEXMACS_PATH = Split-Path (Split-Path $Executable)
    TEXMACS_HOME_PATH = [IO.Directory]::CreateDirectory("$run\profile").FullName
    TEXMACS_WINUI_SHOW = '1'
    WINUI_STATE_INIT = (Join-Path $PSScriptRoot 'winui-window-state.scm').Replace('\','/')
    WINUI_STATE_DIR = $run.Replace('\','/')
}
$previous = @{}
$context = [WinUIWindowState]::SetThreadDpiAwarenessContext([IntPtr](-4))
try {
    foreach ($k in $vars.Keys) {
        $previous[$k] = [Environment]::GetEnvironmentVariable($k)
        [Environment]::SetEnvironmentVariable($k, $vars[$k])
    }
    $editor = Start-Process $Executable -ArgumentList '-X -x "(load (getenv (symbol->string ''WINUI_STATE_INIT)))"' -PassThru -WorkingDirectory $run -RedirectStandardOutput "$run\stdout.log" -RedirectStandardError "$run\stderr.log"
    $null = $editor.Handle
    $owned = [Windows.Automation.PropertyCondition]::new($ae::ProcessIdProperty, $editor.Id)
    $null = Wait-State 'test document' { Test-Path "$run\no-label" }
    $a = Wait-State 'window A' { Window-For 'WindowA' }
    $null = Request-Step 'prepare-edit'
    [WinUIWindowState]::TypeChar($a, '!')
    $edited = Request-Step 'edited'
    if ($edited -ne '((document "abcCUTxyz!") #t)') {
        throw "Typing did not create the expected unsaved edit: $edited"
    }
    $slotA = Width-Slot $a 677
    $before = Request-Step 'scroll'
    foreach ($delta in 60,-60) {
        [WinUIWindowState]::Mouse($a, 0x20e, $delta)
        $after = Request-Step 'scroll'
        if ($after -ne $before) { break }
    }
    if ($before.Split(' ')[0] -eq $after.Split(' ')[0] -or $before.Split(' ')[1] -ne $after.Split(' ')[1]) {
        throw "Horizontal wheel changed the wrong coordinates: $before -> $after"
    }
    Write-Output "PASS: horizontal wheel moves only X ($before -> $after)"
    $nativeBefore = $after
    foreach ($delta in 120,-120) {
        [WinUIWindowState]::WheelOverCanvas($a, $delta)
        $after = Request-Step 'scroll'
        if ($after -ne $nativeBefore) { break }
    }
    if ($nativeBefore.Split(' ')[0] -eq $after.Split(' ')[0] -or $nativeBefore.Split(' ')[1] -ne $after.Split(' ')[1]) {
        throw "System horizontal wheel over the XAML canvas: $nativeBefore -> $after"
    }
    Write-Output "PASS: system horizontal wheel over the XAML canvas ($nativeBefore -> $after)"
    $null = Request-Step 'prepare-pages'
    $vertical = [Windows.Automation.PropertyCondition]::new($ae::AutomationIdProperty, 'TeXmacsVerticalScroll')
    $range = Wait-State 'vertical scrollbar with room for a page' {
        $bar = $ae::FromHandle($a).FindFirst([Windows.Automation.TreeScope]::Descendants, $vertical)
        if ($bar) {
            $pattern = $bar.GetCurrentPattern([Windows.Automation.RangeValuePattern]::Pattern)
            if ($pattern.Current.LargeChange -gt 0 -and $pattern.Current.Maximum -ge $pattern.Current.LargeChange) { $pattern }
        }
    }
    $range.SetValue(0)
    $null = Wait-State 'top of the document' { $range.Current.Value -lt 1 }
    $page = $range.Current.LargeChange
    $zoom = Request-Step 'zoom'
    [WinUIWindowState]::Mouse($a, 0x20a, -120, 0x0c) # Ctrl+Shift, one notch down
    $null = Wait-State 'Ctrl+Shift moved one viewport' { [Math]::Abs($range.Current.Value - $page) -lt 1 }
    [WinUIWindowState]::Mouse($a, 0x20a, 60, 0x04) # Shift, half a notch up
    $null = Wait-State 'Shift moved half a viewport' { [Math]::Abs($range.Current.Value - $page / 2) -lt 1 }
    if ((Request-Step 'zoom') -ne $zoom) { throw 'Paging with the wheel also zoomed the document' }
    [WinUIWindowState]::Mouse($a, 0x20a, 120, 0x08) # Ctrl alone
    if ([double](Request-Step 'zoom') -le [double]$zoom) { throw 'Ctrl+wheel did not zoom in' }
    Write-Output "PASS: Ctrl+Shift and Shift page by the viewport ($page DIPs), Ctrl alone zooms"
    $null = [WinUIWindowState]::PostMessage($a, 0x10, [IntPtr]::Zero, [IntPtr]::Zero)
    $no = [Windows.Automation.PropertyCondition]::new($ae::NameProperty, [IO.File]::ReadAllText("$run\no-label"))
    $button = Wait-State 'unsaved-document confirmation' {
        foreach ($root in $ae::RootElement.FindAll([Windows.Automation.TreeScope]::Children, $owned)) {
            foreach ($b in $root.FindAll([Windows.Automation.TreeScope]::Descendants, $no)) {
                if (!$b.Current.IsOffscreen -and $b.Current.ControlType -eq [Windows.Automation.ControlType]::Button) { return $b }
            }
        }
    }
    $button.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke()
    $null = Request-Step 'new'
    $b = Wait-State 'window B' { Window-For 'WindowB' }
    $slotB = Width-Slot $b 761
    if ($slotA -eq $slotB -or (Width-Slot $a 691) -ne $slotA) { throw 'Canceled close released window A geometry slot' }
    Write-Output 'PASS: canceling a close preserves separate geometry for both live documents'
    [WinUIWindowState]::Mouse($a, 0x201, 0)
    if ([WinUIWindowState]::Captured($a) -ne $a) { throw 'Drag did not take capture in window A' }
    [WinUIWindowState]::Mouse($a, 0x1f, 0)
    [WinUIWindowState]::Mouse($b, 0x201, 0)
    if ([WinUIWindowState]::Captured($b) -ne $b) { throw 'Window A stole capture from window B' }
    [WinUIWindowState]::Mouse($b, 0x202, 0)
    Write-Output 'PASS: canceling a drag routes the next click to the other document'
    [WinUIWindowState]::Mouse($a, 0x201, 0)
    $editB = [WinUIWindowState]::FindWindowEx($b, [IntPtr]::Zero, 'EDIT', $null)
    if ($editB -eq [IntPtr]::Zero) { throw 'Could not find the native input in window B' }
    [WinUIWindowState]::Mouse($editB, 0x201, 0)
    if ([WinUIWindowState]::Captured($a) -ne $editB) { throw 'Native control did not take capture from window A' }
    [WinUIWindowState]::Mouse($editB, 0x202, 0)
    [WinUIWindowState]::Mouse($b, 0x201, 0)
    if ([WinUIWindowState]::Captured($b) -ne $b) { throw 'Unexpected capture loss left a stale grab on A' }
    [WinUIWindowState]::Mouse($b, 0x202, 0)
    Write-Output 'PASS: native capture transfer also releases the original document grab'
    $null = Request-Step 'close-b'
    $null = Request-Step 'third'
    $c = Wait-State 'window C' { Window-For 'WindowC' }
    if ((Width-Slot $c 723) -ne $slotB) { throw 'A destroyed window retained its geometry slot' }
    Write-Output 'PASS: closing from Scheme releases the geometry slot for reuse'
} finally {
    if ($editor) {
        if (!$editor.HasExited) { $editor.Kill(); $editor.WaitForExit() }
        $editor.Dispose()
    }
    foreach ($k in $previous.Keys) { [Environment]::SetEnvironmentVariable($k, $previous[$k]) }
    if ($context -ne [IntPtr]::Zero) { $null = [WinUIWindowState]::SetThreadDpiAwarenessContext($context) }
}
