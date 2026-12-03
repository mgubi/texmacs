# Run on a logged-in Windows desktop with Microsoft Pinyin selected.
# Sends physical keystrokes only while the temporary editor owns the foreground.
[CmdletBinding()]
param (
    [Parameter(Mandatory=$true)][string]$Executable,
    [string]$ResourcePath,
    [string]$ScratchRoot = [IO.Path]::GetTempPath(),
    [switch]$Capture
)
$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName UIAutomationClient,UIAutomationTypes
$Executable = (Get-Item -LiteralPath $Executable).FullName
if (!$ResourcePath) { $ResourcePath = Split-Path (Split-Path $Executable) }
$ResourcePath = (Get-Item -LiteralPath $ResourcePath).FullName
$run = Join-Path $ScratchRoot ('winui-pinyin-' + [guid]::NewGuid().ToString('N'))
$run = [IO.Directory]::CreateDirectory($run).FullName
$document = Join-Path $run 'pinyin.tm'
$ready = Join-Path $run 'ready'
$preedit = Join-Path $run 'preedit'
$init = Join-Path $run 'init.scm'
Write-Output "Test files in $run"
[IO.File]::WriteAllText($document, @'
<TeXmacs|2.1.5>

<style|generic>

<\body>
  A
</body>
'@)
[IO.File]::WriteAllText($init, @'
(use-modules (generic search-widgets))
(define native-search-events 0)
(define native-search-history "")
(tm-define (search-toolbar-keypress what replace?)
  (when (and (pair? what) (string? (car what)))
    (set! native-search-events (+ native-search-events 1))
    (set! native-search-history
      (string-append native-search-history (object->string (map cork->utf8 what)) "\n"))
    (string-save native-search-history (system->url (getenv "TM_PINYIN_EVENTS")))
    (string-save (string-append (number->string native-search-events) "/" (cork->utf8 (car what)))
                 (system->url (getenv "TM_PINYIN_SEARCH"))))
  (former what replace?))
(tm-define (delayed-keyboard-press key t)
  (when (and (string-starts? key "pre-edit:") (> (string-length key) 9))
    (string-save key (system->url (getenv "TM_PINYIN_PREEDIT"))))
  (former key t))
(kbd-map
  ("F12" (begin
           (set-preference "interactive questions" "footer")
           (interactive (lambda (s)
                          (string-save (cork->utf8 s) (system->url (getenv "TM_PINYIN_ANSWER"))))
                        "Pinyin test"))))
(delayed (:idle 500)
  (let ((u (system-literal->url (getenv "TM_PINYIN_DOC"))))
    (load-buffer u)
    (switch-to-buffer* u)
    (keyboard-focus-on "canvas")
    (go-end)
    (string-save "ready" (system->url (getenv "TM_PINYIN_READY")))))
(let poll ()
  (delayed (:pause 100)
    (if (url-exists? (system->url (getenv "TM_PINYIN_OPEN_SEARCH")))
        (begin
          (toolbar-search-start)
          (string-save "opened" (system->url (getenv "TM_PINYIN_SEARCH_OPENED"))))
        (poll))))
'@)

if (-not ('TeXmacsPinyin' -as [type])) {
Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
using System.Text;

public static class TeXmacsPinyin {
    delegate bool EnumProc(IntPtr window, IntPtr arg);
    [DllImport("user32")] static extern bool EnumWindows(EnumProc callback, IntPtr arg);
    [DllImport("user32")] static extern bool IsWindowVisible(IntPtr window);
    [DllImport("user32", CharSet=CharSet.Unicode)] static extern int GetClassName(IntPtr window, StringBuilder text, int length);
    [DllImport("user32", CharSet=CharSet.Unicode)] static extern int GetWindowText(IntPtr window, StringBuilder text, int length);
    [DllImport("user32")] static extern uint GetWindowThreadProcessId(IntPtr window, out int pid);
    [DllImport("user32")] public static extern IntPtr GetForegroundWindow();
    [DllImport("user32")] public static extern bool SetForegroundWindow(IntPtr window);
    [DllImport("user32")] static extern IntPtr GetAncestor(IntPtr window, uint flag);
    [DllImport("user32")] static extern bool GetGUIThreadInfo(uint thread, ref GuiThreadInfo gui);
    [DllImport("user32")] static extern IntPtr GetKeyboardLayout(uint thread);
    [DllImport("user32")] static extern uint MapVirtualKey(uint key, uint kind);
    [DllImport("user32")] static extern uint SendInput(uint count, Input[] data, int size);
    [DllImport("imm32")] static extern IntPtr ImmGetDefaultIMEWnd(IntPtr window);
    [DllImport("user32")] static extern IntPtr SendMessageTimeoutW(IntPtr window, uint msg, UIntPtr wp, IntPtr lp, uint flags, uint ms, out UIntPtr result);
    [DllImport("user32")] static extern bool GetWindowRect(IntPtr window, out Rect rect);
    [DllImport("user32")] static extern uint GetDpiForWindow(IntPtr window);
    [DllImport("user32")] static extern bool GetCursorPos(out Point point);
    [DllImport("user32")] static extern bool SetCursorPos(int x, int y);
    [DllImport("user32")] static extern IntPtr WindowFromPoint(Point point);
    [DllImport("user32")] static extern IntPtr SetThreadDpiAwarenessContext(IntPtr context);
    [StructLayout(LayoutKind.Sequential)] struct Rect { public int left, top, right, bottom; }
    [StructLayout(LayoutKind.Sequential)] struct Point { public int x, y; }
    static Point previousPointer, clickPoint;
    static bool movedPointer;
    [StructLayout(LayoutKind.Sequential)] struct GuiThreadInfo {
        public int size, flags;
        public IntPtr active, focus, capture, menu, move, caret;
        public Rect caretRect;
    }
    [StructLayout(LayoutKind.Sequential)] struct Mouse { public int x, y; public uint data, flags, time; public UIntPtr extra; }
    [StructLayout(LayoutKind.Sequential)] struct Keyboard { public ushort key, scan; public uint flags, time; public UIntPtr extra; }
    [StructLayout(LayoutKind.Explicit)] struct Payload {
        [FieldOffset(0)] public Mouse mouse;
        [FieldOffset(0)] public Keyboard keyboard;
    }
    [StructLayout(LayoutKind.Sequential)] struct Input { public uint type; public Payload payload; }

    public static IntPtr Window(int expectedPid) {
        IntPtr found = IntPtr.Zero;
        EnumWindows(delegate(IntPtr window, IntPtr arg) {
            int pid;
            GetWindowThreadProcessId(window, out pid);
            if (pid != expectedPid || !IsWindowVisible(window)) return true;
            var name = new StringBuilder(256);
            GetClassName(window, name, name.Capacity);
            if (name.ToString() != "TeXmacsWinUI") return true;
            GetWindowText(window, name, name.Capacity);
            if (name.ToString().IndexOf("pinyin.tm", StringComparison.OrdinalIgnoreCase) < 0) return true;
            found = window;
            return false;
        }, IntPtr.Zero);
        return found;
    }

    static IntPtr Focus(IntPtr window) {
        if (GetForegroundWindow() != window) throw new Exception("The test editor lost the foreground");
        int pid;
        uint thread = GetWindowThreadProcessId(window, out pid);
        var gui = new GuiThreadInfo();
        gui.size = Marshal.SizeOf(gui);
        if (!GetGUIThreadInfo(thread, ref gui) || GetAncestor(gui.focus, 2) != window)
            throw new Exception("Keyboard focus is outside the test editor");
        return gui.focus;
    }

    public static int Language(IntPtr window) {
        int pid;
        uint thread = GetWindowThreadProcessId(Focus(window), out pid);
        return (int)(GetKeyboardLayout(thread).ToInt64() & 0xffff);
    }

    public static int ImeState(IntPtr window, uint command) {
        UIntPtr result;
        var ime = ImmGetDefaultIMEWnd(Focus(window));
        if (ime == IntPtr.Zero ||
            SendMessageTimeoutW(ime, 0x0283, (UIntPtr)command, IntPtr.Zero, 2, 1000, out result) == IntPtr.Zero)
            throw new Exception("Cannot query the input method");
        return (int)result.ToUInt64();
    }

    static Input Scan(ushort key, bool up) {
        var input = new Input();
        input.type = 1;
        input.payload.keyboard.scan = (ushort)MapVirtualKey(key, 0);
        if (input.payload.keyboard.scan == 0) throw new Exception("Missing scan code for key " + key);
        input.payload.keyboard.flags = (uint)(8 | (up ? 2 : 0) | (key == 0x25 ? 1 : 0));
        return input;
    }

    public static void Key(IntPtr window, ushort key, bool control) {
        Focus(window);
        var keys = control
            ? new Input[] {Scan(0x11, false), Scan(key, false), Scan(key, true), Scan(0x11, true)}
            : new Input[] {Scan(key, false), Scan(key, true)};
        if (SendInput((uint)keys.Length, keys, Marshal.SizeOf(typeof(Input))) != keys.Length)
            throw new Exception("Could not send all keyboard events");
    }

    public static int[] Bounds(IntPtr window) {
        Focus(window);
        Rect r;
        IntPtr previousDpi = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            if (!GetWindowRect(window, out r)) throw new Exception("Cannot find the test window bounds");
        } finally { if (previousDpi != IntPtr.Zero) SetThreadDpiAwarenessContext(previousDpi); }
        return new int[] {r.left, r.top, r.right-r.left, r.bottom-r.top};
    }

    public static void ClickDocument(IntPtr window) {
        IntPtr previousDpi = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Rect caret;
            // The native text input is anchored at the drawn insertion point.
            if (!GetWindowRect(Focus(window), out caret) || !GetCursorPos(out previousPointer))
                throw new Exception("Cannot locate the text caret or pointer");
            // Click the blank portion of this one-letter line even when the
            // initial focus repaint still reports the beginning of the line.
            clickPoint.x = caret.right + (int)GetDpiForWindow(window) / 2;
            clickPoint.y = caret.top - 4;
            if (GetAncestor(WindowFromPoint(clickPoint), 2) != window)
                throw new Exception("The document click would reach another window");
            if (!SetCursorPos(clickPoint.x, clickPoint.y)) throw new Exception("Cannot move the pointer");
            movedPointer = true;
            System.Threading.Thread.Sleep(80);
            Point actual;
            Focus(window);
            if (!GetCursorPos(out actual) || !actual.Equals(clickPoint) || GetAncestor(WindowFromPoint(actual), 2) != window)
                throw new Exception("The pointer moved outside the test document");
            var buttons = new Input[2];
            buttons[0].payload.mouse.flags = 2;
            buttons[1].payload.mouse.flags = 4;
            if (SendInput(2, buttons, Marshal.SizeOf(typeof(Input))) != 2) throw new Exception("Mouse click failed");
        } finally { if (previousDpi != IntPtr.Zero) SetThreadDpiAwarenessContext(previousDpi); }
    }

    public static void RestorePointer() {
        IntPtr previousDpi = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Point actual;
            if (movedPointer && GetCursorPos(out actual) && actual.Equals(clickPoint))
                SetCursorPos(previousPointer.x, previousPointer.y);
            movedPointer = false;
        } finally { if (previousDpi != IntPtr.Zero) SetThreadDpiAwarenessContext(previousDpi); }
    }
}
'@
}

function Send-Letters([string]$letters) {
    foreach ($ch in $letters.ToCharArray()) {
        [TeXmacsPinyin]::Key($window, [int]$ch, $false)
        Start-Sleep -Milliseconds 120
    }
}

function Test-NativeFooterFocus([string]$automationId = '') {
    $focused = [Windows.Automation.AutomationElement]::FocusedElement
    if (!$focused) { return $false }
    $control = $focused.Current
    if ($control.ProcessId -ne $process.Id -or
        $control.ControlType -ne [Windows.Automation.ControlType]::Edit -or
        $control.ClassName -ne 'TextBox' -or
        ($automationId -and $control.AutomationId -ne $automationId)) { return $false }
    if ($automationId) { return $true }
    $bounds = [TeXmacsPinyin]::Bounds($window)
    return $control.BoundingRectangle.Top -gt ($bounds[1] + 0.75 * $bounds[3])
}
function Wait-For([string]$description, [scriptblock]$condition, [int]$timeout=8) {
    $timer = [Diagnostics.Stopwatch]::StartNew()
    do {
        if ($process.HasExited) { throw "Editor exited during $description" }
        if (& $condition) { return }
        Start-Sleep -Milliseconds 100
    } while ($timer.Elapsed.TotalSeconds -lt $timeout)
    throw "Timed out waiting for $description"
}
function Save-Snapshot([string]$name) {
    if (!$Capture) { return }
    Add-Type -AssemblyName System.Drawing
    $bounds = [TeXmacsPinyin]::Bounds($window)
    $bitmap = New-Object Drawing.Bitmap($bounds[2], $bounds[3])
    $graphics = [Drawing.Graphics]::FromImage($bitmap)
    try {
        $graphics.CopyFromScreen($bounds[0], $bounds[1], 0, 0, $bitmap.Size)
        $bitmap.Save((Join-Path $run $name), [Drawing.Imaging.ImageFormat]::Png)
    } finally { $graphics.Dispose(); $bitmap.Dispose() }
}

$childEnv = @{
    TEXMACS_HOME_PATH = Join-Path $run 'profile'
    TEXMACS_PATH = $ResourcePath
    TM_PINYIN_INIT = $init.Replace('\', '/')
    TM_PINYIN_DOC = $document
    TM_PINYIN_READY = $ready
    TM_PINYIN_PREEDIT = $preedit
    TM_PINYIN_ANSWER = Join-Path $run 'answer'
    TM_PINYIN_SEARCH = Join-Path $run 'search'
    TM_PINYIN_EVENTS = Join-Path $run 'search-events'
    TM_PINYIN_OPEN_SEARCH = Join-Path $run 'open-search'
    TM_PINYIN_SEARCH_OPENED = Join-Path $run 'search-opened'
}
$previous = [TeXmacsPinyin]::GetForegroundWindow()
$previousEnv = @{}
try {
    foreach ($key in $childEnv.Keys) {
        $previousEnv[$key] = [Environment]::GetEnvironmentVariable($key, 'Process')
        [Environment]::SetEnvironmentVariable($key, $childEnv[$key], 'Process')
    }
    $arguments = '-X -x "(load (getenv (symbol->string ''TM_PINYIN_INIT)))"'
    $process = Start-Process -FilePath $Executable -ArgumentList $arguments -WorkingDirectory $run -RedirectStandardOutput (Join-Path $run 'stdout') -RedirectStandardError (Join-Path $run 'stderr') -PassThru
    $null = $process.Handle
} finally {
    foreach ($key in $previousEnv.Keys) {
        [Environment]::SetEnvironmentVariable($key, $previousEnv[$key], 'Process')
    }
}
$window = [IntPtr]::Zero
$toggled = $false
try {
    Wait-For 'editor startup' { (Test-Path $ready) -and ([TeXmacsPinyin]::Window($process.Id) -ne [IntPtr]::Zero) } 60
    $window = [TeXmacsPinyin]::Window($process.Id)
    $null = [TeXmacsPinyin]::SetForegroundWindow($window)
    Wait-For 'test editor foreground' { [TeXmacsPinyin]::GetForegroundWindow() -eq $window }
    [TeXmacsPinyin]::ClickDocument($window)
    Start-Sleep -Milliseconds 200
    if ([TeXmacsPinyin]::Language($window) -ne 0x0804) {
        throw 'Select Microsoft Pinyin before running this test'
    }
    if ([TeXmacsPinyin]::ImeState($window, 5) -ne 1) { throw 'Input method is disabled on the focused editor' }
    if (([TeXmacsPinyin]::ImeState($window, 1) -band 1) -eq 0) {
        [TeXmacsPinyin]::Key($window, 0x10, $false)
        $toggled = $true
        Wait-For 'Chinese conversion mode' { ([TeXmacsPinyin]::ImeState($window, 1) -band 1) -ne 0 }
    }

    Send-Letters 'NIHAO'
    Wait-For 'inline nihao preedit' {
        (Test-Path $preedit) -and ([IO.File]::ReadAllText($preedit) -match "pre-edit:[0-9]+:ni'?hao")
    }
    Start-Sleep -Milliseconds 300
    Save-Snapshot 'candidate.png'
    [TeXmacsPinyin]::Key($window, 0x20, $false) # Space selects the first candidate
    Start-Sleep -Milliseconds 200
    [TeXmacsPinyin]::Key($window, 0x53, $true)
    $expected = 'A\<#4F60\>\<#597D\>'
    Wait-For 'single committed phrase' { [IO.File]::ReadAllLines($document) -ccontains "  $expected" }
    Save-Snapshot 'committed.png'

    Send-Letters 'NI'
    [TeXmacsPinyin]::Key($window, 0x1b, $false) # Escape cancels uncommitted input
    Start-Sleep -Milliseconds 150
    [TeXmacsPinyin]::Key($window, 0x25, $false) # Left, then Backspace removes just the first Chinese character
    [TeXmacsPinyin]::Key($window, 0x08, $false)
    [TeXmacsPinyin]::Key($window, 0x53, $true)
    Wait-For 'cancelled composition and subsequent keyboard edits' {
        [IO.File]::ReadAllLines($document) -ccontains '  A\<#597D\>'
    }
    Write-Output 'PASS document click, Microsoft Pinyin preedit, candidate selection, cancellation, Left, Backspace and Ctrl+S'
    [TeXmacsPinyin]::Key($window, 0x7b, $false) # F12 opens a one-line footer prompt
    Wait-For 'focused native XAML TextBox in the footer' { Test-NativeFooterFocus }
    Send-Letters 'NIHAO'
    Start-Sleep -Milliseconds 250
    Save-Snapshot 'footer-candidate.png'
    [TeXmacsPinyin]::Key($window, 0x20, $false)
    Start-Sleep -Milliseconds 150
    [TeXmacsPinyin]::Key($window, 0x0d, $false)
    $answer = Join-Path $run 'answer'
    Wait-For 'selected Chinese text in the prompt callback' {
        (Test-Path $answer) -and ([IO.File]::ReadAllText($answer) -ceq ([string][char]0x4f60 + [char]0x597d))
    }
    Write-Output 'PASS Microsoft Pinyin in the native XAML footer prompt'
    [IO.File]::WriteAllText((Join-Path $run 'open-search'), 'open')
    Wait-For 'real toolbar-search-start command' { Test-Path (Join-Path $run 'search-opened') }
    try {
        Wait-For 'focused native search TextBox' { Test-NativeFooterFocus 'search' }
    } catch {
        $focus = [Windows.Automation.AutomationElement]::FocusedElement
        if ($focus -and $focus.Current.ProcessId -eq $process.Id) {
            Write-Output ("Focus: " + $focus.Current.ClassName + " " + $focus.Current.AutomationId)
        }
        $editor = [Windows.Automation.AutomationElement]::FromHandle($window)
        $edit = [Windows.Automation.PropertyCondition]::new(
            [Windows.Automation.AutomationElement]::ControlTypeProperty,
            [Windows.Automation.ControlType]::Edit)
        foreach ($field in $editor.FindAll([Windows.Automation.TreeScope]::Descendants, $edit)) {
            Write-Output ("Field: " + $field.Current.ClassName + " " + $field.Current.AutomationId)
        }
        Save-Snapshot 'search-focus.png'
        throw
    }
    $search = Join-Path $run 'search'
    $before = if (Test-Path $search) { [IO.File]::ReadAllText($search) } else { '' }
    $count = if ($before) { [int]$before.Split('/')[0] } else { 0 }
    Send-Letters 'NIHAO'
    Start-Sleep -Milliseconds 250
    $pending = if (Test-Path $search) { [IO.File]::ReadAllText($search) } else { '' }
    if ($pending -cne $before) { throw 'Search received uncommitted IME composition text' }
    [TeXmacsPinyin]::Key($window, 0x20, $false)
    $expectedSearch = [string]($count+1) + '/' + [char]0x4f60 + [char]0x597d
    try {
        Wait-For 'one continuous callback containing the composed search text' {
            (Test-Path $search) -and [IO.File]::ReadAllText($search) -ceq $expectedSearch
        }
    } catch {
        $history = Join-Path $run 'search-events'
        if (Test-Path $history) { Write-Output ([IO.File]::ReadAllText($history)) }
        throw
    }
    Send-Letters 'NI'
    [TeXmacsPinyin]::Key($window, 0x1b, $false)
    Start-Sleep -Milliseconds 250
    if (!(Test-NativeFooterFocus 'search') -or [IO.File]::ReadAllText($search) -cne $expectedSearch) {
        throw 'Cancelling a search composition changed the query or closed the field'
    }
    [TeXmacsPinyin]::Key($window, 0x1b, $false)
    Write-Output 'PASS Microsoft Pinyin commit, cancellation and continuous Scheme callbacks in native search'
} finally {
    $ownsForeground = ($window -ne [IntPtr]::Zero -and [TeXmacsPinyin]::GetForegroundWindow() -eq $window)
    try {
        if ($toggled -and $ownsForeground -and !$process.HasExited -and ([TeXmacsPinyin]::ImeState($window, 1) -band 1)) {
            [TeXmacsPinyin]::Key($window, 0x10, $false)
            Start-Sleep -Milliseconds 150
        }
    } finally {
        [TeXmacsPinyin]::RestorePointer()
        if (!$process.HasExited) { $process.Kill(); $process.WaitForExit() }
        $process.Dispose()
        if ($ownsForeground -and $previous -ne [IntPtr]::Zero) { $null = [TeXmacsPinyin]::SetForegroundWindow($previous) }
    }
}
