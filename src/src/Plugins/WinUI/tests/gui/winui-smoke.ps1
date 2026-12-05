# Run in a logged-in Windows session. The test targets only windows of the
# editor process it creates; the user's selection and clipboard are untouched.
[CmdletBinding()]
param (
    [Parameter(Mandatory=$true)][string]$Executable,
    [string]$ResourcePath,
    [string]$ScratchRoot = [IO.Path]::GetTempPath(),
    [int]$TimeoutSeconds = 120
)

$ErrorActionPreference = 'Stop'
$Executable = (Get-Item -LiteralPath $Executable).FullName
if (-not $ResourcePath) { $ResourcePath = Split-Path (Split-Path $Executable) }
$ResourcePath = (Get-Item -LiteralPath $ResourcePath).FullName
$ScratchRoot = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($ScratchRoot)
$run = Join-Path $ScratchRoot ("winui-smoke-" + [guid]::NewGuid().ToString('N'))
$null = [IO.Directory]::CreateDirectory($run)
$profileDir = Join-Path $run 'profile'
$null = [IO.Directory]::CreateDirectory($profileDir)
Write-Output "WinUI smoke test files: $run"

if (-not ('TeXmacsWinUISmoke' -as [type])) {
Add-Type -ReferencedAssemblies System.Drawing -TypeDefinition @'
using System;
using System.Drawing;
using System.IO;
using System.Runtime.InteropServices;
using System.Text;

public static class TeXmacsWinUISmoke {
    // A poll can overlap TeXmacs opening the document for writing.
    public static string ReadDocument(string path) {
        using (var file = File.Open(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite | FileShare.Delete))
        using (var reader = new StreamReader(file))
            return reader.ReadToEnd();
    }
    delegate bool EnumProc(IntPtr hwnd, IntPtr param);
    [DllImport("user32")] static extern bool EnumWindows(EnumProc cb, IntPtr arg);
    [DllImport("user32")] static extern bool EnumChildWindows(IntPtr hwnd, EnumProc cb, IntPtr arg);
    [DllImport("user32")] static extern uint GetWindowThreadProcessId(IntPtr hwnd, out int processId);
    [DllImport("user32", CharSet=CharSet.Unicode)] static extern int GetClassName(IntPtr hwnd, StringBuilder text, int length);
    [DllImport("user32", CharSet=CharSet.Unicode)] static extern int GetWindowText(IntPtr hwnd, StringBuilder text, int length);
    [DllImport("user32")] static extern bool IsWindowVisible(IntPtr hwnd);
    [DllImport("user32")] static extern bool IsWindowEnabled(IntPtr hwnd);
    [DllImport("user32", SetLastError=true)] static extern bool PostMessageW(IntPtr hwnd, uint message, UIntPtr wp, IntPtr lp);
    [DllImport("user32", SetLastError=true)] static extern IntPtr SendMessageTimeoutW(
        IntPtr hwnd, uint message, UIntPtr wp, IntPtr lp, uint flags, uint timeout, out UIntPtr result);
    [DllImport("user32")] static extern bool SetWindowPos(IntPtr hwnd, IntPtr after, int x, int y, int w, int h, uint flags);
    [DllImport("user32")] static extern bool GetWindowRect(IntPtr hwnd, out Rect rect);
    [DllImport("user32")] static extern bool GetClientRect(IntPtr hwnd, out Rect rect);
    [DllImport("user32")] static extern bool PrintWindow(IntPtr hwnd, IntPtr dc, uint flags);
    [DllImport("user32")] static extern IntPtr SetThreadDpiAwarenessContext(IntPtr context);
    [DllImport("user32")] static extern uint GetDpiForWindow(IntPtr hwnd);
    [DllImport("user32")] static extern bool ClientToScreen(IntPtr hwnd, ref Point point);
    [DllImport("user32")] static extern bool ScreenToClient(IntPtr hwnd, ref Point point);
    [DllImport("user32")] static extern bool SetCursorPos(int x, int y);
    [DllImport("user32")] static extern bool GetPhysicalCursorPos(out Point point);
    [DllImport("user32")] static extern IntPtr WindowFromPhysicalPoint(Point point);
    [DllImport("user32")] static extern int GetSystemMetrics(int index);
    [DllImport("user32")] static extern IntPtr GetAncestor(IntPtr hwnd, uint flags);
    [DllImport("user32")] static extern IntPtr GetForegroundWindow();
    [DllImport("user32")] static extern bool GetGUIThreadInfo(uint thread, ref GuiThreadInfo info);
    [DllImport("user32", SetLastError=true)] static extern uint SendInput(uint count, Input[] inputs, int size);
    [StructLayout(LayoutKind.Sequential)] struct Mouse {
        public int dx, dy;
        public uint data, flags, time;
        public UIntPtr extra;
    }
    [StructLayout(LayoutKind.Sequential)] struct Keyboard {
        public ushort key, scan;
        public uint flags, time;
        public UIntPtr extra;
    }
    [StructLayout(LayoutKind.Explicit)] struct InputData {
        [FieldOffset(0)] public Mouse mouse;
        [FieldOffset(0)] public Keyboard keyboard;
    }
    [StructLayout(LayoutKind.Sequential)] struct Input { public uint type; public InputData data; }
    static Point initialPointer, lastPointer;
    static bool movedPointer;
    [StructLayout(LayoutKind.Sequential)] struct Rect { public int Left, Top, Right, Bottom; }
    [StructLayout(LayoutKind.Sequential)] struct GuiThreadInfo {
        public int size, flags;
        public IntPtr active, focus, capture, menu, move, caret;
        public Rect caretRect;
    }

    static string Describe(IntPtr h) {
        StringBuilder className = new StringBuilder(100);
        GetClassName(h, className, className.Capacity);
        return h.ToInt64().ToString("X") + "/" + className.ToString();
    }
    public static string DescribeFocus(IntPtr hwnd) {
        int pid;
        GuiThreadInfo info = new GuiThreadInfo();
        info.size = Marshal.SizeOf(info);
        GetGUIThreadInfo(GetWindowThreadProcessId(hwnd, out pid), ref info);
        return "doc=" + Describe(hwnd) + " foreground=" + Describe(GetForegroundWindow()) +
               " active=" + Describe(info.active) + " focus=" + Describe(info.focus) +
               " root=" + Describe(GetAncestor(info.focus, 2)) +
               " owner=" + Describe(GetAncestor(info.focus, 3));
    }
    public static bool EditorHasTextFocus(IntPtr hwnd) {
        int pid;
        uint thread = GetWindowThreadProcessId(hwnd, out pid);
        GuiThreadInfo info = new GuiThreadInfo();
        info.size = Marshal.SizeOf(info);
        if (!GetGUIThreadInfo(thread, ref info) || GetAncestor(info.focus, 2) != hwnd)
            return false;
        StringBuilder name = new StringBuilder(64);
        GetClassName(info.focus, name, name.Capacity);
        return name.ToString().Equals("Edit", StringComparison.OrdinalIgnoreCase);
    }
    public static int CaretScreenX(IntPtr hwnd) {
        int pid;
        uint thread = GetWindowThreadProcessId(hwnd, out pid);
        GuiThreadInfo info = new GuiThreadInfo();
        info.size = Marshal.SizeOf(info);
        Point caret = Point.Empty;
        if (!GetGUIThreadInfo(thread, ref info) || GetAncestor(info.focus, 2) != hwnd ||
            !ClientToScreen(info.focus, ref caret)) return Int32.MinValue;
        return caret.X;
    }

    public static int CanvasTop(IntPtr hwnd, int canvasHeight) {
        IntPtr previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Rect bounds;
            if (!GetClientRect(hwnd, out bounds)) throw new Exception("Cannot measure the editor");
            return (int)Math.Round(bounds.Bottom * 96.0 / GetDpiForWindow(hwnd)) - canvasHeight;
        } finally {
            if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous);
        }
    }

    public static double ClientYDip(IntPtr hwnd, double screenY) {
        IntPtr previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Point origin = Point.Empty;
            uint dpi = GetDpiForWindow(hwnd);
            if (dpi == 0 || !ClientToScreen(hwnd, ref origin)) throw new Exception("Cannot locate the editor client area");
            return (screenY - origin.Y) * 96.0 / dpi;
        } finally {
            if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous);
        }
    }

    // UIA gives text-only AppBarButtons a full-row rectangle. Read their
    // painted glyphs from the same client capture used by the smoke test.
    public static double LabelInkCenterDip(IntPtr hwnd, Bitmap capture, double x, double y, double w, double h) {
        IntPtr previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Point origin = Point.Empty;
            double scale = GetDpiForWindow(hwnd) / 96.0;
            if (scale <= 0 || !ClientToScreen(hwnd, ref origin)) throw new Exception("Cannot locate toolbar text");
            int inset = (int)Math.Ceiling(4 * scale);
            int left = (int)Math.Ceiling(x - origin.X) + inset, right = (int)Math.Floor(x + w - origin.X) - inset;
            int top = (int)Math.Ceiling(y - origin.Y) + inset, bottom = (int)Math.Floor(y + h - origin.Y) - inset;
            if (left < 0 || top < 0 || right > capture.Width || bottom > capture.Height || left >= right)
                return double.NaN;
            int first = bottom, last = -1;
            for (int row = top; row < bottom; row++) {
                Color background = capture.GetPixel(left, row);
                int ink = 0;
                for (int col = left + 1; col < right; col++) {
                    Color c = capture.GetPixel(col, row);
                    if (Math.Max(Math.Abs(c.R-background.R), Math.Max(Math.Abs(c.G-background.G),
                                Math.Abs(c.B-background.B))) >= 48 && ++ink >= 2) {
                        first = Math.Min(first, row); last = row; break;
                    }
                }
            }
            return last < 0 ? double.NaN : (first + last + 1) / (2 * scale);
        } finally {
            if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous);
        }
    }

    public static void CaptureClient(IntPtr hwnd, string path) {
        IntPtr previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Rect bounds;
            Point origin = Point.Empty;
            int foregroundPid, editorPid;
            GetWindowThreadProcessId(GetForegroundWindow(), out foregroundPid);
            GetWindowThreadProcessId(hwnd, out editorPid);
            if (foregroundPid != editorPid) throw new Exception("The test editor lost focus before capture");
            if (!GetClientRect(hwnd, out bounds) || !ClientToScreen(hwnd, ref origin))
                throw new Exception("Cannot capture the editor");
            using (Bitmap b = new Bitmap(bounds.Right, bounds.Bottom))
            using (Graphics g = Graphics.FromImage(b)) {
                g.CopyFromScreen(origin, Point.Empty, b.Size);
                b.Save(path, System.Drawing.Imaging.ImageFormat.Png);
            }
        } finally {
            if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous);
        }
    }

    public static IntPtr Window(int pid, string title) {
        IntPtr result = IntPtr.Zero;
        EnumWindows(delegate(IntPtr hwnd, IntPtr arg) {
            int owner;
            GetWindowThreadProcessId(hwnd, out owner);
            if (owner != pid || !IsWindowVisible(hwnd) || !IsWindowEnabled(hwnd)) return true;
            StringBuilder s = new StringBuilder(256);
            GetClassName(hwnd, s, s.Capacity);
            if (s.ToString() != "TeXmacsWinUI") return true;
            GetWindowText(hwnd, s, s.Capacity);
            if (s.ToString().IndexOf(title, StringComparison.OrdinalIgnoreCase) < 0) return true;
            result = hwnd;
            return false;
        }, IntPtr.Zero);
        return result;
    }

    public static bool HasIsland(IntPtr parent) {
        bool found = false;
        EnumChildWindows(parent, delegate(IntPtr hwnd, IntPtr arg) {
            if (IsWindowVisible(hwnd)) found = true;
            return !found;
        }, IntPtr.Zero);
        return found;
    }

    // Decode a complete published PNG. An empty/unpainted client area fails
    // even if the application already has a window handle and a title.
    public static Size FrameSize(string path) {
        try {
            byte[] bytes = File.ReadAllBytes(path);
            // WIC may still be writing IDAT. Wait for the final IEND chunk.
            if (bytes.Length < 32 || Encoding.ASCII.GetString(bytes, bytes.Length-8, 4) != "IEND")
                return Size.Empty;
            using (MemoryStream stream = new MemoryStream(bytes))
            using (Bitmap bitmap = new Bitmap(stream)) {
                bool light = false, ink = false;
                for (int y = 4; y < bitmap.Height; y += 4)
                    for (int x = 4; x < bitmap.Width; x += 4) {
                        Color c = bitmap.GetPixel(x, y);
                        if (c.A > 127 && c.GetBrightness() > .85) light = true;
                        if (c.A > 127 && c.GetBrightness() < .40) ink = true;
                        if (ink && light) return bitmap.Size;
                    }
            }
        } catch (IOException) {} catch (ArgumentException) {} catch (ExternalException) {}
        return Size.Empty;
    }

    public static void Post(IntPtr hwnd, uint message, uint value) {
        if (!PostMessageW(hwnd, message, (UIntPtr)value, (IntPtr)1))
            throw new System.ComponentModel.Win32Exception(Marshal.GetLastWin32Error());
    }
    public static void Key(IntPtr hwnd, uint key) {
        Post(hwnd, 0x0100, key); // WM_KEYDOWN
        Post(hwnd, 0x0101, key); // WM_KEYUP
    }
    public static void PressKey(IntPtr hwnd, ushort key) {
        PressKey(hwnd, key, false);
    }
    public static bool TryPressKeyWithTextFocus(IntPtr hwnd, ushort key) {
        if (GetForegroundWindow() != hwnd || !EditorHasTextFocus(hwnd)) return false;
        PressKey(hwnd, key);
        return true;
    }
    public static void PressKey(IntPtr hwnd, ushort key, bool shift) {
        IntPtr foreground = GetForegroundWindow();
        int editorPid, foregroundPid, focusPid;
        GetWindowThreadProcessId(hwnd, out editorPid);
        uint thread = GetWindowThreadProcessId(foreground, out foregroundPid);
        GuiThreadInfo info = new GuiThreadInfo();
        info.size = Marshal.SizeOf(info);
        if (editorPid == 0 || foregroundPid != editorPid ||
            (foreground != hwnd && GetAncestor(foreground, 3) != hwnd) ||
            !GetGUIThreadInfo(thread, ref info) || info.focus == IntPtr.Zero)
            throw new Exception("The test document does not own the keyboard");
        GetWindowThreadProcessId(info.focus, out focusPid);
        if (focusPid != editorPid || GetForegroundWindow() != foreground)
            throw new Exception("Keyboard focus left the test editor");
        ushort[] codes = shift ? new ushort[]{0x10, key, key, 0x10} : new ushort[]{key, key};
        Input[] keys = new Input[codes.Length];
        for (int i = 0; i < keys.Length; ++i) {
            keys[i].type = 1; // INPUT_KEYBOARD
            keys[i].data.keyboard.key = codes[i];
            if (i >= keys.Length / 2) keys[i].data.keyboard.flags = 2; // KEYEVENTF_KEYUP
        }
        if (SendInput((uint)keys.Length, keys, Marshal.SizeOf(typeof(Input))) != keys.Length)
            throw new System.ComponentModel.Win32Exception(Marshal.GetLastWin32Error());
    }
    public static void CommitImeChar(IntPtr hwnd, uint code) {
        // Exercise native IME start, result delivery and end on the test HWND,
        // without changing the desktop keyboard layout or an IME's settings.
        UIntPtr ignored;
        foreach (uint msg in new uint[] {0x010D, 0x0286, 0x010E}) {
            UIntPtr w = msg == 0x0286 ? (UIntPtr)code : UIntPtr.Zero;
            if (SendMessageTimeoutW(hwnd, msg, w, IntPtr.Zero, 2, 5000, out ignored) == IntPtr.Zero)
                throw new Exception("The editor did not process the IME message");
        }
    }
    public static void Click(IntPtr hwnd, int dipX, int dipY) {
        ClickButton(hwnd, dipX, dipY, false);
    }
    public static void ClickButton(IntPtr hwnd, int dipX, int dipY, bool right) {
        PointerGesture(hwnd, dipX, dipY, right, 0);
    }
    public static void DragText(IntPtr hwnd, int dipX, int dipY, int distance) {
        PointerGesture(hwnd, dipX, dipY, false, distance);
    }
    public static void UnpairedCanvasRelease(IntPtr hwnd, int dipX, int dipY) {
        int dpi = (int)GetDpiForWindow(hwnd);
        IntPtr point = (IntPtr)(((dipY*dpi/96) << 16) | ((dipX*dpi/96) & 0xffff));
        UIntPtr ignored;
        foreach (uint message in new uint[] { 0x0200, 0x0202 }) { // move, left up
            if (SendMessageTimeoutW(hwnd, message, UIntPtr.Zero, point, 2, 5000, out ignored) == IntPtr.Zero)
                throw new Exception("The editor did not process the canvas pointer message");
        }
    }
    static void PointerGesture(IntPtr hwnd, int dipX, int dipY, bool right, int dragDip) {
        IntPtr previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            uint dpi = GetDpiForWindow(hwnd);
            Point point = new Point((int)(dipX * dpi / 96), (int)(dipY * dpi / 96));
            if (!ClientToScreen(hwnd, ref point))
                throw new Exception("Cannot resolve editor client position");
            if (GetAncestor(WindowFromPhysicalPoint(point), 2) != hwnd)
                throw new Exception("Another window covers the editor click location");
            if (!movedPointer && !GetPhysicalCursorPos(out initialPointer)) throw new Exception("Cannot read pointer position");
            Input[] move = new Input[1];
            move[0].data.mouse.flags = 0xC001; // MOVE | ABSOLUTE | VIRTUALDESK
            move[0].data.mouse.dx = (int)(((long)(point.X - GetSystemMetrics(76)) * 65536 + 32768) / GetSystemMetrics(78));
            move[0].data.mouse.dy = (int)(((long)(point.Y - GetSystemMetrics(77)) * 65536 + 32768) / GetSystemMetrics(79));
            if (SendInput(1, move, Marshal.SizeOf(typeof(Input))) != 1)
                throw new Exception("Cannot move the desktop pointer");
            System.Threading.Thread.Sleep(100);
            movedPointer = true;
            lastPointer = point;
            Point current;
            if (!GetPhysicalCursorPos(out current) || current != point)
                throw new Exception("The desktop pointer did not reach the editor");
            IntPtr hit = WindowFromPhysicalPoint(current);
            if (GetAncestor(hit, 2) != hwnd) throw new Exception("Pointer has left the test editor");
            Input[] click = new Input[2];
            click[0].data.mouse.flags = right ? 8u : 2u;
            click[1].data.mouse.flags = right ? 16u : 4u;
            if (dragDip != 0) {
                Point end = new Point(point.X + (int)Math.Round(dragDip*dpi/96.0), point.Y);
                if (GetAncestor(WindowFromPhysicalPoint(end), 2) != hwnd)
                    throw new Exception("The test window does not own the drag destination");
                if (SendInput(1, new Input[]{click[0]}, Marshal.SizeOf(typeof(Input))) != 1)
                    throw new Exception("Cannot begin the test drag");
                try {
                    System.Threading.Thread.Sleep(100);
                    // The editor distinguishes the start of a drag from subsequent motion.
                    for (int i = 1; i <= 3; ++i) {
                        int x = point.X + (end.X - point.X) * i / 3;
                        move[0].data.mouse.dx = (int)(((long)(x - GetSystemMetrics(76)) * 65536 + 32768) / GetSystemMetrics(78));
                        if (SendInput(1, move, Marshal.SizeOf(typeof(Input))) != 1)
                            throw new Exception("Cannot move the pointer during the drag");
                        lastPointer = new Point(x, point.Y);
                        System.Threading.Thread.Sleep(50);
                    }
                } finally { SendInput(1, new Input[]{click[1]}, Marshal.SizeOf(typeof(Input))); }
                return;
            }
            if (SendInput(2, click, Marshal.SizeOf(typeof(Input))) != 2)
                throw new System.ComponentModel.Win32Exception(Marshal.GetLastWin32Error());
        } finally {
            if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous);
        }
    }
    public static void RestorePointer() {
        IntPtr previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Point current;
            if (movedPointer && GetPhysicalCursorPos(out current) && current == lastPointer)
                SetCursorPos(initialPointer.X, initialPointer.Y);
        } finally {
            if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous);
        }
    }
    public static void ClickElement(IntPtr hwnd, double x, double y) {
        DragElement(hwnd, x, y, 0);
    }
    public static void DragElement(IntPtr hwnd, double x, double y, int dragDip) {
        IntPtr previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Point p = new Point((int)x, (int)y);
            if (!ScreenToClient(hwnd, ref p)) throw new Exception("Cannot locate native command");
            double scale = GetDpiForWindow(hwnd) / 96.0;
            PointerGesture(hwnd, (int)Math.Round(p.X / scale), (int)Math.Round(p.Y / scale), false, dragDip);
        } finally { if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous); }
    }
    public static int ResizeWidth(IntPtr hwnd, int widthDip) {
        IntPtr previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            Rect r;
            if (!GetWindowRect(hwnd, out r)) throw new Exception("Cannot measure the editor");
            double scale = GetDpiForWindow(hwnd) / 96.0;
            if (!SetWindowPos(hwnd, IntPtr.Zero, 0, 0, (int)Math.Round(widthDip * scale), r.Bottom-r.Top, 0x16))
                throw new Exception("Cannot resize the test window");
            return (int)Math.Round((r.Right-r.Left) / scale);
        } finally { if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous); }
    }
    public static Point TextCenter(string path) {
        using (Bitmap image = new Bitmap(path)) {
            int left = image.Width, right = -1, top = 0, ink = 0, best = 0;
            Point text = Point.Empty;
            // Find the single printed word within the canvas-only image.
            for (int y = 2; y < image.Height - 26; ++y) {
                int rowLeft = image.Width, rowRight = -1, count = 0;
                for (int x = image.Width / 20; x < 19 * image.Width / 20; ++x) {
                    Color p = image.GetPixel(x, y);
                    if (p.R > 80 || p.G > 80 || p.B > 80) continue;
                    rowLeft = Math.Min(rowLeft,x); rowRight = x; ++count;
                }
                if (count > 0 && rowRight-rowLeft < 180) {
                    if (ink == 0) top = y;
                    left = Math.Min(left,rowLeft); right = Math.Max(right,rowRight);
                    ink += count;
                } else {
                    if (ink > best && right-left >= 12 && y-top >= 5 && y-top < 40) {
                        best = ink; text = new Point((left+right)/2, (top+y-1)/2);
                    }
                    left = image.Width; right = -1; ink = 0;
                }
            }
            if (best == 0) throw new Exception("Cannot find the test document's text");
            return text;
        }
    }
    public static void Resize(IntPtr hwnd) {
        Rect r;
        if (!GetWindowRect(hwnd, out r)) throw new Exception("GetWindowRect failed");
        int width = r.Right - r.Left;
        int target = width > 850 ? width - 140 : width + 140;
        if (!SetWindowPos(hwnd, IntPtr.Zero, 0, 0, target, r.Bottom-r.Top, 0x16))
            throw new Exception("SetWindowPos failed"); // NOMOVE/NOZORDER/NOACTIVATE
    }

    public static int CaptureInk(IntPtr hwnd, string path) {
        // PrintWindow draws in physical pixels. An unaware test process
        // would only capture the upper-left quarter at 200% scaling.
        IntPtr previous = SetThreadDpiAwarenessContext(new IntPtr(-4));
        try {
            Rect r;
            if (!GetClientRect(hwnd, out r) || r.Right <= 0 || r.Bottom <= 0) return -1;
            using (Bitmap b = new Bitmap(r.Right, r.Bottom))
            using (Graphics g = Graphics.FromImage(b)) {
                IntPtr dc = g.GetHdc();
                bool ok;
                try { ok = PrintWindow(hwnd, dc, 3); } // CLIENTONLY | RENDERFULLCONTENT
                finally { g.ReleaseHdc(dc); }
                if (!ok) return -1;
                if (path != null) b.Save(path, System.Drawing.Imaging.ImageFormat.Png);
                // Count ink in the body; omit toolbars, footer, left edge
                // and scrollbar. Some compositors return a blank bitmap.
                int dark = 0, paper = 0;
                for (int y = r.Bottom / 4; y < 7 * r.Bottom / 8; y += 2)
                    for (int x = r.Right / 32; x < 15 * r.Right / 16; x += 2) {
                        Color c = b.GetPixel(x, y);
                        if (c.R < 110 && c.G < 110 && c.B < 110) ++dark;
                        else if (c.R > 250 && c.G > 250 && c.B > 250) ++paper;
                    }
                return dark > 0 && paper > 200 ? dark : -1;
            }
        } finally {
            if (previous != IntPtr.Zero) SetThreadDpiAwarenessContext(previous);
        }
    }
}
'@
}

function Wait-For([string]$description, [scriptblock]$condition, [int]$pollMilliseconds=150) {
    $timer = [Diagnostics.Stopwatch]::StartNew()
    do {
        $result = & $condition
        if ($result) { return $result }
        if ($process.HasExited) {
            throw "Editor exited with $($process.ExitCode) while waiting for $description"
        }
        Start-Sleep -Milliseconds $pollMilliseconds
    } while ($timer.Elapsed.TotalSeconds -lt $TimeoutSeconds)
    # Capture focus before querying the full tree or painting diagnostic images.
    if ($hwnd -and $hwnd -ne [IntPtr]::Zero) {
        $focus = [TeXmacsWinUISmoke]::DescribeFocus($hwnd)
        try {
            $element = [Windows.Automation.AutomationElement]::FocusedElement.Current
            $focus += " | UIA pid=$($element.ProcessId) class=$($element.ClassName) id=$($element.AutomationId) name=$($element.Name)"
        } catch {}
        [IO.File]::WriteAllText((Join-Path $run 'timeout-focus.txt'), "$description | $focus")
    }
    try {
        if ($hwnd -and $hwnd -ne [IntPtr]::Zero) {
            [TeXmacsWinUISmoke]::CaptureClient($hwnd, (Join-Path $run 'timeout.png'))
        }
    } catch {}
    try {
        $ae = [Windows.Automation.AutomationElement]
        $owned = [Windows.Automation.PropertyCondition]::new($ae::ProcessIdProperty, $process.Id)
        $roots = $ae::RootElement.FindAll([Windows.Automation.TreeScope]::Children, $owned)
        $report = foreach ($root in $roots) {
            foreach ($element in $root.FindAll([Windows.Automation.TreeScope]::Subtree, [Windows.Automation.Condition]::TrueCondition)) {
                $item = $element.Current
                "$($item.ClassName) | $($item.AutomationId) | $($item.Name) | $($item.IsOffscreen) | $($item.BoundingRectangle)"
            }
        }
        [IO.File]::WriteAllLines((Join-Path $run 'timeout-uia.txt'),[string[]]$report)
    } catch {}
    throw "Timed out waiting for $description; see $run"
}

Add-Type -AssemblyName UIAutomationTypes, UIAutomationClient
function Get-DocumentUiRoots {
    # XAML flyouts can have their own root. A first-run Welcome window may
    # also be visible in this process and has a different set of toolbars.
    $owned = [Windows.Automation.PropertyCondition]::new([Windows.Automation.AutomationElement]::ProcessIdProperty, $process.Id)
    foreach ($root in [Windows.Automation.AutomationElement]::RootElement.FindAll([Windows.Automation.TreeScope]::Children, $owned)) {
        if ($root.Current.ClassName -eq 'TeXmacsWinUI' -and
            $root.Current.NativeWindowHandle -ne $hwnd.ToInt64()) { continue }
        $root
    }
}

function Find-MenuControl([Windows.Automation.ControlType]$type, [string]$name) {
    $property = [Windows.Automation.AutomationElement]::ControlTypeProperty
    $filter = [Windows.Automation.PropertyCondition]::new($property, $type)
    if ($name) {
        $named = [Windows.Automation.PropertyCondition]::new([Windows.Automation.AutomationElement]::NameProperty, $name)
        $filter = [Windows.Automation.AndCondition]::new($filter, $named)
    }
    foreach ($root in Get-DocumentUiRoots) {
        foreach ($control in $root.FindAll([Windows.Automation.TreeScope]::Descendants, $filter)) {
            if (!$control.Current.IsOffscreen) { return $control }
        }
    }
}

function Test-MenuBarFocus {
    $element = [Windows.Automation.AutomationElement]::FocusedElement
    $walker = [Windows.Automation.TreeWalker]::RawViewWalker
    while ($element -and $element.Current.ProcessId -eq $process.Id) {
        if ($element.Current.ClassName -in 'Microsoft.UI.Xaml.Controls.MenuBarItem', 'Microsoft.UI.Xaml.Controls.MenuBar', 'MenuBarItem', 'MenuBar') {
            return $true
        }
        $element = $walker.GetParent($element)
    }
    return $false
}

function Get-MenuHeadings {
    $bar = $editor.FindFirst([Windows.Automation.TreeScope]::Descendants, $menus)
    if ($bar) {
        foreach ($item in $bar.FindAll([Windows.Automation.TreeScope]::Descendants, $headings)) {
            if ($item.Current.ClassName -in 'MenuBarItem','Microsoft.UI.Xaml.Controls.MenuBarItem' -and
                !$item.Current.IsOffscreen -and !$item.Current.BoundingRectangle.IsEmpty) { $item }
        }
    }
}

function Test-NarrowMenu([string[]]$wide) {
    $more = Wait-For 'the narrow menu overflow heading' { Find-VisibleId 'TeXmacsMenuOverflow' }
    $primary = @(Get-MenuHeadings | Where-Object { $_.Current.AutomationId -ne 'TeXmacsMenuOverflow' })
    if ($primary.Count -ge $wide.Count) { throw 'Expected narrow window to move headings into the menu overflow' }
    for ($i = 0; $i -lt $primary.Count; $i++) {
        if ($primary[$i].Current.Name -ne $wide[$i]) { throw "Incorrect primary menu order at $i" }
    }
    [TeXmacsWinUISmoke]::PressKey($hwnd, 0x79) # F10
    $null = Wait-For 'F10 focusing the narrow menu' { Test-MenuBarFocus }
    $more.SetFocus()
    [TeXmacsWinUISmoke]::PressKey($hwnd, 0x28) # Down opens a focused MenuBarItem.
    for ($i = $primary.Count; $i -lt $wide.Count; $i++) {
        $heading = Wait-For "overflow heading $($wide[$i])" { Find-MenuControl $menuItemType $wide[$i] }
    }
    $heading.GetCurrentPattern([Windows.Automation.ExpandCollapsePattern]::Pattern).Expand()
    $action = Wait-For 'original Scheme action in the last overflow submenu' {
        Find-MenuControl $menuItemType 'WinUI overflow action'
    }
    $action.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke()
    $null = Wait-For 'overflow callback and restored document keyboard focus' {
        (Test-Path (Join-Path $run 'menu-invoked')) -and [TeXmacsWinUISmoke]::EditorHasTextFocus($hwnd)
    }
}

function Find-Toolbar([string]$slot) {
    $documentRoot = [Windows.Automation.AutomationElement]::FromHandle($hwnd)
    $id = [Windows.Automation.PropertyCondition]::new([Windows.Automation.AutomationElement]::AutomationIdProperty, "TeXmacsToolbar$slot")
    $bar = $documentRoot.FindFirst([Windows.Automation.TreeScope]::Descendants, $id)
    if ($bar -and !$bar.Current.IsOffscreen) { return $bar }
}

function Test-FocusToolbarAlignment([string]$capturePath) {
    $bar = Find-Toolbar 'Focus'
    $ae = [Windows.Automation.AutomationElement]
    $scope = [Windows.Automation.TreeScope]::Descendants
    $buttons = [Windows.Automation.PropertyCondition]::new($ae::ClassNameProperty, 'AppBarButton')
    $images = [Windows.Automation.PropertyCondition]::new($ae::ControlTypeProperty, [Windows.Automation.ControlType]::Image)
    $iconCenter = $null
    $capture = [Drawing.Bitmap]::new($capturePath)
    try {
        $labels = @(foreach ($button in $bar.FindAll($scope, $buttons)) {
            $state = $button.Current
            $bounds = $state.BoundingRectangle
            if ($state.IsOffscreen -or !$state.IsEnabled -or $bounds.IsEmpty) { continue }
            $image = $button.FindFirst($scope, $images)
            if ($image) {
                $rect = $image.Current.BoundingRectangle
                if ($null -eq $iconCenter -and !$rect.IsEmpty -and !$image.Current.IsOffscreen) {
                    $iconCenter = [TeXmacsWinUISmoke]::ClientYDip($hwnd, ($rect.Top + $rect.Height / 2))
                }
            } elseif (!$state.AutomationId -and $state.Name) {
                $ink = [TeXmacsWinUISmoke]::LabelInkCenterDip($hwnd, $capture, $bounds.X, $bounds.Y, $bounds.Width, $bounds.Height)
                if (![double]::IsNaN($ink)) { $ink }
            }
        })
    } finally { $capture.Dispose() }
    if (!$labels.Count -or $null -eq $iconCenter) { throw 'Expected visible text and icons in the document Focus toolbar' }
    # Use the median so an accent or descender in a translated label does
    # not decide the result. All positions and the tolerance are in DIPs.
    $labels = @($labels | Sort-Object)
    $center = ($labels[[int][Math]::Floor(($labels.Count - 1) / 2)] + $labels[[int][Math]::Floor($labels.Count / 2)]) / 2
    $row = $bar.Current.BoundingRectangle
    $rowCenter = [TeXmacsWinUISmoke]::ClientYDip($hwnd, ($row.Top + $row.Height / 2))
    if ([Math]::Abs($iconCenter - $rowCenter) -gt 1 -or [Math]::Abs($center - $rowCenter) -gt 3) {
        throw "Focus toolbar is vertically misaligned (text $center, icons $iconCenter, row $rowCenter DIPs); see $capturePath"
    }
    Write-Output "Focus toolbar centers in DIPs: text $center, icons $iconCenter, row $rowCenter"
}

function Find-Tool([string]$slot, [string]$label) {
    $bar = Find-Toolbar $slot
    if (!$bar) { return }
    $controls = $bar.FindAll([Windows.Automation.TreeScope]::Descendants, [Windows.Automation.Condition]::TrueCondition)
    foreach ($control in $controls) {
        if (!$control.Current.IsOffscreen -and ($control.Current.Name -eq $label -or
            $control.Current.Name.StartsWith($label + ' ('))) { return $control }
    }
}

function Find-VisibleId([string]$id) {
    $idFilter = [Windows.Automation.PropertyCondition]::new([Windows.Automation.AutomationElement]::AutomationIdProperty, $id)
    foreach ($root in Get-DocumentUiRoots) {
        foreach ($element in $root.FindAll([Windows.Automation.TreeScope]::Descendants, $idFilter)) {
            if (!$element.Current.IsOffscreen -and !$element.Current.BoundingRectangle.IsEmpty) { return $element }
        }
    }
}

function Click-Tool($element) {
    $bounds = $element.Current.BoundingRectangle
    if ($bounds.IsEmpty) { throw "Native toolbar item has no screen bounds" }
    [TeXmacsWinUISmoke]::ClickElement($hwnd, $bounds.X + $bounds.Width/2, $bounds.Y + $bounds.Height/2)
}

function Get-IconNames($root, $seen) {
    $cache = [Windows.Automation.CacheRequest]::new()
    $cache.Add([Windows.Automation.AutomationElement]::AutomationIdProperty)
    $cache.Add([Windows.Automation.AutomationElement]::IsOffscreenProperty)
    $cache.Add([Windows.Automation.AutomationElement]::BoundingRectangleProperty)
    $scope = $cache.Activate()
    try {
        $nodes = $root.FindAll([Windows.Automation.TreeScope]::Descendants, [Windows.Automation.Condition]::TrueCondition)
        foreach ($node in $nodes) {
            $state = $node.Cached
            if ($state.AutomationId.StartsWith('TeXmacsTool_') -and !$state.IsOffscreen -and
                $state.BoundingRectangle.Width -gt 0 -and $state.BoundingRectangle.Height -gt 0) {
                # WinUI can expose one popup under both the owning CommandBar
                # and a desktop fragment. Two real commands occupy different
                # screen rectangles even when their original icon is the same.
                $key = "$($state.AutomationId)|$($state.BoundingRectangle)"
                if ($null -eq $seen -or $seen.Add($key)) { $state.AutomationId.Substring(12) }
            }
        }
    } finally { $scope.Dispose() }
}

function Get-ProcessIconNames {
    $seen = [Collections.Generic.HashSet[string]]::new()
    foreach ($root in Get-DocumentUiRoots) { Get-IconNames $root $seen }
}

function Open-ToolbarOverflow($bar, [string]$diagnostic) {
    $controls = $bar.FindAll([Windows.Automation.TreeScope]::Descendants, [Windows.Automation.Condition]::TrueCondition)
    if ($diagnostic) {
        $rows = foreach ($control in $controls) {
            if (!$control.Current.IsOffscreen) {
                "$($control.Current.ControlType.ProgrammaticName) | $($control.Current.ClassName) | $($control.Current.AutomationId) | $($control.Current.Name) | $($control.Current.BoundingRectangle)"
            }
        }
        [IO.File]::WriteAllLines("$diagnostic.before", [string[]]$rows)
    }
    foreach ($control in $controls) {
        if ($control.Current.AutomationId -in @('MoreButton', ($bar.Current.AutomationId + 'More')) -and !$control.Current.IsOffscreen -and
            $control.Current.BoundingRectangle.Width -gt 0) {
            $pattern = $null
            if ($control.TryGetCurrentPattern([Windows.Automation.InvokePattern]::Pattern, [ref]$pattern)) {
                $pattern.Invoke()
            } elseif ($control.TryGetCurrentPattern([Windows.Automation.TogglePattern]::Pattern, [ref]$pattern)) {
                $pattern.Toggle()
            } else { Click-Tool $control }
            return
        }
    }
    if ($diagnostic) { [TeXmacsWinUISmoke]::CaptureClient($hwnd, "$diagnostic.clipped.png") }
    throw "The $($bar.Current.Name) has clipped commands and no visible overflow button."
}

function Test-ToolbarInventory([string]$mode, [string]$slot) {
    $inventory = Join-Path $run "inventory.$mode.$slot"
    $expected = @([IO.File]::ReadAllLines($inventory) | Where-Object { $_ })
    if (!$expected.Count) { throw "No source icons in $inventory" }
    $bar = Find-Toolbar $slot
    $actual = @(Get-IconNames $bar)
    [IO.File]::WriteAllLines("$inventory.primary", [string[]]$actual)
    $opened = $false
    if ($actual.Count -lt $expected.Count) {
        # A popup may become a separate UIA root. Subtract the baseline
        # contributions of other rows/windows; repeated icon names count.
        $others = [Collections.Generic.List[string]]::new()
        foreach ($name in @(Get-ProcessIconNames)) { $others.Add($name) }
        foreach ($name in $actual) { $null = $others.Remove($name) }
        [IO.File]::WriteAllLines("$inventory.others", $others.ToArray())
        Open-ToolbarOverflow $bar $inventory
        $opened = $true
        Start-Sleep -Milliseconds 450
        [TeXmacsWinUISmoke]::CaptureClient($hwnd, "$inventory.open.png")
        $rows = foreach ($root in Get-DocumentUiRoots) {
            foreach ($control in $root.FindAll([Windows.Automation.TreeScope]::Descendants, [Windows.Automation.Condition]::TrueCondition)) {
                if (!$control.Current.IsOffscreen -and $control.Current.Name) {
                    "$($control.Current.ControlType.ProgrammaticName) | $($control.Current.ClassName) | $($control.Current.AutomationId) | $($control.Current.Name) | $($control.Current.BoundingRectangle)"
                }
            }
        }
        [IO.File]::WriteAllLines("$inventory.after", [string[]]$rows)
        $actual = @(Wait-For "$mode $slot toolbar primary and overflow items" {
            $visible = [Collections.Generic.List[string]]::new()
            foreach ($name in @(Get-ProcessIconNames)) { $visible.Add($name) }
            [IO.File]::WriteAllLines("$inventory.open", $visible.ToArray())
            foreach ($name in $others) { $null = $visible.Remove($name) }
            [IO.File]::WriteAllLines("$inventory.uia", $visible.ToArray())
            if ($visible.Count -ge $expected.Count) { $visible.ToArray() }
        })
    }
    [IO.File]::WriteAllLines("$inventory.uia", [string[]]$actual)
    $difference = @(Compare-Object @($expected | Sort-Object) @($actual | Sort-Object))
    if ($difference.Count) { throw "$mode $slot toolbar differs from its Scheme source: $($difference | Out-String)" }
    Write-Output "$mode $slot toolbar verified $($actual.Count) original icon entries"
    if ($opened) {
        [TeXmacsWinUISmoke]::PressKey($hwnd, 0x1B)
        $null = Wait-For 'command bar overflow dismissed and text input focused' {
            [TeXmacsWinUISmoke]::EditorHasTextFocus($hwnd)
        }
    }
}

$document = Join-Path $run 'winui-check.tm'
$init = Join-Path $run 'winui-check.scm'
$ready = Join-Path $run 'ready'
$focusRequest = Join-Path $run 'focus-request'
$image = Join-Path $run 'frame.png'
[IO.File]::WriteAllText($document, @'
<TeXmacs|2.1.5>

<style|generic>

<\body>
  Baseline
</body>
'@)
# A test-local unmodified shortcut reaches the real Save command without
# synthesizing machine-wide Ctrl state. Scheme also confirms buffer startup.
[IO.File]::WriteAllText($init, @'
(define (winui-test-save) (save-buffer))
(define (winui-test-icons x)
  ;; The unopened submenu body and a button's Scheme callback are not
  ;; controls in this toolbar. Keep all shown occurrences, including repeats.
  (cond ((not (pair? x)) '())
        ((eq? (car x) 'icon) (if (string? (cadr x)) (list (cadr x)) '()))
        ((memq (car x) '(=> -> balloon check shortcut extend))
         (winui-test-icons (cadr x)))
        ((memq (car x) '(lambda quote)) '())
        (else (apply append (map winui-test-icons x)))))
(define (winui-test-inventory mode)
  (for-each
    (lambda (slot menu)
      (let* ((source (menu-expand (list 'horizontal (list 'link menu))))
             (names (winui-test-icons source))
             (base (getenv "TEXMACS_WINUI_TEST_INVENTORY")))
        (string-save (string-append (string-join names "\n") "\n")
          (system->url (string-append base "." mode "." slot)))))
    '("Main" "Mode" "Focus") '(texmacs-main-icons texmacs-mode-icons texmacs-focus-icons)))
(kbd-map ("F24" (winui-test-save)))
(define winui-test-math-position #f)
(define (winui-test-result suffix passed?)
  (string-save (if passed? "pass" "fail")
    (system->url (string-append (getenv "TEXMACS_WINUI_TEST_INVENTORY") suffix))))
(kbd-map ("F22" (begin (make 'math) (set! winui-test-math-position (cursor-path))
                       (winui-test-inventory "math"))) ("F21" (undo 0))
         ("F18" (winui-test-result ".math-caret"
                  (and (== (cursor-path) winui-test-math-position) (in-math?))))
         ("F17" (winui-test-result ".drag-selection" (selection-active-any?)))
         ("F20" (show-icon-bar 3 #t)) ("F19" (show-icon-bar 3 #f)))
(menu-bind texmacs-extra-icons
  ("WinUI user action"
   (string-save "invoked" (system->url (getenv "TEXMACS_WINUI_TEST_TOOL_ACTION")))))
(define winui-context-count 0)
(tm-menu (texmacs-popup-menu)
  (former)
  ---
  ((eval (string-append "WinUI context action " (number->string winui-context-count)))
   (set! winui-context-count (+ winui-context-count 1))
   (string-save "context" (system->url (string-append (getenv "TEXMACS_WINUI_TEST_CONTEXT")
                                       (number->string winui-context-count))))))
(tm-menu (texmacs-menu)
  (former)
  (=> "WinUI tail"
      ("WinUI overflow action"
       (string-save "invoked" (system->url (getenv "TEXMACS_WINUI_TEST_MENU_ACTION"))))))
(let ((request (getenv "TEXMACS_WINUI_TEST_FOCUS_REQUEST")))
  (let poll ()
    (delayed (:pause 100)
      (if (url-exists? (system->url request))
          (begin
            (keyboard-focus-on "canvas")
            (string-save "done" (system->url (string-append request ".done"))))
          (poll)))))
(delayed (:idle 500)
  ;; First-run initialization can show the welcome buffer after -x.
  (let ((doc (system->url (getenv "TEXMACS_WINUI_TEST_DOCUMENT"))))
    (load-buffer doc)
    (switch-to-buffer* doc))
  (keyboard-focus-on "canvas")
  (winui-test-inventory "text")
  (string-save (string-append (cork->utf8 (translate "Save")) "\n"
                              (cork->utf8 (translate "Export")) "\n"
                              (cork->utf8 (translate "Postscript")) "\n"
                              (cork->utf8 (translate "Save this buffer")) "\n"
                              (cork->utf8 (translate "Insert a fraction")) "\n"
                              (cork->utf8 (translate "Save as")))
               (system->url (getenv "TEXMACS_WINUI_TEST_MENU_LABELS")))
  (string-save (url->string (url-tail (current-buffer)))
               (system->url (getenv "TEXMACS_WINUI_TEST_READY"))))
'@)

. "$PSScriptRoot\winui-controls.ps1"
Initialize-WinUIControls $document $init

$childEnv = @{
    TEXMACS_PATH = $ResourcePath
    TEXMACS_HOME_PATH = $profileDir
    TEXMACS_WINUI_SHOW = '1'
    TEXMACS_WINUI_PNG = $image
    TEXMACS_WINUI_TEST_INIT = $init.Replace('\','/')
    TEXMACS_WINUI_TEST_DOCUMENT = $document
    TEXMACS_WINUI_TEST_READY = $ready
    TEXMACS_WINUI_TEST_FOCUS_REQUEST = $focusRequest
    TEXMACS_WINUI_TEST_MENU_LABELS = Join-Path $run 'menu-labels'
    TEXMACS_WINUI_TEST_TOOL_ACTION = Join-Path $run 'tool-invoked'
    TEXMACS_WINUI_TEST_CONTEXT = Join-Path $run 'context-invoked'
    TEXMACS_WINUI_TEST_MENU_ACTION = Join-Path $run 'menu-invoked'
    TEXMACS_WINUI_TEST_INVENTORY = Join-Path $run 'inventory'
}
$previous = @{}
try {
    foreach ($k in $childEnv.Keys) {
        $previous[$k] = [Environment]::GetEnvironmentVariable($k, 'Process')
        [Environment]::SetEnvironmentVariable($k, $childEnv[$k], 'Process')
    }
    $arguments = '-X -x "(load (getenv (symbol->string ''TEXMACS_WINUI_TEST_INIT)))"'
    $process = Start-Process -FilePath $Executable -ArgumentList $arguments -WorkingDirectory $run `
        -RedirectStandardOutput (Join-Path $run 'stdout.log') `
        -RedirectStandardError (Join-Path $run 'stderr.log') -PassThru
    # Keep the kernel process handle open until ExitCode is read. Windows
    # PowerShell otherwise reacquires the process by PID after it has exited.
    $null = $process.Handle
} finally {
    foreach ($k in $previous.Keys) {
        [Environment]::SetEnvironmentVariable($k, $previous[$k], 'Process')
    }
}

try {
    $null = Wait-For 'document startup' {
        (Test-Path $ready) -and ([IO.File]::ReadAllText($ready).Trim() -eq 'winui-check.tm')
    }
    $hwnd = Wait-For 'visible document window with an attached XAML island' {
        $win = [TeXmacsWinUISmoke]::Window($process.Id, 'winui-check')
        if ($win -ne [IntPtr]::Zero -and [TeXmacsWinUISmoke]::HasIsland($win)) { $win }
    }
    $first = Wait-For 'painted editor frame' {
        $frame = [TeXmacsWinUISmoke]::FrameSize($image)
        if ($frame.Width -gt 0) { $frame }
    }
    [TeXmacsWinUISmoke]::Resize($hwnd)
    $resized = Wait-For 'frame matching the resized window' {
        $frame = [TeXmacsWinUISmoke]::FrameSize($image)
        if ($frame.Width -gt 0 -and $frame.Width -ne $first.Width) { $frame }
    }
    $capture = Join-Path $run 'window.png'
    $canvasTop = [TeXmacsWinUISmoke]::CanvasTop($hwnd, $resized.Height)
    $menuItemType = [Windows.Automation.ControlType]::MenuItem
    $editor = [Windows.Automation.AutomationElement]::FromHandle($hwnd)
    $type = [Windows.Automation.AutomationElement]::ControlTypeProperty
    $menus = [Windows.Automation.PropertyCondition]::new($type, [Windows.Automation.ControlType]::MenuBar)
    $headings = [Windows.Automation.PropertyCondition]::new($type, $menuItemType)
    $menu = Wait-For 'native XAML menu bar with a visible heading' {
        foreach ($bar in $editor.FindAll([Windows.Automation.TreeScope]::Descendants, $menus)) {
            $heading = $bar.FindFirst([Windows.Automation.TreeScope]::Descendants, $headings)
            if ($heading -and $heading.Current.ClassName -in 'MenuBarItem','Microsoft.UI.Xaml.Controls.MenuBarItem' -and
                !$heading.Current.IsOffscreen -and !$heading.Current.BoundingRectangle.IsEmpty) {
                return @{ Bar = $bar.Current.BoundingRectangle; Heading = $heading.Current.BoundingRectangle }
            }
        }
    }
    $lastBottom = $menu.Bar.Bottom
    foreach ($slot in 'Main','Mode','Focus') {
        $bar = Wait-For "$slot native CommandBar" { Find-Toolbar $slot }
        $bounds = $bar.Current.BoundingRectangle
        if ($slot -eq 'Main') {
            # The default WinUI header needs 40 DIPs and can grow with text scaling.
            $mainTop = [TeXmacsWinUISmoke]::ClientYDip($hwnd, $bounds.Top)
            $menuTop = [TeXmacsWinUISmoke]::ClientYDip($hwnd, $menu.Bar.Top)
            if ($mainTop -lt 39.5 -or [Math]::Abs($menuTop) -gt 1 -or
                [Math]::Abs($bounds.Top - $menu.Bar.Bottom) -gt 1 -or
                $menu.Heading.Top -lt $menu.Bar.Top - 1 -or $menu.Heading.Bottom -gt $bounds.Top + 1) {
                throw "Invalid native menu height: main toolbar starts at $mainTop DIPs, menu=$($menu.Bar), heading=$($menu.Heading), toolbar=$bounds"
            }
        }
        if ($bounds.IsEmpty -or $bounds.Height -le 0 -or $bounds.Y -lt $lastBottom - 1) {
            throw "Invalid bounds for the $slot toolbar: $bounds"
        }
        $lastBottom = $bounds.Bottom
    }
    $editorCapture = Join-Path $run 'editor.png'
    [TeXmacsWinUISmoke]::CaptureClient($hwnd, $editorCapture)
    Test-FocusToolbarAlignment $editorCapture
    $wideFocus = (Find-Toolbar 'Focus').Current.BoundingRectangle.Width
    $wideMenu = @(Get-MenuHeadings | ForEach-Object { $_.Current.Name })
    if (!$wideMenu.Count -or $wideMenu[-1] -ne 'WinUI tail') { throw 'Expected the wide menu fixture to be fully visible' }
    # Reopening after a wide/narrow reflow must keep keyboard access to the menu.
    foreach ($cycle in 1..2) {
        $initialWidth = [TeXmacsWinUISmoke]::ResizeWidth($hwnd, 440)
        $null = Wait-For 'Focus toolbar moving commands into overflow' {
            $frame = [TeXmacsWinUISmoke]::FrameSize($image)
            $frame.Width -gt 0 -and $frame.Width -lt $resized.Width -and (Find-VisibleId 'TeXmacsToolbarFocusMore')
        }
        [IO.File]::Delete((Join-Path $run 'menu-invoked'))
        Test-NarrowMenu $wideMenu
        $null = [TeXmacsWinUISmoke]::ResizeWidth($hwnd, $initialWidth)
        $null = Wait-For 'Focus toolbar restoring its primary commands' {
            $focusBar = Find-Toolbar 'Focus'
            $frame = [TeXmacsWinUISmoke]::FrameSize($image)
            $frame.Width -eq $resized.Width -and $focusBar -and [Math]::Abs($focusBar.Current.BoundingRectangle.Width - $wideFocus) -le 1 -and
                !(Find-VisibleId 'TeXmacsToolbarFocusMore')
        }
        $null = Wait-For 'restoring the ordered menu headings at full width' {
            $restoredMenu = @(Get-MenuHeadings | ForEach-Object { $_.Current.Name })
            ![string]::CompareOrdinal(($restoredMenu -join '|'), ($wideMenu -join '|')) -and !(Find-VisibleId 'TeXmacsMenuOverflow')
        }
    }
    $restoredCapture = Join-Path $run 'toolbar-restored.png'
    [TeXmacsWinUISmoke]::CaptureClient($hwnd, $restoredCapture)
    Test-FocusToolbarAlignment $restoredCapture
    $saveLabel, $exportLabel, $postscriptLabel, $toolbarSave, $fractionLabel, $saveAsLabel =
        [IO.File]::ReadAllLines((Join-Path $run 'menu-labels'))
    # Postscript opens a file chooser and its menu label includes an ellipsis.
    $postscriptLabel += [char]0x2026
    foreach ($slot in 'Main','Mode','Focus') { Test-ToolbarInventory 'text' $slot }
    [TeXmacsWinUISmoke]::Click($hwnd, 20, 16)
    $null = Wait-For 'the native File flyout with the Save command' { Find-MenuControl $menuItemType $saveLabel }
    [IO.File]::WriteAllText($focusRequest, 'canvas')
    $null = Wait-For 'canvas focus request processed while File is open' { Test-Path "$focusRequest.done" }
    Start-Sleep -Milliseconds 400 # Let the native flyout finish its opening animation.
    [TeXmacsWinUISmoke]::CaptureClient($hwnd, (Join-Path $run 'menu.png'))
    $exportItem = Wait-For 'Export in the native File flyout' { Find-MenuControl $menuItemType $exportLabel }
    $exportItem.GetCurrentPattern([Windows.Automation.ExpandCollapsePattern]::Pattern).Expand()
    $null = Wait-For 'Postscript in the expanded Export submenu' {
        $command = Find-MenuControl $menuItemType $postscriptLabel
        $command -and $command.Current.IsEnabled
    }
    Start-Sleep -Milliseconds 400
    [TeXmacsWinUISmoke]::CaptureClient($hwnd, (Join-Path $run 'export.png'))
    [TeXmacsWinUISmoke]::Click($hwnd, ($resized.Width - 36), ($resized.Height - 42))
    $null = Wait-For 'dismissing the menu by clicking outside' {
        !(Find-MenuControl $menuItemType $saveLabel) -and !(Find-MenuControl $menuItemType $postscriptLabel)
    }
    $baselineInk = [TeXmacsWinUISmoke]::CaptureInk($hwnd, $capture)

    [TeXmacsWinUISmoke]::Key($hwnd, 0x23) # Start the caret outside the text midpoint.
    $textPoint = [TeXmacsWinUISmoke]::TextCenter($image)
    # TeXmacs classifies a second document click within 500 ms as a double click.
    Start-Sleep -Milliseconds 600
    [TeXmacsWinUISmoke]::Click($hwnd, $textPoint.X, ($textPoint.Y + $canvasTop))
    $null = Wait-For 'native text input focus after a document click' {
        [TeXmacsWinUISmoke]::EditorHasTextFocus($hwnd)
    }
    [TeXmacsWinUISmoke]::ClickButton($hwnd, $textPoint.X, ($textPoint.Y + $canvasTop), $true)
    $contextAction = Wait-For 'native editor context menu at the clicked word' { Find-MenuControl $menuItemType 'WinUI context action 0' }
    $contextAction.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke()
    # Send once on the first return of document focus, during flyout dismissal.
    $null = Wait-For 'Applications key on return of editor text focus' {
        [TeXmacsWinUISmoke]::TryPressKeyWithTextFocus($hwnd, 0x5D)
    } 1
    $null = Wait-For 'the original Scheme context command' { Test-Path (Join-Path $run 'context-invoked1') }
    $reopened = Wait-For 'new native context menu at the keyboard caret' {
        Find-MenuControl $menuItemType 'WinUI context action 1'
    }
    $secondCommand = Join-Path $run 'context-invoked2'
    $reopened.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke()
    # A command can finish while the closing XAML popup still has keyboard focus.
    $null = Wait-For 'the second Scheme context command' { [IO.File]::Exists($secondCommand) } 1
    [TeXmacsWinUISmoke]::PressKey($hwnd, 0x79, $true) # Shift+F10
    $null = Wait-For 'Shift+F10 reopening the menu after the command' {
        Find-MenuControl $menuItemType 'WinUI context action 2'
    }
    [TeXmacsWinUISmoke]::PressKey($hwnd, 0x1B)
    $null = Wait-For 'Escape dismissing the context menu and restoring editor text focus' {
        !(Find-MenuControl $menuItemType 'WinUI context action 2') -and
            [TeXmacsWinUISmoke]::EditorHasTextFocus($hwnd)
    }
    [TeXmacsWinUISmoke]::PressKey($hwnd, 0x79) # F10
    $null = Wait-For 'keyboard focus in the native menu bar after F10' { Test-MenuBarFocus }
    [TeXmacsWinUISmoke]::PressKey($hwnd, 0x1B) # Escape
    $null = Wait-For 'Escape returning keyboard focus to the editor' {
        [TeXmacsWinUISmoke]::EditorHasTextFocus($hwnd)
    }
    # The context command may have selected the word. Start at its end,
    # then use a fresh single click for the independent caret placement test.
    [TeXmacsWinUISmoke]::Key($hwnd, 0x23)
    Start-Sleep -Milliseconds 650
    $current = [TeXmacsWinUISmoke]::FrameSize($image)
    $testWord = [TeXmacsWinUISmoke]::TextCenter($image)
    $currentTop = [TeXmacsWinUISmoke]::CanvasTop($hwnd, $current.Height)
    $endX = [TeXmacsWinUISmoke]::CaretScreenX($hwnd)
    # Exercise selection on the same known single word used for caret placement.
    [TeXmacsWinUISmoke]::DragText($hwnd, $testWord.X, ($testWord.Y + $currentTop), 24)
    $dragResult = Join-Path $run 'inventory.drag-selection'
    # Posted keys may be processed before the final physical pointer event.
    $null = Wait-For 'the physical drag selecting document text' {
        [TeXmacsWinUISmoke]::Key($hwnd, 0x80) # F17 queries selection-active-any?.
        (Test-Path $dragResult) -and [TeXmacsWinUISmoke]::ReadDocument($dragResult) -eq 'pass'
    }
    [TeXmacsWinUISmoke]::Key($hwnd, 0x23) # Collapse selection at End for the click below.
    Start-Sleep -Milliseconds 650
    [TeXmacsWinUISmoke]::Click($hwnd, $testWord.X, ($testWord.Y + $currentTop))
    $null = Wait-For 'the physical click moving the document caret off the word end' {
        $x = [TeXmacsWinUISmoke]::CaretScreenX($hwnd)
        $x -ne [Int32]::MinValue -and $x -lt $endX
    }
    [TeXmacsWinUISmoke]::Post($hwnd, 0x0102, [char]'Q')
    [TeXmacsWinUISmoke]::Click($hwnd, 20, 16)
    $saveItem = Wait-For 'Save in the reopened native File menu' { Find-MenuControl $menuItemType $saveLabel }
    $presenter = [Windows.Automation.TreeWalker]::RawViewWalker.GetParent($saveItem)
    $namedSave = [Windows.Automation.PropertyCondition]::new([Windows.Automation.AutomationElement]::NameProperty, $saveLabel)
    $saveRows = @($presenter.FindAll([Windows.Automation.TreeScope]::Children, $namedSave) | Where-Object { !$_.Current.IsOffscreen })
    if ($saveRows.Count -ne 1) { throw "Reopened File menu contains $($saveRows.Count) visible Save commands" }
    $saveItem.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke()
    $null = Wait-For 'mouse positioning the caret inside Baseline' {
        try {
            $s = [TeXmacsWinUISmoke]::ReadDocument($document)
            foreach ($index in 1..7) {
                if ($s.Contains('Baseline'.Insert($index, 'Q'))) { return $true }
            }
            return $false
        } catch [IO.IOException] { $false }
    }
    foreach ($ch in 'WinUIabcX'.ToCharArray()) {
        [TeXmacsWinUISmoke]::Post($hwnd, 0x0102, [char]$ch)
    }
    [TeXmacsWinUISmoke]::Key($hwnd, 0x08) # Backspace must remove the X
    [TeXmacsWinUISmoke]::Post($hwnd, 0x0102, [char]'Z')
    # U+20000 arrives at a Unicode HWND as a UTF-16 surrogate pair.
    [TeXmacsWinUISmoke]::Post($hwnd, 0x0102, 0xD840)
    [TeXmacsWinUISmoke]::Post($hwnd, 0x0102, 0xDC00)
    $saveButton = Wait-For 'original Save dropdown in the main toolbar' { Find-Tool 'Main' $toolbarSave }
    Click-Tool $saveButton
    $saveItem = Wait-For 'the native toolbar Save flyout' { Find-MenuControl $menuItemType $saveLabel }
    $null = Wait-For 'the original Save as option in the toolbar flyout' {
        (Find-MenuControl $menuItemType $saveAsLabel) -or
        (Find-MenuControl $menuItemType ($saveAsLabel + [char]0x2026))
    }
    Start-Sleep -Milliseconds 350
    [TeXmacsWinUISmoke]::CaptureClient($hwnd, (Join-Path $run 'toolbar-save.png'))
    $saveItem.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke()
    $null = Wait-For 'edited and saved TeXmacs document' {
        try {
            $text = [TeXmacsWinUISmoke]::ReadDocument($document)
            ($text -cmatch 'QWinUIabcZ') -and
                (($text -match '#20000') -or $text.Contains([char]::ConvertFromUtf32(0x20000)))
        } catch [IO.IOException] { $false }
    }
    [TeXmacsWinUISmoke]::CommitImeChar($hwnd, 0x4E2D)
    [TeXmacsWinUISmoke]::Key($hwnd, 0x87)
    $null = Wait-For 'saved IME result character' {
        try {
            $text = [TeXmacsWinUISmoke]::ReadDocument($document)
            ($text -match '#4E2D') -or $text.Contains([char]0x4E2D)
        } catch [IO.IOException] { $false }
    }
    if ($baselineInk -gt 0) {
        $null = Wait-For 'new glyphs presented inside the real resized XAML window' {
            ([TeXmacsWinUISmoke]::CaptureInk($hwnd, $capture) -gt $baselineInk + 15)
        }
    }
    [TeXmacsWinUISmoke]::Key($hwnd, 0x83) # F20 shows the user-provided row.
    $userAction = Wait-For 'the configured user toolbar command' { Find-Tool 'User' 'WinUI user action' }
    Click-Tool $userAction
    $null = Wait-For 'the original user toolbar command callback' { Test-Path (Join-Path $run 'tool-invoked') }
    [TeXmacsWinUISmoke]::Key($hwnd, 0x82) # F19 hides the user-provided row.
    $null = Wait-For 'hiding the configured row' { !(Find-Toolbar 'User') }
    [TeXmacsWinUISmoke]::Key($hwnd, 0x85) # F22 enters inline math.
    $null = Wait-For 'the mode toolbar updating to math' { Find-Tool 'Mode' $fractionLabel }
    [TeXmacsWinUISmoke]::UnpairedCanvasRelease($hwnd, 8, ($currentTop + 4))
    [TeXmacsWinUISmoke]::Key($hwnd, 0x81) # F18 queries the actual editor cursor.
    $caretResult = Join-Path $run 'inventory.math-caret'
    $null = Wait-For 'the math caret probe' { Test-Path $caretResult }
    if ([IO.File]::ReadAllText($caretResult) -ne 'pass') {
        throw 'A pointer move or unpaired release moved the caret out of the formula.'
    }
    Test-ToolbarInventory 'math' 'Mode'
    [TeXmacsWinUISmoke]::Key($hwnd, 0x84) # F21 undoes the test formula.
    $null = Wait-For 'the mode toolbar returning to text' { !(Find-Tool 'Mode' $fractionLabel) }
    [TeXmacsWinUISmoke]::Key($hwnd, 0x87) # F24 saves after undo.
    $previousWidth = [TeXmacsWinUISmoke]::ResizeWidth($hwnd, 440)
    $narrowBar = Wait-For 'narrow main toolbar' {
        $b = Find-Toolbar 'Main'
        $frame = [TeXmacsWinUISmoke]::FrameSize($image)
        if ($b -and $frame.Width -gt 0 -and $frame.Width -lt 550 -and
            !(Find-VisibleId 'TeXmacsTool_tm_forward.xpm')) { $b }
    }
    Open-ToolbarOverflow $narrowBar
    $null = Wait-For 'the last original toolbar command in overflow' {
        Find-VisibleId 'TeXmacsTool_tm_forward.xpm'
    }
    [TeXmacsWinUISmoke]::PressKey($hwnd, 0x1B)
    $null = [TeXmacsWinUISmoke]::ResizeWidth($hwnd, $previousWidth)
    Test-WinUIControls $hwnd
    [TeXmacsWinUISmoke]::Post($hwnd, 0x0010, 0) # WM_CLOSE
    $null = Wait-For 'closing the saved document window' {
        $process.HasExited -or
            ([TeXmacsWinUISmoke]::Window($process.Id, 'winui-check') -eq [IntPtr]::Zero)
    }
    # First-run startup can leave another window on the welcome document.
    # Close each remaining top-level editor window of this process once.
    $closed = @{$hwnd = $true}
    $timer = [Diagnostics.Stopwatch]::StartNew()
    while (-not $process.WaitForExit(200)) {
        $other = [TeXmacsWinUISmoke]::Window($process.Id, '')
        if ($other -ne [IntPtr]::Zero -and -not $closed.ContainsKey($other)) {
            $closed[$other] = $true
            [TeXmacsWinUISmoke]::Post($other, 0x0010, 0)
        }
        if ($timer.Elapsed.TotalSeconds -ge $TimeoutSeconds) {
            throw "Editor remained alive after closing its windows; see $run"
        }
    }
    if ($process.ExitCode -ne 0) { throw "Editor exit code $($process.ExitCode)" }
    Write-Output "PASS: XAML island, frames $first to $resized, File/Export/Postscript, four native toolbars, toolbar Save, user command/visibility, math/text refresh, narrow overflow, F10/Escape focus, mouse caret placement, IME commit, UTF-16 input, Backspace and Close"
} finally {
    [TeXmacsWinUISmoke]::RestorePointer()
    if (-not $process.HasExited) { $process.Kill(); $process.WaitForExit() }
    $process.Dispose()
}
