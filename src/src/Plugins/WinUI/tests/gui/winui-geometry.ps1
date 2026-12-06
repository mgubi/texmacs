# Exercise document placement across real process restarts in an interactive session.
param([Parameter(Mandatory)][string]$Executable, [string]$ScratchRoot = $env:TEMP)
$ErrorActionPreference = 'Stop'
$Executable = (Get-Item $Executable).FullName
$run = [IO.Directory]::CreateDirectory((Join-Path $ScratchRoot ("winui-geometry-" + [guid]::NewGuid().ToString('N')))).FullName
$profilePath = [IO.Directory]::CreateDirectory("$run\profile").FullName
$prefs = "$profilePath\system\preferences.scm"
Write-Output "Geometry test files: $run"

if (!('WinUIGeometry' -as [type])) {
    Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
using System.Text;
public static class WinUIGeometry {
    [StructLayout(LayoutKind.Sequential)] public struct Point { public int x,y; }
    [StructLayout(LayoutKind.Sequential)] public struct Rect { public int left,top,right,bottom; }
    [StructLayout(LayoutKind.Sequential)] public struct Display { public int size; public Rect bounds,work; public uint flags; }
    delegate bool EnumWindow(IntPtr h, IntPtr arg);
    delegate bool EnumMonitor(IntPtr m, IntPtr dc, IntPtr r, IntPtr arg);
    [DllImport("user32")] static extern bool EnumWindows(EnumWindow cb, IntPtr arg);
    [DllImport("user32")] static extern bool EnumDisplayMonitors(IntPtr dc, IntPtr clip, EnumMonitor cb, IntPtr arg);
    [DllImport("user32")] static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
    [DllImport("user32",CharSet=CharSet.Unicode)] static extern int GetClassName(IntPtr h, StringBuilder s, int len);
    [DllImport("user32",CharSet=CharSet.Unicode)] static extern int GetWindowText(IntPtr h, StringBuilder s, int len);
    [DllImport("user32")] static extern bool IsWindowVisible(IntPtr h);
    [DllImport("user32")] static extern bool SetWindowPos(IntPtr h, IntPtr z, int x,int y,int w,int height,uint flags);
    [DllImport("user32")] static extern bool GetWindowRect(IntPtr h,out Rect r);
    [DllImport("user32")] static extern bool ClientToScreen(IntPtr h,ref Point p);
    [DllImport("user32")] static extern IntPtr MonitorFromWindow(IntPtr h,uint flags);
    [DllImport("user32",CharSet=CharSet.Unicode)] static extern bool GetMonitorInfo(IntPtr m, ref Display d);
    [DllImport("user32")] public static extern uint GetDpiForWindow(IntPtr h);
    [DllImport("user32")] public static extern uint GetDpiForSystem();
    [DllImport("user32")] public static extern IntPtr SetThreadDpiAwarenessContext(IntPtr context);
    public static IntPtr Find(uint pid) {
        IntPtr target=IntPtr.Zero;
        EnumWindows(delegate(IntPtr h, IntPtr a) {
            uint windowPid; GetWindowThreadProcessId(h,out windowPid);
            if (windowPid!=pid || !IsWindowVisible(h)) return true;
            var cls=new StringBuilder(80); var title=new StringBuilder(256);
            GetClassName(h,cls,cls.Capacity); GetWindowText(h,title,title.Capacity);
            if (cls.ToString()!="TeXmacsWinUI" || !title.ToString().Contains("Placement")) return true;
            target=h; return false;
        },IntPtr.Zero);
        return target;
    }
    public static Display Info(IntPtr m) {
        Display d=new Display(); d.size=Marshal.SizeOf(d);
        if (!GetMonitorInfo(m,ref d)) throw new Exception("GetMonitorInfo");
        return d;
    }
    public static Rect Frame(IntPtr h) {
        Rect r; if (!GetWindowRect(h,out r)) throw new Exception("GetWindowRect"); return r;
    }
    public static Point Origin(IntPtr h) {
        Point p=new Point(); if (!ClientToScreen(h,ref p)) throw new Exception("ClientToScreen"); return p;
    }
    public static IntPtr Monitor(IntPtr h) { return MonitorFromWindow(h,2); }
    public static void Arrange(IntPtr h) {
        IntPtr target=Monitor(h);
        EnumDisplayMonitors(IntPtr.Zero,IntPtr.Zero,delegate(IntPtr m,IntPtr dc,IntPtr r,IntPtr a) {
            if ((Info(m).flags&1)==0) { target=m; return false; } return true;
        },IntPtr.Zero);
        Rect work=Info(target).work;
        int w=work.right-work.left, height=work.bottom-work.top;
        if (!SetWindowPos(h,IntPtr.Zero,work.left+w/8,work.top+height/8,w/2,height/2,0x14))
            throw new Exception("SetWindowPos");
        if (!SetWindowPos(h,IntPtr.Zero,work.left+w/8,work.top+height/8,w/2,height/2,0x14))
            throw new Exception("SetWindowPos after DPI change");
    }
}
'@
}

function Wait-Geometry([string]$what, [scriptblock]$read) {
    $limit = (Get-Date).AddSeconds(35)
    do {
        $result = & $read
        if ($result) { return $result }
        if ($script:editor.HasExited) { throw "Editor exited waiting for $what" }
        Start-Sleep -Milliseconds 70
    } while ((Get-Date) -lt $limit)
    throw "Timed out waiting for $what"
}
function Start-Geometry([string]$phase) {
    foreach ($name in 'ready','finish','saved') {
        [IO.File]::Delete("$run\$name")
    }
    $script:editor = Start-Process $Executable -PassThru -WorkingDirectory $run -RedirectStandardOutput "$run\$phase.out" -RedirectStandardError "$run\$phase.err" -ArgumentList '-X -x "(load (getenv (symbol->string ''WINUI_PLACEMENT_INIT)))"'
    $null = $script:editor.Handle
    $null = Wait-Geometry "$phase document" { Test-Path "$run\ready" }
    return Wait-Geometry "$phase HWND" { $h = [WinUIGeometry]::Find($script:editor.Id); if ($h -ne [IntPtr]::Zero) { $h } }
}
function Stop-Geometry {
    [IO.File]::WriteAllText("$run\finish", '')
    if (!$script:editor.WaitForExit(20000)) { throw "Editor did not exit from its scratch document" }
    if ($script:editor.ExitCode -ne 0 -or !(Test-Path "$run\saved")) { throw 'Preferences were not saved on exit' }
    $script:editor.Dispose()
    $script:editor = $null
}
function Set-GeometryPref([string]$key, [string]$value) {
    $data = [IO.File]::ReadAllText($prefs)
    $pattern = '(?m)^\("' + [regex]::Escape($key) + '" "[^"\r\n]*"\)\r?$'
    $data = [regex]::Replace($data,$pattern,'')
    [IO.File]::WriteAllText($prefs, $data + "`n(`"$key`" `"$value`")`n")
}
function Get-GeometryPref([string]$key) {
    $pattern = '(?m)^\("' + [regex]::Escape($key) + '" "([^"\r\n]*)"\)'
    $m = [regex]::Match([IO.File]::ReadAllText($prefs), $pattern)
    if (!$m.Success) { throw "Missing geometry preference $key" }
    return $m.Groups[1].Value
}
function Assert-Point([string]$label, $actual, [int]$x, [int]$y) {
    if ([Math]::Abs($actual.x-$x) -gt 2 -or [Math]::Abs($actual.y-$y) -gt 2) {
        throw "$label expected ($x,$y), got ($($actual.x),$($actual.y))"
    }
    Write-Output "PASS $label ($($actual.x),$($actual.y))"
}

$init = @'
(define (placement-file name) (system->url (string-append (getenv "WINUI_PLACEMENT_RUN") "/" name)))
(delayed (:idle 400)
  (load-buffer (placement-file "Placement.tm"))
  (switch-to-buffer* (placement-file "Placement.tm"))
  (string-save "ok" (placement-file "ready"))
  (let poll ()
    (delayed (:pause 80)
      (if (url-exists? (placement-file "finish"))
          (begin (save-preferences) (string-save "ok" (placement-file "saved")) (quit-TeXmacs))
          (poll)))))
'@
[IO.File]::WriteAllText("$run\init.scm",$init)
[IO.File]::WriteAllText("$run\Placement.tm","<TeXmacs|2.1.5>`n`n<style|generic>`n`n<\body>`n  Placement`n</body>")
$vars = @{ TEXMACS_HOME_PATH = $profilePath; TEXMACS_PATH = (Split-Path (Split-Path $Executable))
           TEXMACS_WINUI_SHOW = '1'; WINUI_PLACEMENT_INIT = "$run\init.scm".Replace('\','/'); WINUI_PLACEMENT_RUN = $run.Replace('\','/') }
$previous = @{}
$script:editor = $null
$oldDpi = [WinUIGeometry]::SetThreadDpiAwarenessContext([IntPtr](-4))
try {
    foreach ($key in $vars.Keys) {
        $previous[$key] = [Environment]::GetEnvironmentVariable($key)
        [Environment]::SetEnvironmentVariable($key,$vars[$key])
    }
    $h = Start-Geometry 'record'
    [WinUIGeometry]::Arrange($h)
    $original = [WinUIGeometry]::Origin($h)
    $monitor = [WinUIGeometry]::Monitor($h)
    $display = [WinUIGeometry]::Info($monitor)
    $frame = [WinUIGeometry]::Frame($h)
    $dpi = [WinUIGeometry]::GetDpiForWindow($h)
    Stop-Geometry
    $records = [regex]::Matches([IO.File]::ReadAllText($prefs),'(?m)^\("winui monitor (TeXmacs(?::\d+)?)" "([^"\r\n]+)"\)')
    if (!$records.Count) { throw 'Real window move did not persist a monitor identity' }
    $ox = ($original.x-$display.bounds.left)*96/$dpi
    $oy = ($original.y-$display.bounds.top)*96/$dpi
    $slots = @(@('TeXmacs') + @($records | ForEach-Object { $_.Groups[1].Value }) | Select-Object -Unique)
    $source = $null
    foreach ($record in $records) {
        $name = $record.Groups[1].Value
        if ([Math]::Abs([int](Get-GeometryPref "winui monitor x $name")-$ox) -le 1 -and
            [Math]::Abs([int](Get-GeometryPref "winui monitor y $name")-$oy) -le 1) { $source = $name; break }
    }
    if (!$source) { throw "No persisted monitor offset matched the actual HWND at ($ox,$oy) DIPs" }
    $recorded = @{}
    foreach ($key in 'winui monitor','winui monitor x','winui monitor y','width','height') {
        $recorded[$key] = Get-GeometryPref "$key $source"
    }
    Write-Output "Recorded $source on $($recorded['winui monitor']) at ($ox,$oy) DIPs; restart slots $slots"
    # Choose a different, fully visible origin for the old absolute settings.
    $work = $display.work
    $farX = $work.right - ($frame.right-$frame.left) + ($original.x-$frame.left) - 12
    $farY = $work.bottom - ($frame.bottom-$frame.top) + ($original.y-$frame.top) - 12
    if ([Math]::Abs($farX-$original.x) -lt 12 -and [Math]::Abs($farY-$original.y) -lt 12) { throw 'Insufficient work area to distinguish anchors' }
    $systemDpi = [WinUIGeometry]::GetDpiForSystem()
    foreach ($slot in $slots) {
        # A first-run welcome can own slot one before the fixture opens. A
        # warm start may reuse slot one directly for the fixture.
        foreach ($key in $recorded.Keys) { Set-GeometryPref "$key $slot" $recorded[$key] }
        Set-GeometryPref "abscissa $slot" ([Math]::Round($farX*96/$systemDpi))
        Set-GeometryPref "ordinate $slot" ([Math]::Round($farY*96/$systemDpi))
    }
    $h = Start-Geometry 'restore'
    if ([WinUIGeometry]::Monitor($h) -ne $monitor) { throw 'Document reopened on another monitor' }
    Assert-Point "monitor-relative restore at $dpi DPI" ([WinUIGeometry]::Origin($h)) $original.x $original.y
    Stop-Geometry
    foreach ($slot in $slots) {
        Set-GeometryPref "winui monitor $slot" "missing-monitor-for-regression"
        Set-GeometryPref "abscissa $slot" ([Math]::Round($farX*96/$systemDpi))
        Set-GeometryPref "ordinate $slot" ([Math]::Round($farY*96/$systemDpi))
    }
    $h = Start-Geometry 'disconnected'
    Assert-Point 'disconnected monitor uses absolute fallback' ([WinUIGeometry]::Origin($h)) $farX $farY
    Stop-Geometry
    foreach ($slot in $slots) {
        Set-GeometryPref "winui monitor $slot" "missing-monitor-for-regression"
        Set-GeometryPref "abscissa $slot" '50000'
        Set-GeometryPref "ordinate $slot" '50000'
        Set-GeometryPref "width $slot" ([int](($work.right-$work.left)*96/$dpi)+250)
        Set-GeometryPref "height $slot" ([int](($work.bottom-$work.top)*96/$dpi)+250)
    }
    $h = Start-Geometry 'oversized'
    $actual = [WinUIGeometry]::Frame($h)
    $available = ([WinUIGeometry]::Info([WinUIGeometry]::Monitor($h))).work
    if ($actual.left -lt $available.left-2 -or $actual.top -lt $available.top-2 -or
        $actual.right -gt $available.right+2 -or $actual.bottom -gt $available.bottom+2) {
        throw "Restored frame ($($actual.left),$($actual.top),$($actual.right),$($actual.bottom)) exceeds the available work area"
    }
    Write-Output "PASS offscreen oversized frame fits the available work area ($($actual.left),$($actual.top),$($actual.right),$($actual.bottom))"
    Stop-Geometry
} finally {
    if ($script:editor) {
        if (!$script:editor.HasExited) { $script:editor.Kill(); $script:editor.WaitForExit() }
        $script:editor.Dispose()
    }
    foreach ($key in $previous.Keys) { [Environment]::SetEnvironmentVariable($key,$previous[$key]) }
    if ($oldDpi -ne [IntPtr]::Zero) { $null = [WinUIGeometry]::SetThreadDpiAwarenessContext($oldDpi) }
}
