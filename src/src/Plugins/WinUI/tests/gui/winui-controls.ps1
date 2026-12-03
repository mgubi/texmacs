# Dot-sourced by winui-smoke.ps1. All Scheme triggers, documents and answers
# are inside its scratch run, and all automation searches start at its process.
function Initialize-WinUIControls([string]$document, [string]$init) {
    $paragraphs = (1..150 | ForEach-Object { "  Paragraph $_ has a distinct position in the document." }) -join "`r`n`r`n"
    [IO.File]::WriteAllText("$document.long.tm", "<TeXmacs|2.1.5>`r`n`r`n<style|generic>`r`n`r`n<\body>`r`n$paragraphs`r`n</body>")
    [IO.File]::AppendAllText($init, @'

(define (control-path suffix)
  (system->url (string-append (getenv "TEXMACS_WINUI_TEST_DOCUMENT") suffix)))
(define (control-answer suffix value) (string-save value (control-path suffix)))
(tm-menu (texmacs-popup-menu)
  (former)
  (tile 3
    (symbol "<alpha>" (control-answer ".palette" "alpha"))
    ((balloon (icon "tm_italic.xpm") "Italic probe") (control-answer ".palette" "italic"))
    ((color "#336699" #f #f 24 24) (control-answer ".palette" "swatch"))))
(tm-widget (winui-form-probe)
  (form "winui-navigation"
    (vertical
      (form-input "first" "string" (list "abcd" "abcdef") "180px")
      (form-input "second" "string" (list "next") "180px")
      (aligned
        (meti (verb (text "CheckBox probe"))
          (toggle (control-answer ".checkbox" (if answer "on" "off")) #f)))
      (filtered-choice (control-answer ".filtered" (string-append answer "|" filter))
                       '("Apple" "Apricot" "Orange") "" ""))))
(tm-widget (winui-tree-probe)
  (resize "520px" "230px"
    (vertical
      (hsplit
        (resize (list "210px" "320px" "410px") "200px"
          (tree-view (lambda args (control-answer ".tree-result" (object->string args)))
            (stree->tree '(root (item "Parent" "open" "p"
                                      (item "Child" "open-child" "child-id"))
                                (item "Second" "open-second" "second-id")))
            (stree->tree '(tuple (item "DisplayRole" "CommandRole" "UserRole:1")))))
        (resize (list "70px" "170px" "280px") "200px" (text "Second pane")))
      ---)))
(control-answer ".control-labels"
  (string-append (cork->utf8 (translate "yes")) "\n"
                 (cork->utf8 (translate "Ok")) "\n"
                 (cork->utf8 (translate "User preferences")) "\n"
                 (cork->utf8 (translate "Space bar in text mode:")) "\n"
                 (cork->utf8 (translate "Maths")) "\n"
                 (cork->utf8 (translate "Use extensible brackets")) "\n"
                 (cork->utf8 (translate "Debug")) "\n"
                 (cork->utf8 (translate "Open debug console")) "\n"
                 (cork->utf8 (translate "Convert"))))
(let poll ((steps '("long" "before" "after" "message" "question" "color" "background" "prefs" "form" "form-value" "tree" "original")))
  (when (pair? steps)
    (delayed (:pause 100)
      (let ((step (car steps)))
        (if (url-exists? (control-path (string-append ".request-" step)))
            (begin
              (cond ((equal? step "long")
                     (load-buffer (control-path ".long.tm"))
                     (switch-to-buffer* (control-path ".long.tm")))
                    ((or (equal? step "before") (equal? step "after"))
                     (control-answer (string-append ".scroll-" step)
                                     (number->string (get-scroll-y))))
                    ((equal? step "message") (show-message "Native message probe" "Native message"))
                    ((equal? step "question")
                     (set-preference "interactive questions" "popup")
                     (user-confirm "WinUI confirmation probe?" #f
                       (lambda (ok) (control-answer ".confirmed" (if ok "yes" "no")))))
                    ((equal? step "color")
                     (control-answer ".palette-started" "yes")
                     (interactive-color
                       (lambda (color) (control-answer ".color" color)) (list "#336699" "#cc6633")))
                    ((equal? step "background")
                     (let ((pattern '(pattern "checker.png" "1cm" "1cm")))
                       (interactive-background
                         (lambda (v) (control-answer ".pattern" (if (equal? v pattern) "same" "wrong")))
                         (list "#336699" pattern))))
                    ((equal? step "prefs") (open-preferences-window))
                    ((equal? step "form") (top-window winui-form-probe "WinUI form probe"))
                    ((equal? step "form-value")
                     (control-answer ".form-value" (form-named-ref "winui-navigation" "first")))
                    ((equal? step "tree") (top-window winui-tree-probe "WinUI tree probe"))
                    ((equal? step "original")
                     (switch-to-buffer* (control-path ""))
                     (control-answer ".restored" "yes")))
              (poll (cdr steps)))
            (poll steps))))))
'@)
}

function Test-WinUIControls([IntPtr]$window) {
    $ae = [Windows.Automation.AutomationElement]
    $subtree = [Windows.Automation.TreeScope]::Descendants
    $property = [Windows.Automation.PropertyCondition]
    $editor = $ae::FromHandle($window)
    if ($editor.Current.ProcessId -ne $process.Id) { throw 'The editor window has changed owner' }
    function Request-Control([string]$step) { [IO.File]::WriteAllText("$document.request-$step", $step) }
    function Find-Control($root, $field, $value) {
        $root.FindFirst($subtree, $property::new($field, $value))
    }
    function Find-ProcessControl($field, $value, [scriptblock]$accept) {
        $owned = $property::new($ae::ProcessIdProperty, $process.Id)
        $match = $property::new($field, $value)
        foreach ($root in $ae::RootElement.FindAll([Windows.Automation.TreeScope]::Children, $owned)) {
            foreach ($control in $root.FindAll($subtree, $match)) {
                if (!$control.Current.IsOffscreen -and (!$accept -or (& $accept $control))) { return $control }
            }
        }
    }
    function Get-Dialog {
        Wait-For 'native XAML ContentDialog' { Find-ProcessControl $ae::AutomationIdProperty 'TeXmacsDialog' }
    }
    function Get-PresetDialog {
        Wait-For 'current color dialog with a native preset selector' {
            Find-ProcessControl $ae::AutomationIdProperty 'TeXmacsDialog' {
                param($candidate)
                $presets = Find-Control $candidate $ae::AutomationIdProperty 'TeXmacsColorPresets'
                $presets -and !$presets.Current.IsOffscreen -and
                    $presets.Current.ControlType -eq [Windows.Automation.ControlType]::ComboBox
            }
        }
    }
    function Invoke-Button($root, [string]$name) {
        $match = [Windows.Automation.AndCondition]::new(
            $property::new($ae::ControlTypeProperty, [Windows.Automation.ControlType]::Button),
            $property::new($ae::NameProperty, $name))
        $button = Wait-For "dialog button $name" { $root.FindFirst($subtree, $match) }
        $button.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke()
    }
    function Select-Preset($dialog, [string]$name) {
        $presets = Find-Control $dialog $ae::AutomationIdProperty 'TeXmacsColorPresets'
        $expand = $presets.GetCurrentPattern([Windows.Automation.ExpandCollapsePattern]::Pattern)
        $expand.Expand()
        $item = Wait-For "preset $name" { Find-MenuControl ([Windows.Automation.ControlType]::ListItem) $name }
        $item.GetCurrentPattern([Windows.Automation.SelectionItemPattern]::Pattern).Select()
        if ($expand.Current.ExpandCollapseState -eq [Windows.Automation.ExpandCollapseState]::Expanded) {
            $expand.Collapse()
        }
    }
    $yes, $ok, $title, $keyboardField, $mathTab, $brackets, $debugTab, $openConsole, $convertTab = [IO.File]::ReadAllLines("$document.control-labels")
    Request-Control 'long'
    function Wait-ControlWindow([string]$title) {
        Wait-For "document or form $title" {
            $found = [TeXmacsWinUISmoke]::Window($process.Id, $title)
            if ($found -ne [IntPtr]::Zero) { $found }
        }
    }
    $window = Wait-ControlWindow '.long.tm'
    $editor = $ae::FromHandle($window)
    $null = Wait-For 'native status bar' { Find-Control $editor $ae::AutomationIdProperty 'TeXmacsStatus' }
    $range = Wait-For 'native scroll range of the long document' {
        $bar = Find-Control $editor $ae::AutomationIdProperty 'TeXmacsVerticalScroll'
        if ($bar) {
            $r = $bar.GetCurrentPattern([Windows.Automation.RangeValuePattern]::Pattern)
            if ($r.Current.Maximum -gt 100) { $r }
        }
    }
    Request-Control 'before'
    $null = Wait-For 'initial editor viewport' { Test-Path "$document.scroll-before" }
    $range.SetValue($range.Current.Maximum * 0.55)
    $null = Wait-For 'updated native scrollbar' { $range.Current.Value -gt $range.Current.Maximum * 0.4 }
    Request-Control 'after'
    $null = Wait-For 'document scrolled by the native scrollbar' {
        (Test-Path "$document.scroll-after") -and
        ([IO.File]::ReadAllText("$document.scroll-after") -ne [IO.File]::ReadAllText("$document.scroll-before"))
    }

    if (-not ('TeXmacsContextProbe' -as [type])) {
        Add-Type -ReferencedAssemblies System.Drawing -TypeDefinition @'
using System;
using System.Drawing;
using System.Runtime.InteropServices;
public static class TeXmacsContextProbe {
    [StructLayout(LayoutKind.Sequential)] struct Rect { public int left, top, right, bottom; }
    [DllImport("user32")] static extern uint GetWindowThreadProcessId(IntPtr w, out int pid);
    [DllImport("user32")] static extern bool GetClientRect(IntPtr w, out Rect r);
    [DllImport("user32")] static extern IntPtr GetForegroundWindow();
    [DllImport("user32")] static extern IntPtr SetThreadDpiAwarenessContext(IntPtr context);
    [DllImport("user32",SetLastError=true)] static extern IntPtr SendMessageTimeoutW(IntPtr w,uint msg,UIntPtr wp,IntPtr lp,uint flags,uint timeout,out UIntPtr result);
    public static bool SpectrumReady(int pid, int x, int y, int width, int height) {
        int owner;
        if (width < 12 || height < 12 ||
            GetWindowThreadProcessId(GetForegroundWindow(),out owner) == 0 || owner != pid) return false;
        var previous = SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            using (var b = new Bitmap(width,height))
            using (var g = Graphics.FromImage(b)) {
                g.CopyFromScreen(x,y,0,0,b.Size);
                int colored = 0;
                for (int i=1; i<6; ++i)
                    for (int j=1; j<6; ++j) {
                        var c = b.GetPixel(width*i/6,height*j/6);
                        if (Math.Max(c.R,Math.Max(c.G,c.B)) - Math.Min(c.R,Math.Min(c.G,c.B)) > 45) ++colored;
                    }
                return colored >= 6;
            }
        } finally { if (previous!=IntPtr.Zero) SetThreadDpiAwarenessContext(previous); }
    }
    public static void Open(IntPtr w, int pid) {
        int owner; Rect r;
        var previous=SetThreadDpiAwarenessContext((IntPtr)(-4));
        try {
            if (GetWindowThreadProcessId(w,out owner)==0 || owner!=pid || !GetClientRect(w,out r)) throw new Exception("Wrong document window");
            var xy=(IntPtr)((r.right/2) | ((r.bottom*2/3)<<16));
            UIntPtr ignored;
            foreach (uint msg in new uint[]{0x204,0x205})
                if (SendMessageTimeoutW(w,msg,(UIntPtr)(msg==0x204?2u:0u),xy,2,2000,out ignored)==IntPtr.Zero)
                    throw new Exception("Editor did not handle the context click");
        } finally { if (previous!=IntPtr.Zero) SetThreadDpiAwarenessContext(previous); }
    }
}
'@
    }
    [TeXmacsContextProbe]::Open($window, $process.Id)
    $null = Wait-For 'editor right-click MenuFlyout' {
        $menu = Find-MenuControl ([Windows.Automation.ControlType]::Menu)
        if ($menu -and (Find-Control $menu $ae::ControlTypeProperty ([Windows.Automation.ControlType]::MenuItem))) { $menu }
    }
    $cell = Wait-For 'clickable native swatch in the context palette' {
        Find-MenuControl ([Windows.Automation.ControlType]::Button) '#336699'
    }
    $cell.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke()
    $null = Wait-For 'original palette command' {
        (Test-Path "$document.palette") -and ([IO.File]::ReadAllText("$document.palette") -eq 'swatch')
    }
    Request-Control 'message'
    $dialog = Get-Dialog
    $null = Wait-For 'native message text' { Find-Control $dialog $ae::NameProperty 'Native message probe' }
    Invoke-Button $dialog $ok
    Request-Control 'question'
    $dialog = Wait-For 'native confirmation' {
        $d = Find-ProcessControl $ae::AutomationIdProperty 'TeXmacsDialog'
        if ($d -and (Find-Control $d $ae::NameProperty 'WinUI confirmation probe?')) { $d }
    }
    Invoke-Button $dialog $yes
    $null = Wait-For 'yes delivered to Scheme' {
        (Test-Path "$document.confirmed") -and ([IO.File]::ReadAllText("$document.confirmed") -eq 'yes')
    }
    Request-Control 'color'
    $null = Wait-For 'opening the Scheme palette command' { Test-Path "$document.palette-started" }
    $dialog = Get-PresetDialog
    $spectrum = Wait-For 'rendered native color spectrum' {
        $s = Find-Control $dialog $ae::AutomationIdProperty 'ColorSpectrum'
        if (!$s) { $s = Find-Control $dialog $ae::ClassNameProperty 'Microsoft.UI.Xaml.Controls.Primitives.ColorSpectrum' }
        if ($s) {
            $r = $s.Current.BoundingRectangle
            if ([TeXmacsContextProbe]::SpectrumReady($process.Id, $r.X, $r.Y, $r.Width, $r.Height)) { $s }
        }
    }
    [TeXmacsWinUISmoke]::CaptureClient($window, (Join-Path $run 'color-dialog.png'))
    $colorValue = $spectrum.GetCurrentPattern([Windows.Automation.ValuePattern]::Pattern)
    $initial = $colorValue.Current.Value
    $r = $spectrum.Current.BoundingRectangle
    [TeXmacsWinUISmoke]::ClickElement($window, $r.X + $r.Width*0.2, $r.Y + $r.Height*0.7)
    $null = Wait-For 'spectrum click changes the color' { $colorValue.Current.Value -ne $initial }
    Select-Preset $dialog '#cc6633'
    Invoke-Button $dialog $ok
    $null = Wait-For 'selected RGB color delivered to Scheme' {
        (Test-Path "$document.color") -and ([IO.File]::ReadAllText("$document.color") -eq '#cc6633')
    }
    Request-Control 'background'
    $dialog = Get-PresetDialog
    Select-Preset $dialog 'checker.png'
    Invoke-Button $dialog $ok
    $null = Wait-For 'structured background proposal returned intact' {
        (Test-Path "$document.pattern") -and ([IO.File]::ReadAllText("$document.pattern") -eq 'same')
    }
    Request-Control 'prefs'
    $preferences = Wait-ControlWindow $title
    $form = $ae::FromHandle($preferences)
    $null = [TeXmacsWinUISmoke]::ResizeWidth($preferences, 880)
    $keyboardTab = Wait-For 'native preferences sidebar items' {
        $nav = Find-Control $form $ae::AutomationIdProperty 'TeXmacsSettingsNavigation'
        if ($nav) {
            $tabs = $nav.FindAll($subtree, $property::new($ae::ControlTypeProperty, [Windows.Automation.ControlType]::ListItem))
            if ($tabs.Count -ge 2 -and !$tabs[1].Current.IsOffscreen) { $tabs[1] }
        }
    }
    $bounds = $keyboardTab.Current.BoundingRectangle
    [TeXmacsWinUISmoke]::ClickElement($preferences, $bounds.X + $bounds.Width/2, $bounds.Y + $bounds.Height/2)
    $keyboardBox = [Windows.Automation.AndCondition]::new(
        $property::new($ae::ControlTypeProperty, [Windows.Automation.ControlType]::ComboBox),
        $property::new($ae::NameProperty, $keyboardField))
    $null = Wait-For 'keyboard preferences dropdown has its visible label' {
        $form.FindFirst($subtree, $keyboardBox)
    }
    $null = [TeXmacsWinUISmoke]::ResizeWidth($preferences, 548)
    $null = Wait-For 'compact category tabs preserve the keyboard page' {
        (Find-Control $form $ae::ClassNameProperty 'Microsoft.UI.Xaml.Controls.SelectorBarItem') -and
            $form.FindFirst($subtree, $keyboardBox)
    }
    $null = [TeXmacsWinUISmoke]::ResizeWidth($preferences, 880)
    function Select-PreferencePage([string]$name) {
        $item = Wait-For "preferences category $name" {
            $nav = Find-Control $form $ae::AutomationIdProperty 'TeXmacsSettingsNavigation'
            if ($nav) {
                $match = [Windows.Automation.AndCondition]::new(
                    $property::new($ae::NameProperty, $name),
                    $property::new($ae::ControlTypeProperty, [Windows.Automation.ControlType]::ListItem))
                $nav.FindFirst($subtree, $match)
            }
        }
        $item.GetCurrentPattern([Windows.Automation.SelectionItemPattern]::Pattern).Select()
    }
    Select-PreferencePage $mathTab
    $null = Wait-For 'math bracket preference has a named, operable checkbox' {
        $checks = $form.FindAll($subtree, $property::new($ae::ControlTypeProperty, [Windows.Automation.ControlType]::CheckBox))
        foreach ($check in $checks) {
            if ($check.Current.Name -eq $brackets -and !$check.Current.IsOffscreen -and
                $check.Current.BoundingRectangle.Width -gt 0) {
                return $check.GetCurrentPattern([Windows.Automation.TogglePattern]::Pattern)
            }
        }
    }
    Select-PreferencePage $convertTab
    $null = Wait-For 'selected converter tab has room for its underline' {
        $view = Find-Control $form $ae::AutomationIdProperty 'PART_ItemsView'
        if (!$view) { return $false }
        $selected = $view.GetCurrentPattern([Windows.Automation.SelectionPattern]::Pattern).Current.GetSelection()
        if ($selected.Count -ne 1) { return $false }
        $text = Find-Control $selected[0] $ae::AutomationIdProperty 'PART_TextVisual'
        if (!$text -or $text.Current.BoundingRectangle.IsEmpty) { return $false }
        # The WinUI template places its 3-DIP indicator below 7 DIP of text padding.
        $space = [TeXmacsWinUISmoke]::ClientYDip($preferences, $view.Current.BoundingRectangle.Bottom) -
            [TeXmacsWinUISmoke]::ClientYDip($preferences, $text.Current.BoundingRectangle.Bottom)
        $space -ge 9.5
    }
    Select-PreferencePage $debugTab
    $null = Wait-For 'debug command button has the height of a settings control' {
        $match = [Windows.Automation.AndCondition]::new(
            $property::new($ae::NameProperty, $openConsole),
            $property::new($ae::ControlTypeProperty, [Windows.Automation.ControlType]::Button))
        $button = $form.FindFirst($subtree, $match)
        if ($button -and !$button.Current.IsOffscreen) {
            $bounds = $button.Current.BoundingRectangle
            $height = [TeXmacsWinUISmoke]::ClientYDip($preferences, $bounds.Bottom) -
                [TeXmacsWinUISmoke]::ClientYDip($preferences, $bounds.Top)
            $height -ge 32
        }
    }
    [TeXmacsWinUISmoke]::Post($preferences, 0x0010, 0)
    Request-Control 'form'
    $formWindow = Wait-ControlWindow 'WinUI form probe'
    $formRoot = $ae::FromHandle($formWindow)
    $first = Wait-For 'first native form input' { Find-Control $formRoot $ae::AutomationIdProperty 'first' }
    $second = Wait-For 'second native form input' { Find-Control $formRoot $ae::AutomationIdProperty 'second' }
    $checkbox = Wait-For 'ordinary form exposes a labeled checkbox' {
        $match = [Windows.Automation.AndCondition]::new(
            $property::new($ae::NameProperty, 'CheckBox probe'),
            $property::new($ae::ControlTypeProperty, [Windows.Automation.ControlType]::CheckBox))
        $check = $formRoot.FindFirst($subtree, $match)
        if ($check -and !$check.Current.IsOffscreen -and $check.Current.BoundingRectangle.Width -gt 0) { $check }
    }
    $checkbox.GetCurrentPattern([Windows.Automation.TogglePattern]::Pattern).Toggle()
    $null = Wait-For 'ordinary checkbox activates its Scheme callback' {
        (Test-Path "$document.checkbox") -and ([IO.File]::ReadAllText("$document.checkbox") -eq 'on')
    }
    $bounds = $first.Current.BoundingRectangle
    [TeXmacsWinUISmoke]::ClickElement($formWindow, $bounds.X + $bounds.Width/2, $bounds.Y + $bounds.Height/2)
    $null = Wait-For 'focus in the first form input' { $first.Current.HasKeyboardFocus }
    $value = $first.GetCurrentPattern([Windows.Automation.ValuePattern]::Pattern)
    [TeXmacsWinUISmoke]::PressKey($formWindow, 0x24) # Home
    [TeXmacsWinUISmoke]::PressKey($formWindow, 0x2e) # Delete from the start
    $null = Wait-For 'Home places the caret at the start' { $value.Current.Value -ceq 'bcd' }
    [TeXmacsWinUISmoke]::PressKey($formWindow, 0x23) # End
    [TeXmacsWinUISmoke]::PressKey($formWindow, 0x08) # Backspace from the end
    $null = Wait-For 'End places the caret at the end' { $value.Current.Value -ceq 'bc' }
    [TeXmacsWinUISmoke]::PressKey($formWindow, 0x09)
    $null = Wait-For 'Tab moves focus to the second form input' { $second.Current.HasKeyboardFocus }
    [TeXmacsWinUISmoke]::PressKey($formWindow, 0x09, $true)
    $null = Wait-For 'Shift+Tab returns focus to the first form input' { $first.Current.HasKeyboardFocus }
    Request-Control 'form-value'
    $null = Wait-For 'Scheme receives the edited form value' {
        (Test-Path "$document.form-value") -and [IO.File]::ReadAllText("$document.form-value") -ceq 'bc'
    }
    $filter = Wait-For 'native filter input' { Find-Control $formRoot $ae::AutomationIdProperty 'Filter' }
    $filter.GetCurrentPattern([Windows.Automation.ValuePattern]::Pattern).SetValue('^Ap')
    $choice = Wait-For 'filtered form choices' {
        if (!(Find-Control $formRoot $ae::NameProperty 'Orange')) {
            Find-Control $formRoot $ae::NameProperty 'Apricot'
        }
    }
    $choice.GetCurrentPattern([Windows.Automation.SelectionItemPattern]::Pattern).Select()
    $null = Wait-For 'Scheme receives the selected choice and its filter' {
        (Test-Path "$document.filtered") -and [IO.File]::ReadAllText("$document.filtered") -ceq 'Apricot|^Ap'
    }
    [TeXmacsWinUISmoke]::Post($formWindow, 0x0010, 0)
    Request-Control 'tree'
    $treeWindow = Wait-ControlWindow 'WinUI tree probe'
    $tree = Wait-For 'native XAML TreeView' {
        Find-Control ($ae::FromHandle($treeWindow)) $ae::ControlTypeProperty ([Windows.Automation.ControlType]::Tree)
    }
    $splitter = Wait-For 'native splitter between the two tool panes' {
        Find-Control ($ae::FromHandle($treeWindow)) $ae::AutomationIdProperty 'TeXmacsHorizontalSplitter'
    }
    $before = $splitter.Current.BoundingRectangle
    [TeXmacsWinUISmoke]::DragElement($treeWindow, $before.X + $before.Width/2, $before.Y + $before.Height/2, 36)
    $null = Wait-For 'dragging the native splitter changes the tree pane width' {
        $splitter.Current.BoundingRectangle.X -gt $before.X + 10
    }
    function Find-TreeRow([string]$label) {
        $row = Find-Control $tree $ae::NameProperty $label
        while ($row -and $row.Current.ControlType -ne [Windows.Automation.ControlType]::TreeItem) {
            if ($row -eq $tree) { return }
            $row = [Windows.Automation.TreeWalker]::ControlViewWalker.GetParent($row)
        }
        return $row
    }
    $parentRow = Wait-For 'expandable Parent tree row' { Find-TreeRow 'Parent' }
    $parentRow.GetCurrentPattern([Windows.Automation.ExpandCollapsePattern]::Pattern).Expand()
    $child = Wait-For 'Child under the expanded Parent' { Find-TreeRow 'Child' }
    $rect = $child.Current.BoundingRectangle
    [TeXmacsWinUISmoke]::ClickElement($treeWindow, $rect.X + $rect.Width/2, $rect.Y + $rect.Height/2)
    $null = Wait-For 'mouse button and tree roles delivered to Scheme' {
        (Test-Path "$document.tree-result") -and
        [IO.File]::ReadAllText("$document.tree-result") -ceq '(1 "open-child" "child-id")'
    }
    [TeXmacsWinUISmoke]::PressKey($treeWindow, 0x28) # Down to the next sibling
    [TeXmacsWinUISmoke]::PressKey($treeWindow, 0x0D)
    $null = Wait-For 'keyboard selection and tree roles delivered to Scheme' {
        [IO.File]::ReadAllText("$document.tree-result") -ceq '(-1 "open-second" "second-id")'
    }
    [TeXmacsWinUISmoke]::Post($treeWindow, 0x0010, 0)
    Request-Control 'original'
    $null = Wait-For 'original document restored' { Test-Path "$document.restored" }
    Write-Output 'PASS: native status, viewport scrolling, context menu, message, confirmation, color, preferences tabs and tree pointer/keyboard callbacks'
}
