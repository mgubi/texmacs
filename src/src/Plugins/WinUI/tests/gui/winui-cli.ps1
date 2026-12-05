# Exercise the distributed editor and its Scheme resources without a desktop.
param ([Parameter(Mandatory=$true)][string]$Executable, [string]$ResourcePath,
       [string]$ScratchRoot = (Get-Location).Path)
$ErrorActionPreference = 'Stop'
$exe = (Get-Item -LiteralPath $Executable).FullName
if (-not $ResourcePath) { $ResourcePath = Split-Path (Split-Path $exe) }
$run = Join-Path (Get-Item -LiteralPath $ScratchRoot).FullName ('texmacs-cli-' + [Guid]::NewGuid().ToString('N'))
$null = [IO.Directory]::CreateDirectory($run)
$process = $null
try {
    $source = Join-Path $run 'source.tm'
    [IO.File]::WriteAllText($source, "<TeXmacs|2.1.5>`n`n<style|generic>`n`n<\body>`n  CLI <math|<frac|x<rsup|2>+1|2>>`n</body>`n")
    $pdf = Join-Path $run 'result.pdf'
    $htmlPath = Join-Path $run 'formula.html'
    $marker = (Join-Path $run 'opened.txt').Replace('\','/')
    $script = Join-Path $run 'export.scm'
    # Leave two bytes in the first 1024-byte output buffer before the surrogate pair.
    $unicodeText = ('A' * 511) + [char]::ConvertFromUtf32(0x1f600) + [char]0x4e2d + [char]0 + 'ABC'
    $unicodeUtf8 = [Text.Encoding]::UTF8.GetBytes($unicodeText)
    [IO.File]::WriteAllBytes((Join-Path $run 'unicode.utf8'), $unicodeUtf8)
    [IO.File]::WriteAllText($script, @'
(define (test-file name)
  (url-append (system-literal->url (getenv "WINUI_EXPORT_DIR")) name))
(load-buffer (test-file "source.tm") :strict)
(string-save (url->system (current-buffer)) (test-file "opened.txt"))
(export-buffer (test-file "result.pdf"))
(export-buffer (test-file "formula.html"))
(string-save (string-convert (make-string 1000 (integer->char 233)) "CP1252" "UTF-8")
             (test-file "long-text.utf8"))
(let ((utf16 (string-convert (string-load (test-file "unicode.utf8")) "UTF-8" "UTF-16LE")))
  (string-save utf16 (test-file "unicode.utf16le"))
  (string-save (string-convert utf16 "UTF-16LE" "UTF-8") (test-file "roundtrip.utf8")))
'@)
    $info = New-Object Diagnostics.ProcessStartInfo
    $info.FileName = $exe
    $info.WorkingDirectory = $run
    $info.UseShellExecute = $false
    $info.EnvironmentVariables['TEXMACS_PATH'] = (Get-Item -LiteralPath $ResourcePath).FullName
    $info.EnvironmentVariables['TEXMACS_HOME_PATH'] = Join-Path $run 'profile'
    $info.EnvironmentVariables['WINUI_EXPORT_DIR'] = $run
    $info.EnvironmentVariables['WINUI_EXPORT_SCRIPT'] = $script.Replace('\','/')
    $info.Arguments = '-headless -x "(load (getenv (symbol->string ''WINUI_EXPORT_SCRIPT)))" -q'
    $process = [Diagnostics.Process]::Start($info)
    if (-not $process.WaitForExit(120000)) { throw 'Headless editor timed out' }
    if ($process.ExitCode -ne 0) { throw "Headless editor exited with $($process.ExitCode)" }
    $utf8 = [IO.File]::ReadAllBytes((Join-Path $run 'long-text.utf8'))
    $expected = [string][char]0xe9 * 1000
    if (-not [string]::Equals([Text.Encoding]::UTF8.GetString($utf8), $expected, [StringComparison]::Ordinal)) {
        throw "CP1252 conversion produced $($utf8.Length) bytes, expected 1,000 UTF-8 e-acute characters (2,000 bytes)"
    }
    Write-Output "CP1252 conversion preserved all 1,000 characters ($($utf8.Length) UTF-8 bytes)"
    $utf16 = [IO.File]::ReadAllBytes((Join-Path $run 'unicode.utf16le'))
    if ([BitConverter]::ToString($utf16) -cne [BitConverter]::ToString([Text.Encoding]::Unicode.GetBytes($unicodeText))) {
        throw 'UTF-16LE output differs from the expected code units'
    }
    $roundTrip = [IO.File]::ReadAllBytes((Join-Path $run 'roundtrip.utf8'))
    if ([BitConverter]::ToString($roundTrip) -cne [BitConverter]::ToString($unicodeUtf8)) {
        throw 'UTF-16LE round trip changed the UTF-8 bytes'
    }
    Write-Output 'UTF-16LE output and round trip preserved the surrogate pair at the buffer boundary'
    if ([IO.File]::ReadAllText($marker) -cne $source) { throw 'The editor opened a different document' }
    $bytes = [IO.File]::ReadAllBytes($pdf)
    if ($bytes.Length -lt 5 -or [Text.Encoding]::ASCII.GetString($bytes, 0, 5) -ne '%PDF-') {
        throw "Invalid PDF at $pdf"
    }
    $html = [IO.File]::ReadAllText($htmlPath)
    $img = [regex]::Match($html, '(?is)<img\b[^>]*\bsrc="([^"]+\.png)"')
    if (-not $img.Success) { throw 'Exported HTML is missing its formula image' }
    Add-Type -AssemblyName System.Drawing
    $file = Join-Path $run $img.Groups[1].Value
    $bitmap = [Drawing.Bitmap]::FromFile($file)
    try {
        $top = 0
        $bottom = 0
        $clear = 0
        for ($y = 0; $y -lt $bitmap.Height; $y++) {
            for ($x = 0; $x -lt $bitmap.Width; $x++) {
                $pixel = $bitmap.GetPixel($x, $y)
                if ($pixel.A -eq 0) { $clear++ }
                elseif ($pixel.A -gt 96 -and $pixel.R -lt 100) {
                    if ($y -lt $bitmap.Height / 2) { $top++ } else { $bottom++ }
                }
            }
        }
        if ($top -lt 8 -or $bottom -lt 8 -or $clear -lt 8) {
            throw "Expected fraction ink above and below its midpoint on a transparent background in $file"
        }
        Write-Output "HTML formula PNG $($bitmap.Width)x$($bitmap.Height), $top upper and $bottom lower ink pixels"
    } finally { $bitmap.Dispose() }
} finally {
    if ($process) {
        if (-not $process.HasExited) { $process.Kill(); $process.WaitForExit() }
        $process.Dispose()
    }
    Remove-Item -LiteralPath $run -Recurse -Force
}
