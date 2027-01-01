# Installs the finished setup.exe silently, starts WijaiKrub, and checks that R serves the app and stops with it.
# With -Previous, that older setup.exe is installed first, so the test covers updating as well.
# With -Beside, that normal setup.exe is installed first and must be left untouched by this beta.
param([Parameter(Mandatory)][string]$Setup, [string]$Previous = "", [string]$Beside = "")
$ErrorActionPreference = "Stop"
$Dir = Join-Path $env:RUNNER_TEMP "WijaiKrub-installed"
$Programs = Join-Path $env:LOCALAPPDATA "Programs"
function Get-NormalApp { Get-ChildItem (Join-Path $Programs "WijaiKrub") -Recurse -File | Get-FileHash | ForEach-Object { "$($_.Path) $($_.Hash)" } }
if ($Beside) {
    # Both in their default folders, as on a tester's computer.
    $p = Start-Process $Beside -ArgumentList "/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", "/CURRENTUSER" -Wait -PassThru
    if ($p.ExitCode -ne 0) { throw "$Beside exit code $($p.ExitCode)" }
    $Before = @(Get-NormalApp)
    $p = Start-Process $Setup -ArgumentList "/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", "/CURRENTUSER" -Wait -PassThru
    if ($p.ExitCode -ne 0) { throw "$Setup exit code $($p.ExitCode)" }
    if ($Before.Count -eq 0 -or (Compare-Object $Before @(Get-NormalApp))) { throw "The beta changed the normal app" }
    $Dir = Join-Path $Programs "WijaiKrub Beta"
    $Menu = Join-Path $env:APPDATA "Microsoft\Windows\Start Menu\Programs"
    foreach ($n in "WijaiKrub", "WijaiKrub Beta") { if (-not (Test-Path (Join-Path $Menu "$n.lnk"))) { throw "Not in the Start menu: $n" } }
    $Names = @(Get-ItemProperty "HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall\*" | Where-Object DisplayName -like "WijaiKrub*" | ForEach-Object DisplayName)
    Write-Host "Installed apps: $($Names -join '; ')"
    if ($Names.Count -ne 2) { throw "Expected the normal app and the beta side by side" }
}
else { foreach ($exe in @($Previous, $Setup) | Where-Object { $_ }) {
    $p = Start-Process $exe -ArgumentList "/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", "/CURRENTUSER", "/DIR=`"$Dir`"" -Wait -PassThru
    if ($p.ExitCode -ne 0) { throw "$exe exit code $($p.ExitCode)" }
    if ($exe -eq $Previous) {
        if (-not (Test-Path (Join-Path $Dir "WijaiKrub.exe"))) { throw "The previous version was not installed" }
        Write-Host "Previous version installed; $((Get-ChildItem $Dir -Filter *.dll).Count) DLL files"
        Set-Content (Join-Path $Dir "app\R\left-over.R") "old"
    }
} }
if (Test-Path (Join-Path $Dir "app\R\left-over.R")) { throw "Files of the previous version are left behind" }
Write-Host "Installed; $((Get-ChildItem $Dir -Filter *.dll).Count) DLL files"
foreach ($f in "THIRD-PARTY-LICENSES.txt", "THIRD-PARTY-NOTICES.md", "LICENSE", "R\COPYING", "app\www\third-party-licences.txt") {
    if (-not (Test-Path (Join-Path $Dir $f))) { throw "Not installed: $f" }
}
if (Test-Path (Join-Path $Dir "coreclr.dll")) { throw ".NET runtime files are still included" }

function Get-AppR { Get-CimInstance Win32_Process | Where-Object { $_.ExecutablePath -like "$Dir\R\*" } }
$app = Start-Process (Join-Path $Dir "WijaiKrub.exe") -PassThru
$url = $null
foreach ($i in 1..60) {
    Start-Sleep 1
    if ($app.HasExited) { throw "WijaiKrub.exe closed with exit code $($app.ExitCode)" }
    $line = Get-AppR | ForEach-Object CommandLine | Select-String "port = (\d+)L" | Select-Object -First 1
    if (-not $line) { continue }
    $url = "http://127.0.0.1:$($line.Matches[0].Groups[1].Value)/"
    try { $r = Invoke-WebRequest $url -UseBasicParsing -TimeoutSec 3; if ($r.StatusCode -eq 200) { break } } catch { $r = $null }
}
if (-not $r) { throw "The app did not answer at $url" }
if ($r.Content -notmatch "WijaiKrub") { throw "Unexpected page content" }
$l = Invoke-WebRequest "${url}third-party-licences.txt" -UseBasicParsing
Write-Host "App answers at $url; licence text $($l.RawContentLength) bytes"

Start-Sleep 8
Add-Type -AssemblyName System.Windows.Forms, System.Drawing
$b = [System.Windows.Forms.Screen]::PrimaryScreen.Bounds
$bmp = New-Object System.Drawing.Bitmap $b.Width, $b.Height
[System.Drawing.Graphics]::FromImage($bmp).CopyFromScreen($b.Location, [System.Drawing.Point]::Empty, $b.Size)
$bmp.Save((Join-Path (Split-Path $Setup) "smoke-test.png"))

$app.Refresh()
Write-Host "Window title: $($app.MainWindowTitle)"
if ($Beside -and $app.MainWindowTitle -notlike "WijaiKrub Beta*") { throw "The window does not say Beta" }
if (-not $app.CloseMainWindow()) { throw "The app has no main window" }
if (-not $app.WaitForExit(15000)) { throw "The app did not close" }
Start-Sleep 2
if (Get-AppR) { throw "R is still running after the app closed" }
Write-Host "WijaiKrub starts, shows its window, and stops R when closed"
