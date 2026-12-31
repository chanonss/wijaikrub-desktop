# Signs a copy of the Store package with a throw-away certificate, installs it, starts WijaiKrub from its Start menu entry,
# runs every analysis and export inside the package, and uninstalls it. For a disposable machine: trusts the certificate.
param([Parameter(Mandatory)][string]$Package, [switch]$Certify)
$ErrorActionPreference = "Stop"
$Root = (Resolve-Path "$PSScriptRoot\..\..").Path
$Work = Join-Path $env:RUNNER_TEMP "msix-test"
New-Item -ItemType Directory -Force $Work | Out-Null
$Dist = Join-Path $Root "dist"
$SignTool = Get-ChildItem "${env:ProgramFiles(x86)}\Windows Kits\10\bin\10.*\x64\signtool.exe" |
    Sort-Object { [version]$_.Directory.Parent.Name } | Select-Object -Last 1

Add-Type -AssemblyName System.IO.Compression.FileSystem
$zip = [IO.Compression.ZipFile]::OpenRead($Package)
$reader = New-Object IO.StreamReader $zip.GetEntry("AppxManifest.xml").Open()
$identity = ([xml]$reader.ReadToEnd()).Package.Identity
$reader.Dispose(); $zip.Dispose()

$Signed = Join-Path $Work "WijaiKrub-test.msix"
Copy-Item $Package $Signed
$cert = New-SelfSignedCertificate -Type Custom -Subject $identity.Publisher -KeyUsage DigitalSignature -CertStoreLocation Cert:\CurrentUser\My `
    -TextExtension @("2.5.29.37={text}1.3.6.1.5.5.7.3.3", "2.5.29.19={text}")
Export-Certificate -Cert $cert -FilePath "$Work\test.cer" | Out-Null
Import-Certificate "$Work\test.cer" -CertStoreLocation Cert:\LocalMachine\TrustedPeople | Out-Null
Import-Certificate "$Work\test.cer" -CertStoreLocation Cert:\LocalMachine\Root | Out-Null
& $SignTool.FullName sign /fd SHA256 /sha1 $cert.Thumbprint $Signed
if ($LASTEXITCODE) { throw "signtool failed" }

$key = "HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\AppModelUnlock"
if (-not (Test-Path $key)) { New-Item $key -Force | Out-Null }
Set-ItemProperty $key AllowDevelopmentWithoutDevLicense 1 -Type DWord
Add-AppxPackage $Signed
$pkg = Get-AppxPackage $identity.Name
if (-not $pkg) { throw "The package was not installed" }
$Dir = $pkg.InstallLocation
Write-Host "Installed $($pkg.PackageFullName) in $Dir"
Write-Host "Package family name: $($pkg.PackageFamilyName)"

function Get-Ours([string]$Path) { Get-CimInstance Win32_Process | Where-Object { $_.ExecutablePath -like $Path } }
Start-Process "shell:AppsFolder\$($pkg.PackageFamilyName)!WijaiKrub"
$r = $null
foreach ($i in 1..90) {
    Start-Sleep 1
    $line = Get-Ours "$Dir\R\*" | ForEach-Object CommandLine | Select-String "port = (\d+)L" | Select-Object -First 1
    if (-not $line) { continue }
    $url = "http://127.0.0.1:$($line.Matches[0].Groups[1].Value)/"
    try { $r = Invoke-WebRequest $url -UseBasicParsing -TimeoutSec 3; if ($r.StatusCode -eq 200) { break } } catch { $r = $null }
}
if (-not $r) { throw "The app did not answer" }
if ($r.Content -notmatch "WijaiKrub") { throw "Unexpected page content" }
Write-Host "App answers at $url after about $i s"

Start-Sleep 8
Add-Type -AssemblyName System.Windows.Forms, System.Drawing
$b = [System.Windows.Forms.Screen]::PrimaryScreen.Bounds
$bmp = New-Object System.Drawing.Bitmap $b.Width, $b.Height
[System.Drawing.Graphics]::FromImage($bmp).CopyFromScreen($b.Location, [System.Drawing.Point]::Empty, $b.Size)
$bmp.Save((Join-Path $Dist "msix-test.png"))

$app = Get-Process -Id (Get-Ours "$Dir\WijaiKrub.exe" | Select-Object -First 1).ProcessId
if (-not $app.CloseMainWindow()) { throw "The app has no main window" }
if (-not $app.WaitForExit(15000)) { throw "The app did not close" }
Start-Sleep 2
if (Get-Ours "$Dir\R\*") { throw "R is still running after the app closed" }
Write-Host "WijaiKrub starts from the Start menu entry, shows its window, and stops R when closed"

# Every analysis, export and file round trip, by the installed R, in the installed (read-only) app folder, as part of the package
New-Item -ItemType Junction -Path "$Work\app" -Target "$Dir\app" | Out-Null
Copy-Item -Recurse "$Root\tests" "$Work\tests"
@"
@cd /d "$Work\app"
@echo x> msix-write-test.txt
@if exist msix-write-test.txt (echo writable> "$Work\writable.txt")
@"$Dir\R\bin\x64\Rscript.exe" --vanilla ..\tests\encoding.R "$Work\results" > "$Work\analyses.log" 2>&1
@(echo exit %ERRORLEVEL%)> "$Work\exit.txt"
"@ | Set-Content -Encoding ascii "$Work\run.cmd"
if (-not (Test-Path "$Dir\R\bin\x64\Rscript.exe")) { (Get-Content "$Work\run.cmd") -replace 'bin\\x64\\', 'bin\' | Set-Content -Encoding ascii "$Work\run.cmd" }
Invoke-CommandInDesktopPackage -PackageFamilyName $pkg.PackageFamilyName -AppId WijaiKrub -Command "$env:SystemRoot\System32\cmd.exe" -Args "/c `"$Work\run.cmd`"" -PreventBreakaway
foreach ($i in 1..600) { if (Test-Path "$Work\exit.txt") { break }; Start-Sleep 1 }
Start-Sleep 1
if (Test-Path "$Work\analyses.log") { Get-Content "$Work\analyses.log" -Tail 30 }
if (-not (Test-Path "$Work\exit.txt")) { throw "The analyses did not finish" }
if ("$(Get-Content "$Work\exit.txt")".Trim() -ne "exit 0") { throw "The analyses failed inside the package" }
Write-Host "Analyses and exports work inside the package: $((Get-ChildItem $Work\results).Count) result files; app folder writable: $(Test-Path "$Work\writable.txt")"

[IO.Directory]::Delete("$Work\app")   # the junction only
Remove-AppxPackage $pkg.PackageFullName
if (Get-AppxPackage $identity.Name) { throw "The package was not uninstalled" }
Write-Host "Uninstalled"

if ($Certify) {
    $appcert = "${env:ProgramFiles(x86)}\Windows Kits\10\App Certification Kit\appcert.exe"
    & $appcert reset | Out-Null
    & $appcert test -appxpackagepath $Signed -reportoutputpath "$Dist\certification.xml"
    if (-not (Test-Path "$Dist\certification.xml")) { throw "No certification report" }
    $report = [xml](Get-Content "$Dist\certification.xml")
    Write-Host "Windows App Certification Kit: $($report.REPORT.OVERALL_RESULT)"
    foreach ($t in $report.SelectNodes("//TEST")) {
        $res = "$($t.RESULT.InnerText)".Trim()
        if ($res -ne "PASS") { Write-Host "  [$res] $($t.NAME) (optional: $($t.OPTIONAL))"; $t.SelectNodes(".//MESSAGE") | Select-Object -First 8 | ForEach-Object { Write-Host "      $($_.TEXT)" } }
    }
}
