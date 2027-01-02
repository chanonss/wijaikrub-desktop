# Build WijaiKrub Windows x64 installer (requires a .NET SDK, R 4.2+, and Inno Setup 6)
param(
    [string]$Version = "0.2.0-beta.2",
    [string]$RHome = ""
)
$ErrorActionPreference = "Stop"

$Root = (Resolve-Path "$PSScriptRoot\..\..").Path
$Stage = Join-Path $Root "build\windows-stage"
if (Test-Path $Stage) { Remove-Item -Recurse -Force $Stage }
New-Item -ItemType Directory -Path $Stage | Out-Null

Write-Host "==> Publishing Windows WebView2 launcher"
dotnet publish "$Root\windows\WijaiKrubDesktop.csproj" `
    -c Release -o $Stage "-p:Version=$Version"
if ($LASTEXITCODE -ne 0) { throw "dotnet publish failed" }
# Only our program and WebView2 (BSD-3-Clause) may be here: Windows already contains .NET Framework 4.8.
$Allowed = '^(WijaiKrub\.(exe|exe\.config|pdb)|Microsoft\.Web\.WebView2\..+|WebView2Loader\.dll)$'
$Extra = Get-ChildItem -Recurse -File $Stage | Where-Object { $_.Name -notmatch $Allowed }
if ($Extra) { throw "Unexpected files in the launcher output: $($Extra.Name -join ', ')" }

$Icon = if ($Version -like "*-beta.*") { "WijaiKrub-beta.ico" } else { "WijaiKrub.ico" }
Copy-Item "$Root\assets\app-icon\$Icon" "$Stage\WijaiKrub.ico"
Copy-Item "$Root\LICENSE", "$Root\THIRD-PARTY-NOTICES.md", "$Root\USER-AGREEMENT.md" $Stage

Write-Host "==> Copying R Shiny app & local R-library"
$AppDest = Join-Path $Stage "app"
New-Item -ItemType Directory -Path $AppDest | Out-Null
Copy-Item "$Root\app\app.R", "$Root\app\DESCRIPTION", "$Root\app\run-local.R" $AppDest
Copy-Item -Recurse "$Root\app\R", "$Root\app\www" $AppDest
if (Test-Path "$Root\app\.local\R-library") {
    New-Item -ItemType Directory -Path "$AppDest\.local" | Out-Null
    Copy-Item -Recurse "$Root\app\.local\R-library" "$AppDest\.local\R-library"
}

Write-Host "==> Collecting licences of every bundled package"
$Rscript = if ($RHome) { Join-Path $RHome "bin\Rscript.exe" } else { "Rscript" }
Push-Location $Root
& $Rscript packaging\third-party-licences.R "$AppDest\.local\R-library" "$Stage\THIRD-PARTY-LICENSES.txt" windows
$LicenceExit = $LASTEXITCODE
Pop-Location
if ($LicenceExit -ne 0) { throw "third-party-licences.R failed" }
Copy-Item "$Stage\THIRD-PARTY-LICENSES.txt" "$AppDest\www\third-party-licences.txt"

if ($RHome -and (Test-Path $RHome)) {
    Write-Host "==> Bundling portable R runtime from $RHome"
    Copy-Item -Recurse $RHome (Join-Path $Stage "R")
}

Write-Host "==> Compiling Inno Setup installer"
New-Item -ItemType Directory -Force -Path "$Root\dist" | Out-Null
$Iscc = (Get-Command iscc -ErrorAction SilentlyContinue)?.Source
if (-not $Iscc) { $Iscc = "C:\Program Files (x86)\Inno Setup 6\ISCC.exe" }
& $Iscc "/DMyAppVersion=$Version" "$Root\packaging\windows\wijaikrub.iss"
if ($LASTEXITCODE -ne 0) { throw "Inno Setup failed" }
Write-Host "==> Done: $Root\dist\WijaiKrub-$Version-windows-x64-setup.exe"
