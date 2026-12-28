# Build WijaiKrub Windows x64 installer (requires .NET 8 SDK, R 4.2+, and Inno Setup 6)
param(
    [string]$Version = "0.1.0",
    [string]$RHome = ""
)
$ErrorActionPreference = "Stop"

$Root = (Resolve-Path "$PSScriptRoot\..\..").Path
$Stage = Join-Path $Root "build\windows-stage"
if (Test-Path $Stage) { Remove-Item -Recurse -Force $Stage }
New-Item -ItemType Directory -Path $Stage | Out-Null

Write-Host "==> Publishing Windows WebView2 launcher"
dotnet publish "$Root\windows\WijaiKrubDesktop.csproj" `
    -c Release -r win-x64 --self-contained true `
    -p:PublishSingleFile=false `
    -o $Stage

Copy-Item "$Root\assets\app-icon\WijaiKrub.ico" "$Stage\WijaiKrub.ico"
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

if ($RHome -and (Test-Path $RHome)) {
    Write-Host "==> Bundling portable R runtime from $RHome"
    Copy-Item -Recurse $RHome (Join-Path $Stage "R")
}

Write-Host "==> Compiling Inno Setup installer"
New-Item -ItemType Directory -Force -Path "$Root\dist" | Out-Null
$Iscc = (Get-Command iscc -ErrorAction SilentlyContinue)?.Source
if (-not $Iscc) { $Iscc = "C:\Program Files (x86)\Inno Setup 6\ISCC.exe" }
& $Iscc "/DMyAppVersion=$Version" "$Root\packaging\windows\wijaikrub.iss"
Write-Host "==> Done: $Root\dist\WijaiKrub-$Version-windows-x64-setup.exe"
