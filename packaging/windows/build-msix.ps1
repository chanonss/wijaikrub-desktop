# Builds the unsigned Microsoft Store package from build\windows-stage (run build-installer.ps1 first).
# The Store signs it. The identity comes from Partner Center > Product identity; the defaults are placeholders
# that the Store rejects.
param(
    [Parameter(Mandatory)][string]$Version,
    [string]$IdentityName = "KrubOffice.WijaiKrub",
    [string]$Publisher = "CN=00000000-0000-0000-0000-000000000000",
    [string]$PublisherDisplayName = "KrubOffice",
    [string]$DisplayName = "WijaiKrub"
)
$ErrorActionPreference = "Stop"
$Root = (Resolve-Path "$PSScriptRoot\..\..").Path
$Stage = Join-Path $Root "build\windows-stage"
$Package = Join-Path $Root "build\msix-stage"
$Pri = Join-Path $Root "build\msix-resources"
if (-not (Test-Path "$Stage\WijaiKrub.exe")) { throw "Run build-installer.ps1 first" }
foreach ($d in $Package, $Pri) { if (Test-Path $d) { Remove-Item -Recurse -Force $d } }
New-Item -ItemType Directory -Force -Path "$Pri\Assets", "$Root\dist" | Out-Null

$Sdk = Get-ChildItem "${env:ProgramFiles(x86)}\Windows Kits\10\bin\10.*\x64\makeappx.exe" |
    Sort-Object { [version]$_.Directory.Parent.Name } | Select-Object -Last 1
if (-not $Sdk) { throw "Windows SDK not found" }
$Sdk = $Sdk.DirectoryName

# The Store does not accept 0 as the first number and keeps the last one: 0.1.1 becomes 1.1.1.0, 1.0.0 becomes 2.0.0.0.
$v = [version]$Version
$StoreVersion = "$($v.Major + 1).$($v.Minor).$($v.Build).0"

Write-Host "==> Manifest $IdentityName $StoreVersion"
$xml = [IO.File]::ReadAllText("$PSScriptRoot\store\AppxManifest.xml")
$values = @{ IdentityName = $IdentityName; Publisher = $Publisher; Version = $StoreVersion
    PublisherDisplayName = $PublisherDisplayName; DisplayName = $DisplayName }
foreach ($k in $values.Keys) { $xml = $xml.Replace("{$k}", [Security.SecurityElement]::Escape($values[$k])) }
[IO.File]::WriteAllText("$Pri\AppxManifest.xml", $xml)

Write-Host "==> Icons"
Add-Type -AssemblyName System.Drawing
$icon = [Drawing.Image]::FromFile("$Root\assets\app-icon\wijaikrub-1024.png")
function Save-Icon([string]$Name, [int]$Size, [double]$Scale = 1) {
    $bmp = New-Object Drawing.Bitmap $Size, $Size
    $g = [Drawing.Graphics]::FromImage($bmp)
    $g.InterpolationMode = "HighQualityBicubic"; $g.PixelOffsetMode = "HighQuality"; $g.CompositingQuality = "HighQuality"
    $w = [int]($Size * $Scale); $o = [int](($Size - $w) / 2)
    $g.DrawImage($icon, $o, $o, $w, $w)
    $g.Dispose(); $bmp.Save("$Pri\Assets\$Name.png", [Drawing.Imaging.ImageFormat]::Png); $bmp.Dispose()
}
foreach ($s in 100, 125, 150, 200, 400) {
    Save-Icon "StoreLogo.scale-$s" ([math]::Ceiling(50 * $s / 100))
    Save-Icon "Square44x44Logo.scale-$s" ([math]::Ceiling(44 * $s / 100))
    Save-Icon "Square150x150Logo.scale-$s" ([math]::Ceiling(150 * $s / 100)) 0.67
}
foreach ($s in 16, 24, 32, 48, 256) {
    Save-Icon "Square44x44Logo.targetsize-$s" $s
    Save-Icon "Square44x44Logo.targetsize-${s}_altform-unplated" $s
    Save-Icon "Square44x44Logo.targetsize-${s}_altform-lightunplated" $s
}
$icon.Dispose()
$cf = Join-Path $Root "build\priconfig.xml"
& "$Sdk\makepri.exe" createconfig /cf $cf /dq th-TH /pv 10.0.0 /o
if ($LASTEXITCODE) { throw "makepri createconfig failed" }
# One resources.pri with every icon size, instead of a separate package per scale
$c = [xml](Get-Content $cf); $p = $c.resources.SelectSingleNode("packaging"); if ($p) { [void]$c.resources.RemoveChild($p) }; $c.Save($cf)
& "$Sdk\makepri.exe" new /pr $Pri /cf $cf /mn "$Pri\AppxManifest.xml" /of "$Pri\resources.pri" /o
if ($LASTEXITCODE) { throw "makepri new failed" }

Write-Host "==> Package"
robocopy $Stage $Package /E /XF *.pdb /NFL /NDL /NJH /NP | Out-Null
if ($LASTEXITCODE -ge 8) { throw "robocopy failed" }
Copy-Item -Recurse -Force "$Pri\*" $Package
$Out = Join-Path $Root "dist\WijaiKrub-$Version-store-x64.msix"
& "$Sdk\makeappx.exe" pack /o /d $Package /p $Out | Select-Object -Last 5
if ($LASTEXITCODE) { throw "makeappx failed" }
Write-Host "==> Done: $Out ($([math]::Round((Get-Item $Out).Length / 1MB)) MB)"
$global:LASTEXITCODE = 0
