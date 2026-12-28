#!/usr/bin/env bash
# Build and assemble a double-clickable WijaiKrub.app on macOS.
#
#   packaging/macos/local-app.sh [DEST]
#
# DEST defaults to /Users/chanon/dev/KrubOffice/wijaikrub-desktop/build/WijaiKrub.app
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
APP="${1:-$ROOT/build/WijaiKrub.app}"
BIN="$ROOT/build/WijaiKrub"

mkdir -p "$ROOT/build" /tmp/swift-module-cache

echo "==> compiling WijaiKrub macOS launcher"
swiftc -O -module-cache-path /tmp/swift-module-cache \
  -framework Cocoa -framework WebKit \
  "$ROOT/macos/WijaiKrubDesktop.swift" \
  -o "$BIN"

echo "==> assembling $APP"
rm -rf "$APP"
mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Resources/app"
cp "$BIN" "$APP/Contents/MacOS/WijaiKrub"
cp "$ROOT/assets/app-icon/WijaiKrub.icns" "$APP/Contents/Resources/WijaiKrub.icns"
cp "$ROOT/packaging/macos/Info.plist" "$APP/Contents/Info.plist"
cp "$ROOT/LICENSE" "$ROOT/THIRD-PARTY-NOTICES.md" "$ROOT/USER-AGREEMENT.md" "$APP/Contents/Resources/"
plutil -lint "$APP/Contents/Info.plist"

# Copy R Shiny application + local R package library into Resources/app
cp "$ROOT/app/app.R" "$ROOT/app/DESCRIPTION" "$ROOT/app/run-local.R" "$APP/Contents/Resources/app/"
cp -R "$ROOT/app/R" "$ROOT/app/www" "$APP/Contents/Resources/app/"
if [ -d "$ROOT/app/.local/R-library" ]; then
  mkdir -p "$APP/Contents/Resources/app/.local"
  cp -R "$ROOT/app/.local/R-library" "$APP/Contents/Resources/app/.local/R-library"
fi

# Localized display name (WijaiKrub in English, วิจัยครับ in Thai)
mkdir -p "$APP/Contents/Resources/en.lproj" "$APP/Contents/Resources/th.lproj"
printf '"CFBundleDisplayName" = "WijaiKrub";\n"CFBundleName" = "WijaiKrub";\n' > "$APP/Contents/Resources/en.lproj/InfoPlist.strings"
printf '"CFBundleDisplayName" = "วิจัยครับ";\n"CFBundleName" = "วิจัยครับ";\n' > "$APP/Contents/Resources/th.lproj/InfoPlist.strings"
plutil -lint "$APP/Contents/Resources/en.lproj/InfoPlist.strings" "$APP/Contents/Resources/th.lproj/InfoPlist.strings"
printf 'APPL????' > "$APP/Contents/PkgInfo"

xattr -cr "$APP"
codesign --force --sign - --timestamp=none "$APP/Contents/MacOS/WijaiKrub"
codesign --force --sign - --timestamp=none "$APP"
codesign --verify --strict --verbose=2 "$APP"

echo "==> done: $APP"
