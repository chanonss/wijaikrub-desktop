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

# A beta version (0.2.0-beta.1) is a separate app, so it can be installed beside the normal one.
VERSION="$(awk -F': *' '/^Version:/{print $2; exit}' "$ROOT/app/DESCRIPTION" | tr -d '\r')"
NAME="WijaiKrub"; THAI_NAME="วิจัยครับ"; ICON="WijaiKrub"; BUNDLE_ID="app.kruboffice.wijaikrub"
if [[ "$VERSION" == *-beta.* ]]; then
  NAME="WijaiKrub Beta"; THAI_NAME="วิจัยครับ Beta"; ICON="WijaiKrub-beta"; BUNDLE_ID="app.kruboffice.wijaikrub.beta"
fi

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
cp "$ROOT/assets/app-icon/$ICON.icns" "$APP/Contents/Resources/WijaiKrub.icns"
cp "$ROOT/packaging/macos/Info.plist" "$APP/Contents/Info.plist"
PLIST="$APP/Contents/Info.plist"
plutil -replace CFBundleDisplayName -string "$NAME" "$PLIST"
plutil -replace CFBundleName -string "$NAME" "$PLIST"
plutil -replace CFBundleIdentifier -string "$BUNDLE_ID" "$PLIST"
# macOS accepts only numbers in the short version, and "0.2.0b1" in the build version.
plutil -replace CFBundleShortVersionString -string "${VERSION%%-*}" "$PLIST"
plutil -replace CFBundleVersion -string "${VERSION/-beta./b}" "$PLIST"
cp "$ROOT/LICENSE" "$ROOT/THIRD-PARTY-NOTICES.md" "$ROOT/USER-AGREEMENT.md" "$APP/Contents/Resources/"
plutil -lint "$APP/Contents/Info.plist"

# Copy R Shiny application + local R package library into Resources/app
cp "$ROOT/app/app.R" "$ROOT/app/DESCRIPTION" "$ROOT/app/run-local.R" "$APP/Contents/Resources/app/"
cp -R "$ROOT/app/R" "$ROOT/app/www" "$APP/Contents/Resources/app/"
if [ -d "$ROOT/app/.local/R-library" ]; then
  mkdir -p "$APP/Contents/Resources/app/.local"
  cp -R "$ROOT/app/.local/R-library" "$APP/Contents/Resources/app/.local/R-library"
fi

# Licences of every bundled package, for the app folder and the About page
(cd "$ROOT" && Rscript packaging/third-party-licences.R "$APP/Contents/Resources/app/.local/R-library" \
  "$APP/Contents/Resources/THIRD-PARTY-LICENSES.txt" macos)
cp "$APP/Contents/Resources/THIRD-PARTY-LICENSES.txt" "$APP/Contents/Resources/app/www/third-party-licences.txt"

# Localized display name (WijaiKrub in English, วิจัยครับ in Thai)
mkdir -p "$APP/Contents/Resources/en.lproj" "$APP/Contents/Resources/th.lproj"
printf '"CFBundleDisplayName" = "%s";\n"CFBundleName" = "%s";\n' "$NAME" "$NAME" > "$APP/Contents/Resources/en.lproj/InfoPlist.strings"
printf '"CFBundleDisplayName" = "%s";\n"CFBundleName" = "%s";\n' "$THAI_NAME" "$THAI_NAME" > "$APP/Contents/Resources/th.lproj/InfoPlist.strings"
plutil -lint "$APP/Contents/Resources/en.lproj/InfoPlist.strings" "$APP/Contents/Resources/th.lproj/InfoPlist.strings"
printf 'APPL????' > "$APP/Contents/PkgInfo"

xattr -cr "$APP"

SIGN_ID="${MACOS_SIGN_IDENTITY:--}"
ENTITLEMENTS="$ROOT/packaging/macos/entitlements.plist"
if [[ "$SIGN_ID" == "-" ]]; then
  codesign --force --sign - --timestamp=none "$APP/Contents/MacOS/WijaiKrub"
  codesign --force --sign - --timestamp=none "$APP"
else
  echo "==> signing bundled R libraries and helper programs with Developer ID ($SIGN_ID)"
  # Detect Mach-O by content, not extension: packages also ship bare executables (zip/bin/cmdzip),
  # and Apple rejects the whole app if any one of them is unsigned.
  find "$APP/Contents/Resources/app/.local/R-library" -type f -print0 \
    | xargs -0 -n 200 file -N -F '|' \
    | awk -F'|' '/Mach-O/ && $1 !~ /\(for architecture/ { print $1 }' \
    | while IFS= read -r lib; do
        codesign --force --sign "$SIGN_ID" --timestamp --options runtime "$lib"
      done
  codesign --force --sign "$SIGN_ID" --timestamp --options runtime --entitlements "$ENTITLEMENTS" "$APP/Contents/MacOS/WijaiKrub"
  codesign --force --sign "$SIGN_ID" --timestamp --options runtime --entitlements "$ENTITLEMENTS" "$APP"
fi
codesign --verify --strict --verbose=2 "$APP"

echo "==> done: $APP"
