#!/usr/bin/env bash
# Build WijaiKrub.app and package a drag-to-Applications macOS .dmg installer.
#
#   packaging/macos/package-dmg.sh [OUT_DMG]
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
VERSION="$(awk -F': *' '/^Version:/{print $2; exit}' "$ROOT/app/DESCRIPTION" | tr -d '\r')"
ARCH="$(uname -m)"
OUT_DMG="${1:-$ROOT/dist/WijaiKrub-${VERSION}-macos-${ARCH}.dmg}"
APP="$ROOT/build/WijaiKrub.app"

mkdir -p "$(dirname "$OUT_DMG")"
"$ROOT/packaging/macos/local-app.sh" "$APP"

STAGE="$(mktemp -d /tmp/wijaikrub-dmg-XXXXXX)"
trap 'rm -rf "$STAGE"' EXIT

cp -R "$APP" "$STAGE/WijaiKrub.app"
ln -s /Applications "$STAGE/Applications"

rm -f "$OUT_DMG"
echo "==> creating $OUT_DMG"
hdiutil create \
  -volname "WijaiKrub ${VERSION}" \
  -srcfolder "$STAGE" \
  -ov \
  -format UDZO \
  "$OUT_DMG"

ls -lh "$OUT_DMG"
echo "==> done: $OUT_DMG"
