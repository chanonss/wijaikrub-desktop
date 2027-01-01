#!/usr/bin/env bash
# Build WijaiKrub.app and package a drag-to-Applications macOS .dmg installer.
#
#   packaging/macos/package-dmg.sh [OUT_DMG]
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
VERSION="$(awk -F': *' '/^Version:/{print $2; exit}' "$ROOT/app/DESCRIPTION" | tr -d '\r')"
ARCH="$(uname -m)"
OUT_DMG="${1:-$ROOT/dist/WijaiKrub-${VERSION}-macos-${ARCH}.dmg}"
NAME="WijaiKrub"
[[ "$VERSION" != *-beta.* ]] || NAME="WijaiKrub Beta"
APP="$ROOT/build/$NAME.app"

mkdir -p "$(dirname "$OUT_DMG")"
"$ROOT/packaging/macos/local-app.sh" "$APP"

STAGE="$(mktemp -d /tmp/wijaikrub-dmg-XXXXXX)"
trap 'rm -rf "$STAGE"' EXIT

cp -R "$APP" "$STAGE/$NAME.app"
ln -s /Applications "$STAGE/Applications"

rm -f "$OUT_DMG"
echo "==> creating $OUT_DMG"
hdiutil create \
  -volname "WijaiKrub ${VERSION}" \
  -srcfolder "$STAGE" \
  -ov \
  -format UDZO \
  "$OUT_DMG"

if [[ -n "${MACOS_SIGN_IDENTITY:-}" ]]; then
  echo "==> signing $OUT_DMG with Developer ID ($MACOS_SIGN_IDENTITY)"
  codesign --force --sign "$MACOS_SIGN_IDENTITY" --timestamp "$OUT_DMG"
  codesign --verify --verbose=2 "$OUT_DMG"
fi

if [[ -n "${MACOS_SIGN_IDENTITY:-}" && -n "${APPLE_ID:-}" && -n "${APPLE_TEAM_ID:-}" && -n "${APPLE_APP_SPECIFIC_PASSWORD:-}" ]]; then
  echo "==> submitting $OUT_DMG for Apple notarization"
  AUTH=(--apple-id "$APPLE_ID" --team-id "$APPLE_TEAM_ID" --password "$APPLE_APP_SPECIFIC_PASSWORD")
  # notarytool exits 0 even when Apple answers "Invalid", so check the status and print Apple's reasons.
  RESULT="$(xcrun notarytool submit "$OUT_DMG" "${AUTH[@]}" --wait --timeout 1h --output-format json)" || true
  echo "$RESULT"
  STATUS="$(printf '%s' "$RESULT" | plutil -extract status raw -o - - 2>/dev/null || true)"
  if [[ "$STATUS" != "Accepted" ]]; then
    ID="$(printf '%s' "$RESULT" | plutil -extract id raw -o - - 2>/dev/null || true)"
    [[ -z "$ID" ]] || xcrun notarytool log "$ID" "${AUTH[@]}" || true
    echo "error: Apple notarization failed (status: ${STATUS:-unknown})" >&2
    exit 1
  fi
  echo "==> stapling notarization ticket to $OUT_DMG"
  xcrun stapler staple "$OUT_DMG"
  xcrun stapler validate "$OUT_DMG"
fi

ls -lh "$OUT_DMG"
echo "==> done: $OUT_DMG"
