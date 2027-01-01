#!/usr/bin/env bash
# Installs the app from the finished .dmg, starts it, and checks that R serves the app.
#
#   packaging/macos/smoke-test.sh FILE.dmg
set -euo pipefail

DMG="$1"
MOUNT="$(mktemp -d)"
hdiutil attach "$DMG" -nobrowse -readonly -mountpoint "$MOUNT" >/dev/null
SOURCE="$(find "$MOUNT" -maxdepth 1 -name '*.app' -print -quit)"
NAME="$(basename "$SOURCE" .app)"
APP="/Applications/$NAME.app"
cp -R "$SOURCE" "$APP"
hdiutil detach "$MOUNT" >/dev/null

read_plist() { plutil -extract "$1" raw -o - "$APP/Contents/Info.plist"; }
echo "$NAME: $(read_plist CFBundleIdentifier), $(read_plist CFBundleShortVersionString) ($(read_plist CFBundleVersion))"
codesign --verify --deep --strict "$APP"
spctl --assess --type execute --verbose=2 "$APP"   # Gatekeeper: signed and notarized

open "$APP"
URL=""
for _ in $(seq 60); do
  sleep 1
  PORT="$(ps -axo command= | sed -nE 's/.*shiny\.port = ([0-9]+)L.*/\1/p' | head -n 1 || true)"
  [[ -n "$PORT" ]] || PORT="$(lsof -nP -iTCP -sTCP:LISTEN 2>/dev/null | awk '$1 == "R" { sub(/.*:/, "", $9); print $9; exit }' || true)"
  [[ -n "$PORT" ]] || continue
  if curl -fsS --max-time 3 "http://127.0.0.1:$PORT/" -o /tmp/wijaikrub-page.html 2>/dev/null; then URL="http://127.0.0.1:$PORT/"; break; fi
done
[[ -n "$URL" ]] || { echo "error: the app did not answer" >&2; exit 1; }
grep -q "WijaiKrub" /tmp/wijaikrub-page.html
echo "App answers at $URL"

sleep 8
screencapture -x "$(dirname "$DMG")/smoke-test.png" || true
pkill -TERM -x WijaiKrub 2>/dev/null || true
echo "$NAME starts and serves the app"
