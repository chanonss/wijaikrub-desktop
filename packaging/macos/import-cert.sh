#!/usr/bin/env bash
# CI helper: import Apple Developer ID Application .p12 into a temporary keychain.
#
# Required env for signing:
#   APPLE_CERTIFICATE          (base64-encoded .p12)
#   APPLE_CERTIFICATE_PASSWORD (.p12 export password)
#
# If APPLE_CERTIFICATE is unset, exits 0 and local-app.sh falls back to ad-hoc signing.
set -euo pipefail
umask 077

if [[ -z "${APPLE_CERTIFICATE:-}" ]]; then
  echo "::warning::APPLE_CERTIFICATE is not set — macOS build will use ad-hoc signing (not notarized)"
  exit 0
fi

TMP_BASE="${RUNNER_TEMP:-${TMPDIR:-/tmp}}"
TMP_DIR="$(mktemp -d "$TMP_BASE/wijaikrub-cert.XXXXXX")"
chmod 0700 "$TMP_DIR"
KEYCHAIN="$TMP_DIR/wijaikrub-signing.keychain-db"
CERT="$TMP_DIR/wijaikrub-signing.p12"
KC_PASS="${KEYCHAIN_PASSWORD:-$(openssl rand -hex 24)}"

trap 'rm -f "${CERT:-}"' EXIT
printf '%s' "$APPLE_CERTIFICATE" | base64 --decode > "$CERT"
security create-keychain -p "$KC_PASS" "$KEYCHAIN"
security set-keychain-settings -lut 21600 "$KEYCHAIN"
security unlock-keychain -p "$KC_PASS" "$KEYCHAIN"
security import "$CERT" -P "${APPLE_CERTIFICATE_PASSWORD:-}" \
  -T /usr/bin/codesign -T /usr/bin/security -t cert -f pkcs12 -k "$KEYCHAIN"
rm -f "$CERT"
security set-key-partition-list -S apple-tool:,apple:,codesign: -s -k "$KC_PASS" "$KEYCHAIN" >/dev/null
# shellcheck disable=SC2046
security list-keychains -d user -s "$KEYCHAIN" $(security list-keychains -d user | tr -d '"')

IDENTITY="$(security find-identity -v -p codesigning "$KEYCHAIN" | awk '/Developer ID Application/ { print $2; exit }')"
if [[ -z "$IDENTITY" ]]; then
  security find-identity -v -p codesigning "$KEYCHAIN" >&2
  echo "error: no 'Developer ID Application' identity found in APPLE_CERTIFICATE" >&2
  exit 1
fi
echo "Imported Apple Developer ID identity: $IDENTITY"
if [[ -n "${GITHUB_ENV:-}" ]]; then
  {
    echo "MACOS_SIGN_IDENTITY=$IDENTITY"
    echo "MACOS_KEYCHAIN=$KEYCHAIN"
  } >> "$GITHUB_ENV"
fi
