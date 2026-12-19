#!/usr/bin/env bash
# Assembles "R8 Quick Look.app" under target/macos/: the host app, its icon,
# and the Quick Look extension in Contents/PlugIns/, each signed. The identity
# is the first argument, else $R8_SIGN_ID, else ad hoc ("-").
# Usage: scripts/make-app.sh [identity]
# spec: R8/quicklook#where-the-code-lives-and-its-build
set -euo pipefail

cd "$(dirname "$0")/.."
OUT="$(cd .. && pwd)/target/macos"
APP="$OUT/R8 Quick Look.app"
APPEX="$APP/Contents/PlugIns/R8Preview.appex"
SIGN_ID="${1:-${R8_SIGN_ID:--}}"
TARGET="$(uname -m)-apple-macos14.0"
mkdir -p "$OUT"

echo "==> Spike page and sample files"
Rscript scripts/spike-page.R "$OUT/spike"

echo "==> Icon"
scripts/make-icons.sh "$OUT" >/dev/null

echo "==> Assembling $APP"
rm -rf "$APP"
mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Resources" \
    "$APPEX/Contents/MacOS" "$APPEX/Contents/Resources"
cp App/Info.plist "$APP/Contents/Info.plist"
cp "$OUT/AppIcon.icns" "$APP/Contents/Resources/AppIcon.icns"
cp "$OUT/assets/Assets.car" "$APP/Contents/Resources/Assets.car"
cp Preview/Info.plist "$APPEX/Contents/Info.plist"
cp "$OUT/spike/page.html" "$APPEX/Contents/Resources/page.html"

echo "==> Compiling the app"
swiftc -O -swift-version 5 -target "$TARGET" -module-name R8QuickLook \
    App/main.swift -o "$APP/Contents/MacOS/R8QuickLook"

echo "==> Compiling the extension"
swiftc -O -swift-version 5 -target "$TARGET" -module-name R8Preview \
    -application-extension -parse-as-library \
    Preview/PreviewProvider.swift \
    -framework QuickLookUI -framework UniformTypeIdentifiers \
    -Xlinker -e -Xlinker _NSExtensionMain \
    -o "$APPEX/Contents/MacOS/R8Preview"

echo "==> Signing with identity: $SIGN_ID"
codesign --force --timestamp=none --sign "$SIGN_ID" \
    --entitlements Preview/Preview.entitlements "$APPEX"
codesign --force --timestamp=none --sign "$SIGN_ID" "$APP"
codesign --verify --deep --strict "$APP"
echo "$APP"
