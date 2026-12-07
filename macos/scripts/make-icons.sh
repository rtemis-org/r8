#!/usr/bin/env bash
# Draws the app's icon from Icons/r8.svg: the logo on a light rounded square of
# the macOS icon grid (824 of 1024 points, corner radius 185), written as an
# iconset of every size and compiled by iconutil to AppIcon.icns.
# Usage: scripts/make-icons.sh <out-dir>
# spec: R8/quicklook#the-icon
set -euo pipefail

cd "$(dirname "$0")/.."
OUT="${1:?usage: make-icons.sh <out-dir>}"
WORK="$OUT/icon-work"
rm -rf "$WORK"
mkdir -p "$WORK/AppIcon.iconset"

# The logo, 600 pixels wide, in the ink of R8's favicon.
sed 's/fill:#000000/fill:#181818/' Icons/r8.svg > "$WORK/logo.svg"
rsvg-convert --width 600 --keep-aspect-ratio "$WORK/logo.svg" -o "$WORK/logo.png"

# The rounded square with a soft shadow, and the logo centered on it.
magick -size 1024x1024 xc:none \
    -fill 'rgba(0,0,0,0.28)' -draw "roundrectangle 100,112 924,936 185,185" -blur 0x14 \
    -fill '#FAFAFA' -stroke '#D9D9D9' -strokewidth 2 \
    -draw "roundrectangle 100,100 924,924 185,185" \
    "$WORK/logo.png" -gravity center -composite \
    "$WORK/icon-1024.png"

for s in 16 32 128 256 512; do
    magick "$WORK/icon-1024.png" -resize "${s}x${s}" "$WORK/AppIcon.iconset/icon_${s}x${s}.png"
    d=$((s * 2))
    magick "$WORK/icon-1024.png" -resize "${d}x${d}" "$WORK/AppIcon.iconset/icon_${s}x${s}@2x.png"
done
iconutil -c icns "$WORK/AppIcon.iconset" -o "$OUT/AppIcon.icns"

# The same sizes as an asset catalog, which actool compiles to Assets.car: the
# app's icon, which CFBundleIconName names.
SET="$WORK/Assets.xcassets/AppIcon.appiconset"
mkdir -p "$SET"
printf '{"info":{"version":1,"author":"xcode"}}' > "$WORK/Assets.xcassets/Contents.json"
{
    printf '{"images":['
    sep=""
    for s in 16 32 128 256 512; do
        for scale in 1 2; do
            f="icon_${s}x${s}"; [[ $scale == 2 ]] && f="${f}@2x"
            cp "$WORK/AppIcon.iconset/$f.png" "$SET/$f.png"
            printf '%s{"idiom":"mac","size":"%sx%s","scale":"%sx","filename":"%s.png"}' "$sep" "$s" "$s" "$scale" "$f"
            sep=","
        done
    done
    printf '],"info":{"version":1,"author":"xcode"}}'
} > "$SET/Contents.json"
# The badge of a document icon: the logo alone on a transparent square, which
# the types' UTTypeIcons name (UTTypeIconBadgeName) and macOS draws on a page
# above the extension's text.
BADGE="$WORK/Assets.xcassets/R8Badge.imageset"
mkdir -p "$BADGE"
magick -size 1024x1024 xc:none "$WORK/logo.png" -gravity center -composite "$BADGE/badge.png"
printf '{"images":[{"idiom":"mac","filename":"badge.png"}],"info":{"version":1,"author":"xcode"}}' \
    > "$BADGE/Contents.json"
mkdir -p "$OUT/assets"
xcrun actool "$WORK/Assets.xcassets" --compile "$OUT/assets" --app-icon AppIcon \
    --platform macosx --minimum-deployment-target 14.0 \
    --output-partial-info-plist "$WORK/assets-info.plist" --errors --warnings >/dev/null
echo "$OUT/AppIcon.icns"
