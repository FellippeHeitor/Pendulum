#!/bin/bash
# Builds the itch.io uploads into dist/:
#   dist/Pendulum-web.zip     HTML5 build (QBJS), for "This file will be played in the browser"
#   dist/Pendulum-mac.zip     Pendulum.app (macOS, this Mac's architecture)
#
# Usage: tools/release.sh [version]      (run from anywhere)
# Needs QB64-PE (QB64PE=..., default ~/git/QB64pe) and a QBJS checkout
# (QBJS=..., default ~/git/qbjs) with node installed.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
QB64PE="${QB64PE:-$HOME/git/QB64pe}"
QBJS="${QBJS:-$HOME/git/qbjs}"
VERSION="${1:-1.0}"
DIST="$ROOT/dist"
BUILD="$DIST/build"

rm -rf "$DIST"
mkdir -p "$BUILD"

copy_sounds() { # folder to put assets/ in
    mkdir -p "$1/assets"
    cp "$ROOT"/assets/*.ogg "$1/assets/"
}

echo "== web (QBJS)"
WEB="$BUILD/web"
mkdir -p "$WEB"
# at qbjs.org the sounds come from GitHub; here they are in the package
REMOTE='https://raw.githubusercontent.com/FellippeHeitor/Pendulum/master/assets/'
grep -qF "\"$REMOTE\"" "$ROOT/pendulum.bas" || { echo "The address of the sounds in pendulum.bas has changed; update REMOTE"; exit 1; }
sed "s|\"$REMOTE\"|\"assets/\"|" "$ROOT/pendulum.bas" > "$BUILD/pendulum-web.bas"
(cd "$QBJS" && node qbc.js "$BUILD/pendulum-web.bas" "$WEB/program.js") | tee "$BUILD/qbjs.log"
if grep -q "^ERROR" "$BUILD/qbjs.log"; then echo "QBJS compile failed"; exit 1; fi
# the same files the QBJS IDE puts in an exported program (export/dependencies.txt)
while IFS=, read -r src dst || [ -n "$src" ]; do
    src="${src//\"/}"; dst="$(echo "${dst//\"/}" | xargs)"
    mkdir -p "$WEB/$(dirname "$dst")"
    cp "$QBJS/$src" "$WEB/$dst"
done < "$QBJS/export/dependencies.txt"
sed "s|<head>|<head>\n        <title>Pendulum</title>|" "$QBJS/export/play.html" > "$WEB/index.html"
copy_sounds "$WEB"
cp "$ROOT/LICENSE.md" "$WEB/LICENSE.md"
(cd "$WEB" && zip -qr "$DIST/Pendulum-web.zip" .)

if [ "$(uname)" = Darwin ]; then
    echo "== macOS app"
    # Without this the game would only open on the macOS version it was built on
    export MACOSX_DEPLOYMENT_TARGET="${MACOSX_DEPLOYMENT_TARGET:-11.0}"
    # a leftover object from the previous program can end up linked into this one
    rm -f "$QB64PE/internal/temp/qbx.o"
    (cd "$QB64PE" && ./qb64pe -x "$ROOT/pendulum.bas" -o "$BUILD/Pendulum") > "$BUILD/qb64pe.log" 2>&1 || {
        cat "$BUILD/qb64pe.log"; exit 1; }
    MINIMUM="$(otool -l "$BUILD/Pendulum" | awk '$1 == "minos" { print $2; exit }')"

    APP="$BUILD/app/Pendulum.app"
    mkdir -p "$BUILD/app"
    "$QB64PE/internal/support/macos/make_app.sh" --binary "$BUILD/Pendulum" --app "$APP" \
        --name Pendulum --id io.itch.fellippeheitor.pendulum --version "$VERSION" \
        --icon "$ROOT/assets/icons/swing.icns" --workdir resources --license "$ROOT/LICENSE.md"
    copy_sounds "$APP/Contents/Resources"
    plutil -insert LSMinimumSystemVersion -string "$MINIMUM" "$APP/Contents/Info.plist"
    plutil -insert LSApplicationCategoryType -string public.app-category.arcade-games "$APP/Contents/Info.plist"
    # ad-hoc signature: not notarized, so macOS asks before opening it the first time
    codesign --force --sign - "$APP"
    codesign --verify --strict "$APP"
    ditto -c -k --keepParent "$APP" "$DIST/Pendulum-mac.zip"
    echo "Pendulum.app $VERSION, $(lipo -archs "$BUILD/Pendulum"), macOS $MINIMUM or later"
fi

echo
ls -lh "$DIST"/*.zip
