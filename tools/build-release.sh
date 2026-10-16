#!/bin/bash
# Builds one download per platform into release/
#   Treewise-<version>-mac.dmg      a .app, permissions preserved by the disk image
#   Treewise-<version>-windows.zip  a .bat next to the code
#   Treewise-<version>-linux.tar.gz a .sh and a .desktop, tar keeps the executable bit
#
# Run from the project root:  bash tools/build-release.sh
# The dmg step only runs on macOS, the other two run anywhere.

set -e

ROOT="$(cd "$(dirname "$0")/.." && pwd)"

# The version lives in one file. An override from the environment wins, which
# is how the release workflow passes the tag through.
VERSION="${VERSION:-$(cat "$ROOT/VERSION" 2>/dev/null || echo 0.0.0)}"
OUT="$ROOT/release"
STAGE="$ROOT/.build"

rm -rf "$STAGE" "$OUT"
mkdir -p "$OUT" "$STAGE"

# Ship htmx inside every download, so a release needs no network on first run
# and works when the app runs from a read only disk image
if [ ! -f "$ROOT/www/htmx.min.js" ]; then
  echo "fetching htmx"
  if ! curl -fsSL -o "$ROOT/www/htmx.min.js" \
       https://cdnjs.cloudflare.com/ajax/libs/htmx/1.9.12/htmx.min.js; then
    rm -f "$ROOT/www/htmx.min.js"
    echo "WARNING: could not download htmx, so this build will fetch it on first run."
    echo "That fails for a Mac app opened straight from the disk image. Get htmx"
    echo "onto a machine with network access and build there."
  fi
fi

# The code every platform ships, the same files in all three downloads
payload() {
  local dest="$1"
  mkdir -p "$dest"
  cp -R "$ROOT/R" "$ROOT/api" "$ROOT/www" "$ROOT/tools" "$ROOT/analyses" "$dest/"
  cp "$ROOT/launch.R" "$ROOT/README.md" "$dest/"
  rm -f "$dest/tools/build-release.sh"
}


# macOS, a self contained app bundle inside a disk image
APP="$STAGE/mac/Treewise.app"
mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Resources"
cp "$ROOT/dist/mac/Info.plist" "$APP/Contents/Info.plist"
cp "$ROOT/dist/mac/treewise" "$APP/Contents/MacOS/treewise"
chmod +x "$APP/Contents/MacOS/treewise"
if [ ! -x "$APP/Contents/MacOS/treewise" ]; then
  echo "WARNING: the executable bit did not stick on the app launcher."
  echo "Build on a normal local disk, not a network or synced folder."
fi
payload "$APP/Contents/Resources"
if [ -f "$ROOT/dist/mac/icon.icns" ]; then
  cp "$ROOT/dist/mac/icon.icns" "$APP/Contents/Resources/icon.icns"
fi

# The usual shortcut so people drag the app across instead of running it from
# the mounted image, which is read only
ln -s /Applications "$STAGE/mac/Applications" 2>/dev/null || true

if command -v hdiutil >/dev/null 2>&1; then
  hdiutil create -volname Treewise -srcfolder "$STAGE/mac" -ov -quiet \
    -format UDZO "$OUT/treewise-$VERSION-mac.dmg"
  echo "built  treewise-$VERSION-mac.dmg"
else
  ( cd "$STAGE/mac" && zip -rq "$OUT/treewise-$VERSION-mac-UNSIGNED-APP.zip" . )
  echo "no hdiutil here, wrote a zip instead, build the dmg on a Mac"
fi


# Windows, a plain zip with the batch file at the top level
WIN="$STAGE/win/treewise-$VERSION"
payload "$WIN"
cp "$ROOT/dist/Treewise.bat" "$WIN/"
( cd "$STAGE/win" && zip -rq "$OUT/treewise-$VERSION-windows.zip" . )
echo "built  treewise-$VERSION-windows.zip"


# Linux, tar keeps the executable bit that zip loses
LIN="$STAGE/linux/treewise-$VERSION"
payload "$LIN"
cp "$ROOT/dist/linux/treewise.sh" "$ROOT/dist/linux/Treewise.desktop" "$LIN/"
chmod +x "$LIN/treewise.sh"
if [ ! -x "$LIN/treewise.sh" ]; then
  echo "WARNING: the executable bit did not stick on treewise.sh."
  echo "Build on a normal local disk, not a network or synced folder."
fi
# COPYFILE_DISABLE stops macOS from writing ._ files into the archive
( cd "$STAGE/linux" && COPYFILE_DISABLE=1 tar -czf "$OUT/treewise-$VERSION-linux.tar.gz" . )
echo "built  treewise-$VERSION-linux.tar.gz"

rm -rf "$STAGE"
echo
echo "Downloads are in release/"
ls -lh "$OUT"
