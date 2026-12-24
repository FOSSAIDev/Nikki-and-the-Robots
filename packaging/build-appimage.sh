#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
NIKKI_BIN="${1:-$(cd "$REPO_ROOT/src" && stack path --local-install-root)/bin/nikki}"
OUT_DIR="${2:-$REPO_ROOT/dist}"
TOOLS_DIR="${TOOLS_DIR:-/tmp/appimage-tools}"
WORK_DIR="${WORK_DIR:-/tmp/nikki-appimage-build}"
APPDIR="$WORK_DIR/AppDir"
OUT_NAME="Nikki_and_the_Robots-x86_64.AppImage"

if [ ! -x "$NIKKI_BIN" ]; then
  echo "nikki binary not found or not executable: $NIKKI_BIN" >&2
  exit 1
fi

QMAKE_BIN="${QMAKE:-$(command -v qmake6 || true)}"
if [ -z "$QMAKE_BIN" ]; then
  echo "qmake6 not found on PATH (set QMAKE=/path/to/qmake6)" >&2
  exit 1
fi

mkdir -p "$TOOLS_DIR" "$OUT_DIR"
rm -rf "$WORK_DIR"
mkdir -p \
  "$APPDIR/usr/bin" \
  "$APPDIR/usr/share/applications" \
  "$APPDIR/usr/share/doc/nikki-and-the-robots"

LINUXDEPLOY="$TOOLS_DIR/linuxdeploy-x86_64.AppImage"
LINUXDEPLOY_QT="$TOOLS_DIR/linuxdeploy-plugin-qt-x86_64.AppImage"

if [ ! -x "$LINUXDEPLOY" ]; then
  curl -fL --retry 3 \
    "https://github.com/linuxdeploy/linuxdeploy/releases/download/continuous/linuxdeploy-x86_64.AppImage" \
    -o "$LINUXDEPLOY"
  chmod +x "$LINUXDEPLOY"
fi

if [ ! -x "$LINUXDEPLOY_QT" ]; then
  curl -fL --retry 3 \
    "https://github.com/linuxdeploy/linuxdeploy-plugin-qt/releases/download/continuous/linuxdeploy-plugin-qt-x86_64.AppImage" \
    -o "$LINUXDEPLOY_QT"
  chmod +x "$LINUXDEPLOY_QT"
fi

cp "$NIKKI_BIN" "$APPDIR/usr/bin/nikki"
chmod +x "$APPDIR/usr/bin/nikki"
cp -r "$REPO_ROOT/data" "$APPDIR/usr/bin/data"
cp -r "$REPO_ROOT/deploymentLicenses" "$REPO_ROOT/LICENSE" "$REPO_ROOT/README.md" \
  "$APPDIR/usr/share/doc/nikki-and-the-robots/"
cp "$REPO_ROOT/packaging/nikki-and-the-robots.desktop" \
  "$APPDIR/usr/share/applications/nikki-and-the-robots.desktop"

for size in 16 32 48 64 128 256 512; do
  icon_src="$REPO_ROOT/data/png/icon-${size}.png"
  if [ -f "$icon_src" ]; then
    mkdir -p "$APPDIR/usr/share/icons/hicolor/${size}x${size}/apps"
    cp "$icon_src" "$APPDIR/usr/share/icons/hicolor/${size}x${size}/apps/nikki-and-the-robots.png"
  fi
done

(
  cd "$WORK_DIR"
  APPIMAGE_EXTRACT_AND_RUN=1 \
  QMAKE="$QMAKE_BIN" \
  NO_STRIP=1 \
  EXTRA_PLATFORM_PLUGINS="libqoffscreen.so;" \
  "$LINUXDEPLOY" \
    --appdir "$APPDIR" \
    --executable "$APPDIR/usr/bin/nikki" \
    --desktop-file "$APPDIR/usr/share/applications/nikki-and-the-robots.desktop" \
    --icon-file "$APPDIR/usr/share/icons/hicolor/256x256/apps/nikki-and-the-robots.png" \
    --custom-apprun "$REPO_ROOT/packaging/AppRun" \
    --plugin qt \
    --output appimage
)

BUILT="$(find "$WORK_DIR" -maxdepth 1 -name '*.AppImage' | head -n 1)"
if [ -z "$BUILT" ]; then
  echo "AppImage was not created in $WORK_DIR" >&2
  exit 1
fi

mv "$BUILT" "$OUT_DIR/$OUT_NAME"
chmod +x "$OUT_DIR/$OUT_NAME"
echo "Created $OUT_DIR/$OUT_NAME"
ls -lh "$OUT_DIR/$OUT_NAME"
