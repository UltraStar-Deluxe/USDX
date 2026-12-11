#!/usr/bin/env bash
# Invoked by the root Makefile's test-windows target.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$repo_root"

case "$(uname -s)" in
  MINGW*|MSYS*) ;;
  *)
    echo "Run this script from an MSYS2 shell on Windows." >&2
    exit 2
    ;;
esac

ffmpeg_dir="$(sed -n "s/.*DEFINE FFMPEG_DIR := '\([^']*\)'.*/\1/p" src/config-win.inc | head -n 1)"
if [[ -z "$ffmpeg_dir" ]]; then
  echo "Could not determine FFMPEG_DIR from src/config-win.inc." >&2
  exit 2
fi

build_dir="build/fpc-x86_64-win64-tests"
mkdir -p "$build_dir/units"

fpc \
  -Px86_64 \
  -Si -Sg- -Sc- -Ciro -gl -O2 -OoNOSTACKFRAME \
  -FU"$build_dir/units" \
  -FE"$build_dir" \
  -Fu./src/screens/views \
  -Fu./src/screens/controllers \
  -Fu./src/media \
  -Fu./src/lua \
  -Fu./src/menu \
  -Fu./src/webSDK \
  -Fu./src/lib/anyascii \
  -Fu./src/lib/dglOpenGL \
  -Fu"./src/lib/$ffmpeg_dir" \
  -Fu./src/lib/fft \
  -Fu./src/lib/freetype \
  -Fu./src/lib/Lua \
  -Fu./src/lib/midi \
  -Fu./src/lib/midiemu \
  -Fu./src/lib/openCV3 \
  -Fu./src/lib/other \
  -Fu./src/lib/portaudio \
  -Fu./src/lib/portmidi \
  -Fu./src/lib/projectM \
  -Fu./src/lib/SQLite \
  -Fu./src/lib/SDL2 \
  -Fu./src/base \
  -Fu./src/screens \
  -Fi./src \
  test/test_libraries.lpr

export PATH="$repo_root/game:$repo_root/dists/windows/prefix/x86_64/bin:$PATH"
"$build_dir/test_libraries.exe" --all
