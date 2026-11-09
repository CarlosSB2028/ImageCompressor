#!/usr/bin/env bash
# Build with stack if available (otherwise plain ghc), then render the before/after montage into docs/screenshots/.
set -euo pipefail
cd "$(dirname "$0")/.."
if command -v stack >/dev/null; then stack build >/dev/null && BIN="$(stack path --local-install-root)/bin/imageCompressor"
else mkdir -p /tmp/ic_build && ghc -O1 -isrc -iapp -outputdir /tmp/ic_build -o /tmp/ic_build/imageCompressor app/Main.hs >/dev/null && BIN=/tmp/ic_build/imageCompressor; fi
python3 scripts/render_demo.py "$BIN" docs/screenshots/compression-demo.png
