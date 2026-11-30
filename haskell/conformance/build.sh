#!/usr/bin/env bash
# Builds the Haskell conformance client once and copies it to conformance/bin/.
# Run from the haskell/ directory (as CI does): bash conformance/build.sh
# Extra cabal flags can be passed through, for example --offline.
set -euo pipefail

cd "$(dirname "$0")"
cabal build exe:copilot-conformance "$@"
binary="$(cabal list-bin exe:copilot-conformance "$@")"
if command -v cygpath >/dev/null 2>&1; then
  binary="$(cygpath -u "$binary")"
fi
mkdir -p bin
cp "$binary" bin/
echo "built conformance/bin/$(basename "$binary")"
