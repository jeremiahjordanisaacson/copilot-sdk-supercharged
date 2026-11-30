#!/usr/bin/env bash
# Builds the Nim conformance client once (conformance/build/client).
# Run from the nim/ directory: bash conformance/build.sh
set -euo pipefail
cd "$(dirname "$0")/.."
nim c --hints:off --path:src -o:conformance/build/client conformance/client.nim
