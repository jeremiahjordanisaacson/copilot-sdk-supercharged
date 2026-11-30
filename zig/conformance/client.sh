#!/usr/bin/env bash
# Starts the prebuilt conformance client (build it first: bash conformance/build.sh).
set -euo pipefail
cd "$(dirname "$0")/.."
if [ -f conformance/zig-out/bin/conformance_client.exe ]; then
  exec conformance/zig-out/bin/conformance_client.exe
fi
exec conformance/zig-out/bin/conformance_client
