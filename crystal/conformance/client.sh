#!/usr/bin/env bash
# Starts the prebuilt conformance client (build it first: bash conformance/build.sh).
set -euo pipefail
cd "$(dirname "$0")/.."
if [ -f conformance/bin/client.exe ]; then
  exec conformance/bin/client.exe
fi
exec conformance/bin/client
