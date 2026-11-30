#!/usr/bin/env bash
# Starts the prebuilt Solidity SDK conformance client (build it with conformance/build.sh).
set -euo pipefail
cd "$(dirname "$0")/.."

if [ ! -f conformance/build/client.js ]; then
    echo "The Solidity conformance client is not built; run: bash conformance/build.sh" >&2
    exit 1
fi
exec node conformance/build/client.js "$@"
