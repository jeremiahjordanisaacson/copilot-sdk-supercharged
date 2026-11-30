#!/usr/bin/env bash
# Starts the prebuilt Dart SDK conformance client (build it with conformance/build.sh).
set -euo pipefail
cd "$(dirname "$0")/.."

for exe in conformance/build/conformance_client.exe conformance/build/conformance_client; do
    if [ -f "$exe" ]; then
        exec "$exe" "$@"
    fi
done
echo "The Dart conformance client is not built; run: bash conformance/build.sh" >&2
exit 1
