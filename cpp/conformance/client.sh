#!/usr/bin/env bash
# Starts the prebuilt C++ conformance client (build it first with conformance/build.sh).
# The runner calls this with the SDK directory (cpp/) as the working directory.
set -euo pipefail
cd "$(dirname "$0")/.."

BUILD_DIR="${CPP_CONFORMANCE_BUILD_DIR:-build}"
for candidate in "$BUILD_DIR/copilot_conformance_client" \
                 "$BUILD_DIR/Release/copilot_conformance_client" \
                 "$BUILD_DIR/Debug/copilot_conformance_client"; do
    if [ -x "$candidate" ] || [ -x "$candidate.exe" ]; then
        exec "$candidate" "$@"
    fi
done
echo "copilot_conformance_client was not found under $BUILD_DIR; run: bash conformance/build.sh" >&2
exit 1
