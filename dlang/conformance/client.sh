#!/usr/bin/env bash
# Starts the prebuilt D conformance client (build it first with
# conformance/build.sh). The runner provides CONFORMANCE_SCENARIO,
# CONFORMANCE_WORK_DIR and COPILOT_CLI_PATH.
set -euo pipefail
dir="$(cd "$(dirname "$0")" && pwd)"
exe="$dir/bin/copilot-sdk-conformance"
if [ ! -f "$exe" ] && [ -f "$exe.exe" ]; then
    exe="$exe.exe"
fi
if [ ! -f "$exe" ]; then
    echo "conformance client not built; run: bash conformance/build.sh" >&2
    exit 1
fi
exec "$exe"
