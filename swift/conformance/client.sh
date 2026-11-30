#!/usr/bin/env bash
# Starts the prebuilt Swift protocol conformance client (build it first with
# conformance/build.sh). The runner (test/conformance/run.mjs) provides the environment.
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
bin_dir="$here/.build/debug"
if [ -f "$here/.build/conformance-bin-path" ]; then
    bin_dir="$(tr -d '\r\n' < "$here/.build/conformance-bin-path")"
fi
if command -v cygpath > /dev/null 2>&1; then
    bin_dir="$(cygpath -u "$bin_dir")"
fi
client="$bin_dir/ConformanceClient"
if [ ! -x "$client" ] && [ -f "$client.exe" ]; then
    client="$client.exe"
fi
exec "$client"
