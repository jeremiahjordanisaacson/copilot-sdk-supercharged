#!/usr/bin/env bash
# Starts the prebuilt Nim conformance client. Build it first with conformance/build.sh.
# The runner executes this with cwd = nim/ and supplies CONFORMANCE_SCENARIO,
# CONFORMANCE_WORK_DIR and COPILOT_CLI_PATH.
set -euo pipefail
exe="$(cd "$(dirname "$0")" && pwd)/build/client"
if [ -f "$exe.exe" ]; then
  exe="$exe.exe"
fi
if [ ! -f "$exe" ]; then
  echo "conformance client not built: run bash conformance/build.sh first" >&2
  exit 1
fi
exec "$exe"
