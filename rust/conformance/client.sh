#!/usr/bin/env bash
# Starts the prebuilt Rust conformance client. Build it first with conformance/build.sh.
# The runner executes this with cwd = rust/ and supplies CONFORMANCE_SCENARIO,
# CONFORMANCE_WORK_DIR and COPILOT_CLI_PATH.
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
exe="${CARGO_TARGET_DIR:-$root/target}/debug/examples/conformance"
if [ -f "$exe.exe" ]; then
  exe="$exe.exe"
fi
if [ ! -f "$exe" ]; then
  echo "conformance client not built: run bash conformance/build.sh first" >&2
  exit 1
fi
exec "$exe"
