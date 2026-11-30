#!/usr/bin/env bash
# Builds the Zig conformance client once; CI runs this before the runner.
set -euo pipefail
cd "$(dirname "$0")/.."
zig build conformance -p conformance/zig-out
