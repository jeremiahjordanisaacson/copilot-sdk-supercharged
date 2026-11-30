#!/usr/bin/env bash
# Builds the Swift SDK and its protocol conformance client once (no network access needed:
# the client depends only on the SDK package in the parent directory). Run from any directory.
# Extra arguments are passed to `swift build` (for example `--build-system native` on Windows).
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$here"
swift build "$@"
mkdir -p .build
swift build "$@" --show-bin-path > .build/conformance-bin-path
echo "Built $(cat .build/conformance-bin-path)/ConformanceClient"
