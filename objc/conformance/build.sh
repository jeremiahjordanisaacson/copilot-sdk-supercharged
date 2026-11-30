#!/usr/bin/env bash
# Builds the Objective-C protocol conformance client from the SDK sources and
# conformance/main.m (macOS with the Xcode command line tools; ARC, like the SwiftPM package).
# No network access is needed. Run from any directory.
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
sdk="$(cd "$here/.." && pwd)"
mkdir -p "$here/.build"
xcrun clang -fobjc-arc -fblocks -I "$sdk/src" "$sdk"/src/*.m "$here/main.m" \
    -framework Foundation -o "$here/.build/conformance-client"
echo "Built $here/.build/conformance-client"
