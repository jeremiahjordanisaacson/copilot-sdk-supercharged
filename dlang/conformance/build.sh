#!/usr/bin/env bash
# Builds the D SDK and its conformance client once. dub resolves the SDK
# through the path dependency in conformance/dub.json; the executable lands in
# conformance/bin/. Run from dlang/: bash conformance/build.sh
set -euo pipefail
cd "$(dirname "$0")"
dub build --root=. --build=debug
