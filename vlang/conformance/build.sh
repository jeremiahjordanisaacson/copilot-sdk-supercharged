#!/usr/bin/env bash
# Builds the V conformance client once. V resolves `import copilot` from
# conformance/build/modules/copilot, a copy of src/ without the tests; the
# executable lands in conformance/bin/. Run from vlang/: bash conformance/build.sh
# Set V to the V compiler when `v` is not on PATH.
set -euo pipefail
cd "$(dirname "$0")"
v_exe="${V:-v}"
here="$(pwd -W 2>/dev/null || pwd)"
rm -rf build
mkdir -p build/modules/copilot bin
cp ../src/*.v build/modules/copilot/
rm -f build/modules/copilot/*_test.v
"$v_exe" -path "$here/build/modules|@vlib|@vmodules" -o bin/copilot-sdk-conformance client.v
