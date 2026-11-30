#!/usr/bin/env bash
# Builds the Fortran SDK and its conformance client into conformance/build with gfortran and a C
# compiler (FC and CC override them). Run once before the conformance runner.
set -euo pipefail
cd "$(dirname "$0")/.."

FC="${FC:-gfortran}"
CC="${CC:-gcc}"
out=conformance/build
rm -rf "$out"
mkdir -p "$out"

"$CC" -c -O2 src/copilot_spawn.c -o "$out/copilot_spawn.o"
objects=("$out/copilot_spawn.o")
for module in copilot_version copilot_json copilot_process copilot_jsonrpc copilot_types \
              copilot_session_wire copilot_session copilot_tools copilot_client; do
  "$FC" -c -O2 "src/$module.f90" -J "$out" -o "$out/$module.o"
  objects+=("$out/$module.o")
done
"$FC" -O2 conformance/conformance_client.f90 -I "$out" -J "$out" "${objects[@]}" -o "$out/conformance_client"
echo "built $out/conformance_client"
