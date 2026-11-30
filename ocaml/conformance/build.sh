#!/usr/bin/env bash
# Builds the OCaml conformance client once. Run from the ocaml/ directory (as CI
# does), after the opam dependencies are installed: bash conformance/build.sh
set -euo pipefail

cd "$(dirname "$0")/.."
if command -v opam >/dev/null 2>&1; then
  opam exec -- dune build ./conformance/conformance.exe
else
  dune build ./conformance/conformance.exe
fi
echo "built _build/default/conformance/conformance.exe"
