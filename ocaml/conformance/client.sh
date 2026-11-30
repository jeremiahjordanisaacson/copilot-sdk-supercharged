#!/usr/bin/env bash
# Starts the prebuilt OCaml conformance client (build it first with
# conformance/build.sh). The runner calls this with cwd = ocaml/.
set -euo pipefail

exec "$(dirname "$0")/../_build/default/conformance/conformance.exe"
