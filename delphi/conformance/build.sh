#!/usr/bin/env bash
# Builds the Delphi SDK conformance client once with Free Pascal (fpc on
# PATH, for example from the Ubuntu "fpc" package). CI runs it before
# test/conformance/run.mjs; client.sh only starts the binary.
set -euo pipefail
cd "$(dirname "$0")"
mkdir -p obj
fpc -Sd -O2 -ve -Fu../src -FUobj -FEobj ConformanceClient.dpr
